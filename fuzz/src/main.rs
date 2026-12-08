//! A LibAFL engine that steers the Emacs fuzz runner by coverage.
//!
//! Each execution replays a trace with the runner (FUZZ_RUNNER) and extends
//! it.  The coverage map has one entry per `KIND\tNAME` in coverage.txt; the
//! objective map has one per `KIND\tSIGNATURE` in findings.eld.  Runs that are
//! objectives move to OUT/objectives.

mod actions;
mod runner;
mod stats;

use std::{
    env, fs,
    path::{Path, PathBuf},
    process::ExitCode,
};

use libafl::{
    Error, Evaluator, Fuzzer, HasScheduler, StdFuzzer,
    corpus::{Corpus, InMemoryCorpus, InMemoryOnDiskCorpus, Testcase},
    events::{ClientDescription, EventConfig, launcher::Launcher},
    feedback_or,
    feedbacks::{CrashFeedback, MaxMapFeedback, TimeoutFeedback},
    inputs::Input,
    mutators::HavocScheduledMutator,
    observers::StdMapObserver,
    schedulers::{QueueScheduler, Scheduler},
    stages::StdMutationalStage,
    state::{HasCorpus, StdState},
};
use libafl_bolts::{
    core_affinity::Cores,
    nonzero,
    rands::StdRand,
    shmem::{ShMemProvider, StdShMemProvider},
    tuples::tuple_list,
};

use crate::{
    actions::{Actions, edits},
    runner::{COVERAGE_SIZE, FINDINGS_SIZE, KeepRun, RunObserver, RunnerExecutor},
    stats::StatsFile,
};

const USAGE: &str =
    "Usage: jormungandr-fuzz [--out DIR] [--cores N] [--initial K] [--actions A] [--extend E]
  --out DIR     output directory (default ./fuzz-out/libafl)
  --cores N     parallel clients (default 1)
  --initial K   runs that make the first corpus (default 4)
  --actions A   actions in each first run (default 200); inputs keep at most 4 A
  --extend E    actions each execution generates after the trace (default 50)
FUZZ_RUNNER names the fuzz runner (nix run .#fuzz).";

struct Options {
    out: PathBuf,
    cores: usize,
    initial: usize,
    actions: usize,
    extend: u32,
}

fn parse_options() -> Result<Options, String> {
    let mut options = Options {
        out: PathBuf::from("./fuzz-out/libafl"),
        cores: 1,
        initial: 4,
        actions: 200,
        extend: 50,
    };
    let mut args = env::args().skip(1);
    while let Some(flag) = args.next() {
        if flag == "--help" {
            println!("{USAGE}");
            std::process::exit(0);
        }
        let value = args.next().ok_or(format!("{flag} requires a value"))?;
        let number = || -> Result<usize, String> {
            value
                .parse()
                .ok()
                .filter(|&number| number > 0 || flag == "--extend")
                .ok_or(format!("invalid value for {flag}: {value}"))
        };
        match flag.as_str() {
            "--out" => options.out = PathBuf::from(&value),
            "--cores" => options.cores = number()?,
            "--initial" => options.initial = number()?,
            "--actions" => options.actions = number()?,
            "--extend" => {
                options.extend = u32::try_from(number()?).map_err(|error| error.to_string())?;
            }
            _ => return Err(format!("unknown option: {flag}")),
        }
    }
    Ok(options)
}

/// The corpus entries in `dir`; LibAFL's metadata and lock files start with a dot.
fn corpus_files(dir: &Path) -> Result<Vec<PathBuf>, Error> {
    let mut files = Vec::new();
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        if !entry.file_name().to_string_lossy().starts_with('.') {
            files.push(entry.path());
        }
    }
    files.sort();
    Ok(files)
}

/// Add `input` to the corpus without executing it.
fn add_to_corpus<Z, S>(fuzzer: &mut Z, state: &mut S, input: Actions) -> Result<(), Error>
where
    Z: HasScheduler<Actions, S>,
    S: HasCorpus<Actions>,
{
    let id = state.corpus_mut().add(Testcase::from(input))?;
    fuzzer.scheduler_mut().on_add(state, id)
}

/// Run the runner once for the first corpus, and return the traces in
/// OUT/initial.
fn initial_traces(runner: &Path, out: &Path, options: &Options) -> Result<Vec<PathBuf>, Error> {
    let initial = out.join("initial");
    let (jobs, actions) = (options.initial.to_string(), options.actions.to_string());
    let dir = initial
        .to_str()
        .ok_or_else(|| Error::illegal_argument("OUT is not UTF-8"))?;
    let mut child = runner::spawn(
        runner,
        &["--jobs", &jobs, "--actions", &actions, "--out", dir],
        None,
    )?;
    let status = runner::wait(&mut child, runner::deadline(options.actions), || Ok(()))?;
    // Exit status 1 only means that the runs have findings.
    if !matches!(status.and_then(|status| status.code()), Some(0 | 1)) {
        return Err(Error::unknown(format!("first runs failed: {status:?}")));
    }
    let mut traces = Vec::new();
    for entry in fs::read_dir(&initial)? {
        let trace = entry?.path().join("trace.eld");
        if trace.is_file() {
            traces.push(trace);
        }
    }
    traces.sort();
    Ok(traces)
}

fn fuzz(options: &Options) -> Result<(), Error> {
    let runner = PathBuf::from(
        env::var_os("FUZZ_RUNNER")
            .ok_or_else(|| Error::illegal_argument("FUZZ_RUNNER is not set"))?,
    );
    let out = &options.out;
    let corpus = out.join("corpus");
    let objectives = out.join("objectives");
    fs::create_dir_all(&corpus)?;
    fs::create_dir_all(&objectives)?;
    let out = fs::canonicalize(out)?;
    let (corpus, objectives) = (out.join("corpus"), out.join("objectives"));

    runner::handle_stop_signals();
    // A non-empty corpus resumes an earlier session.
    let files = corpus_files(&corpus)?;
    let resume = !files.is_empty();
    let seeds = if resume {
        files
            .iter()
            .map(Actions::from_file)
            .collect::<Result<Vec<_>, _>>()?
    } else {
        initial_traces(&runner, &out, options)?
            .iter()
            .map(|trace| Actions::from_trace(trace, options.extend))
            .collect::<Result<Vec<_>, _>>()?
    };

    let run_client = |state: Option<_>, mut mgr, client: ClientDescription| {
        // The launcher's handler exits without stopping the runner.
        runner::handle_stop_signals();
        let work = out.join("work").join(client.id().to_string());
        if work.exists() {
            fs::remove_dir_all(&work)?;
        }
        fs::create_dir_all(&work)?;

        let coverage = StdMapObserver::owned("coverage", vec![0_u8; COVERAGE_SIZE]);
        let findings = StdMapObserver::owned("findings", vec![0_u8; FINDINGS_SIZE]);
        let run = RunObserver::new("run");
        let mut feedback = MaxMapFeedback::new(&coverage);
        let mut objective = feedback_or!(
            MaxMapFeedback::new(&findings),
            CrashFeedback::new(),
            TimeoutFeedback::new(),
            KeepRun::new(&run, objectives.clone(), client.id())
        );
        let mut state = match state {
            Some(state) => state,
            None => StdState::new(
                StdRand::new(),
                InMemoryOnDiskCorpus::new(&corpus)?,
                InMemoryCorpus::new(),
                &mut feedback,
                &mut objective,
            )?,
        };
        let mut fuzzer = StdFuzzer::new(QueueScheduler::new(), feedback, objective);
        let mut executor =
            RunnerExecutor::new(runner.clone(), work, tuple_list!(coverage, findings, run));

        if state.must_load_initial_inputs() {
            for input in &seeds {
                let count = state.corpus().count();
                fuzzer.add_input(&mut state, &mut executor, &mut mgr, input.clone())?;
                // add_input keeps an objective only as a solution; it is
                // still a seed.
                if state.corpus().count() == count {
                    add_to_corpus(&mut fuzzer, &mut state, input.clone())?;
                }
            }
        }

        let mutator = HavocScheduledMutator::with_max_stack_pow(
            edits(4 * options.actions, 2 * options.extend),
            3,
        );
        let mut stages = tuple_list!(StdMutationalStage::with_max_iterations(
            mutator,
            nonzero!(16)
        ));
        fuzzer.fuzz_loop(&mut stages, &mut executor, &mut state, &mut mgr)
    };

    let cores = Cores::from((0..options.cores).collect::<Vec<_>>());
    let result = Launcher::builder()
        .shmem_provider(StdShMemProvider::new()?)
        // Each client executes every input it evaluates, so that the run
        // directory an objective moves is its own.
        .configuration(EventConfig::AlwaysUnique)
        .monitor(StatsFile::new(out.join("stats.json")))
        .run_client(run_client)
        .cores(&cores)
        .build()
        .launch();
    match result {
        Err(Error::ShuttingDown) => Ok(()),
        result => result,
    }
}

fn main() -> ExitCode {
    let options = match parse_options() {
        Ok(options) => options,
        Err(message) => {
            eprintln!("jormungandr-fuzz: {message}\n{USAGE}");
            return ExitCode::from(2);
        }
    };
    match fuzz(&options) {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("jormungandr-fuzz: {error}");
            ExitCode::FAILURE
        }
    }
}
