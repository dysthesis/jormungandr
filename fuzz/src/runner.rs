//! Run the existing fuzz runner as the target, and keep the runs that are
//! objectives.

use std::{
    borrow::Cow,
    fs::{self, File},
    io,
    os::unix::process::CommandExt,
    path::{Path, PathBuf},
    process::{Child, Command, ExitStatus, Stdio},
    sync::atomic::{AtomicI32, Ordering},
    thread,
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};

use libafl::{
    Error,
    corpus::Testcase,
    events::ProgressReporter,
    executors::{Executor, ExitKind, HasObservers},
    feedbacks::{Feedback, StateInitializer},
    observers::{Observer, StdMapObserver},
    state::HasExecutions,
};
use libafl_bolts::{
    Named,
    os::CTRL_C_EXIT,
    tuples::{Handle, Handled, MatchName, MatchNameRef, RefIndexable, tuple_list_type},
};
use regex::Regex;
use serde::{Deserialize, Serialize};

use crate::actions::Actions;

pub const COVERAGE_SIZE: usize = 65_536;
pub const FINDINGS_SIZE: usize = 4_096;

/// Added to the runner's own deadline: sandbox start-up and its kill delay.
const DEADLINE_MARGIN: u64 = 60;

/// The process group of the runner in progress, or 0.
static RUNNER_GROUP: AtomicI32 = AtomicI32::new(0);

/// The runner's deadline for `actions` actions, as fuzz.sh computes it.
pub fn deadline(actions: usize) -> Duration {
    Duration::from_secs(2 * actions as u64 + 120 + DEADLINE_MARGIN)
}

extern "C" fn stop(_signal: libc::c_int) {
    // Only async-signal-safe calls here.
    let group = RUNNER_GROUP.load(Ordering::SeqCst);
    unsafe {
        if group > 0 {
            libc::kill(-group, libc::SIGKILL);
        }
        libc::_exit(CTRL_C_EXIT);
    }
}

/// On SIGINT, SIGTERM or SIGQUIT, kill the runner's process group, then exit
/// as LibAFL's own handler does.  The runner runs in its own process group,
/// so that this reaches its sandboxes: its background jobs ignore SIGINT.
pub fn handle_stop_signals() {
    for signal in [libc::SIGINT, libc::SIGTERM, libc::SIGQUIT] {
        unsafe {
            libc::signal(signal, stop as *const () as libc::sighandler_t);
        }
    }
}

/// Start the runner in a new process group.
pub fn spawn(runner: &Path, args: &[&str], log: Option<File>) -> Result<Child, Error> {
    let mut command = Command::new(runner);
    command.args(args).stdin(Stdio::null()).process_group(0);
    if let Some(log) = log {
        command.stdout(log.try_clone()?).stderr(log);
    }
    let child = command.spawn()?;
    RUNNER_GROUP.store(child.id() as i32, Ordering::SeqCst);
    Ok(child)
}

/// Wait for the runner, calling `tick` about every 100 ms.  After `limit`,
/// kill its process group and return `None`.
pub fn wait(
    child: &mut Child,
    limit: Duration,
    mut tick: impl FnMut() -> Result<(), Error>,
) -> Result<Option<ExitStatus>, Error> {
    let end = Instant::now() + limit;
    let status = loop {
        if let Some(status) = child.try_wait()? {
            break Some(status);
        }
        if Instant::now() >= end {
            unsafe {
                libc::kill(-(child.id() as i32), libc::SIGKILL);
            }
            child.wait()?;
            break None;
        }
        tick()?;
        thread::sleep(Duration::from_millis(100));
    };
    RUNNER_GROUP.store(0, Ordering::SeqCst);
    Ok(status)
}

/// FNV-1a, 64 bit: a fixed hash, so map indexes are the same in every process.
fn fnv1a(text: &str) -> u64 {
    text.bytes().fold(0xcbf2_9ce4_8422_2325, |hash, byte| {
        (hash ^ u64::from(byte)).wrapping_mul(0x0100_0000_01b3)
    })
}

fn mark(map: &mut [u8], key: &str) {
    let index = (fnv1a(key) % map.len() as u64) as usize;
    map[index] = 1;
}

/// The contents of `path`, or "" if it does not exist: a failed run may not
/// write every file, and its status shows the failure.
fn read_optional(path: &Path) -> Result<String, Error> {
    match fs::read_to_string(path) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(String::new()),
        result => Ok(result?),
    }
}

/// Remove `dir` if it still exists.
fn remove_dir(dir: &Path) -> Result<(), Error> {
    match fs::remove_dir_all(dir) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
        result => Ok(result?),
    }
}

/// The directory of the last execution: `work/EXEC`, with the runner's
/// output for the seed in `work/EXEC/SEED`.
#[derive(Debug, Serialize, Deserialize)]
pub struct RunObserver {
    name: Cow<'static, str>,
    dir: Option<PathBuf>,
    seed: u64,
}

impl RunObserver {
    pub fn new(name: &'static str) -> Self {
        Self {
            name: Cow::Borrowed(name),
            dir: None,
            seed: 0,
        }
    }
}

impl Named for RunObserver {
    fn name(&self) -> &Cow<'static, str> {
        &self.name
    }
}

impl<I, S> Observer<I, S> for RunObserver {}

pub type Observers = tuple_list_type!(
    StdMapObserver<'static, u8, false>,
    StdMapObserver<'static, u8, false>,
    RunObserver
);

/// Runs one input with the runner and fills the observers from its output.
pub struct RunnerExecutor {
    runner: PathBuf,
    work: PathBuf,
    exec: u64,
    observers: Observers,
}

impl RunnerExecutor {
    /// Observers: coverage map, findings map, run directory.
    pub fn new(runner: PathBuf, work: PathBuf, observers: Observers) -> Self {
        Self {
            runner,
            work,
            exec: 0,
            observers,
        }
    }
}

impl HasObservers for RunnerExecutor {
    type Observers = Observers;

    fn observers(&self) -> RefIndexable<&Observers, Observers> {
        RefIndexable::from(&self.observers)
    }

    fn observers_mut(&mut self) -> RefIndexable<&mut Observers, Observers> {
        RefIndexable::from(&mut self.observers)
    }
}

impl<EM, S, Z> Executor<EM, Actions, S, Z> for RunnerExecutor
where
    EM: ProgressReporter<S>,
    S: HasExecutions,
{
    fn run_target(
        &mut self,
        _fuzzer: &mut Z,
        state: &mut S,
        mgr: &mut EM,
        input: &Actions,
    ) -> Result<ExitKind, Error> {
        *state.executions_mut() += 1;
        let (coverage, (findings, (run, ()))) = &mut self.observers;
        // The previous run, unless the objective feedback moved it.
        if let Some(previous) = run.dir.take() {
            remove_dir(&previous)?;
        }

        self.exec += 1;
        let dir = self.work.join(self.exec.to_string());
        fs::create_dir(&dir)?;
        let trace = dir.join("input.eld");
        fs::write(&trace, input.trace())?;
        let log = File::create(dir.join("runner.log"))?;
        let (extend, seed) = (input.extend.to_string(), input.seed.to_string());
        let mut child = spawn(
            &self.runner,
            &[
                "--replay",
                path_str(&trace)?,
                "--actions",
                &extend,
                "--seed",
                &seed,
                "--out",
                path_str(&dir)?,
            ],
            Some(log),
        )?;
        let limit = deadline(input.actions.len() + input.extend as usize);
        // Executions are slow: keep the broker's statistics current meanwhile.
        let status = wait(&mut child, limit, || {
            mgr.maybe_report_progress(state, Duration::from_secs(1))
        })?;

        let output = dir.join(&seed);
        for line in read_optional(&output.join("coverage.txt"))?.lines() {
            // ACTION \t TIME \t KIND \t NAME
            if let Some(key) = line.splitn(3, '\t').nth(2) {
                mark(coverage, key);
            }
        }
        // As fuzz.sh: kind and signature together, the signature as printed.
        let pattern =
            Regex::new(r#"^\(:kind ([^ ]+) :signature "((?:[^"\\]|\\.)*)" "#).expect("valid regex");
        for line in read_optional(&output.join("findings.eld"))?.lines() {
            if let Some(captures) = pattern.captures(line) {
                mark(findings, &format!("{}\t{}", &captures[1], &captures[2]));
            }
        }
        run.dir = Some(dir);
        run.seed = input.seed;

        if status.is_none() {
            return Ok(ExitKind::Timeout);
        }
        // A missing or malformed status file is a run failure too.
        let code = read_optional(&output.join("status"))?.trim().parse::<i32>();
        Ok(match code {
            Ok(0 | 1) => ExitKind::Ok,
            _ => ExitKind::Crash,
        })
    }
}

fn path_str(path: &Path) -> Result<&str, Error> {
    path.to_str()
        .ok_or_else(|| Error::illegal_argument(format!("path is not UTF-8: {}", path.display())))
}

/// Never interesting by itself.  When the objective feedback stores a
/// solution, move its run to `objectives/NAME`, where NAME (time, client,
/// execution) is unique and sorts by time.  If the runner made no run
/// directory, move the execution directory with its input and log.
pub struct KeepRun {
    run: Handle<RunObserver>,
    objectives: PathBuf,
    client: usize,
}

impl KeepRun {
    pub fn new(run: &RunObserver, objectives: PathBuf, client: usize) -> Self {
        Self {
            run: run.handle(),
            objectives,
            client,
        }
    }
}

impl Named for KeepRun {
    fn name(&self) -> &Cow<'static, str> {
        static NAME: Cow<'static, str> = Cow::Borrowed("KeepRun");
        &NAME
    }
}

impl<S> StateInitializer<S> for KeepRun {}

impl<EM, I, OT, S> Feedback<EM, I, OT, S> for KeepRun
where
    OT: MatchName,
{
    fn append_metadata(
        &mut self,
        _state: &mut S,
        _manager: &mut EM,
        observers: &OT,
        _testcase: &mut Testcase<I>,
    ) -> Result<(), Error> {
        let run = observers
            .get(&self.run)
            .ok_or_else(|| Error::key_not_found("run observer"))?;
        let Some(dir) = &run.dir else {
            return Ok(());
        };
        let time = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .expect("clock after 1970")
            .as_secs();
        let exec = dir
            .file_name()
            .map_or(Cow::Borrowed(""), |name| name.to_string_lossy());
        let name = format!("{time:010}-{}-{exec}", self.client);
        let output = dir.join(run.seed.to_string());
        let source = if output.is_dir() { &output } else { dir };
        fs::rename(source, self.objectives.join(name))?;
        Ok(())
    }
}
