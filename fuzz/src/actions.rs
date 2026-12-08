//! The fuzz input: a trace for the runner to replay, and its mutations.

use std::{borrow::Cow, fs, num::NonZeroUsize, path::Path};

use libafl::{
    Error,
    corpus::Corpus,
    inputs::Input,
    mutators::{MutationResult, Mutator},
    random_corpus_id,
    state::{HasCorpus, HasRand},
};
use libafl_bolts::{
    Named,
    rands::Rand,
    tuples::{tuple_list, tuple_list_type},
};
use regex::Regex;
use serde::{Deserialize, Serialize};

/// Actions that cancel or wait; mutations insert them between other actions.
const INSERTS: [&str; 4] = [
    "(pause 0.6)",
    "(pause 1.6)",
    "(keys \"C-g\")",
    "(keys \"<escape> C-g C-g C-g <escape>\")",
];

/// The longest range that one deletion, duplication or splice moves.
const MAX_RANGE: usize = 16;

/// A trace: the header line and action lines, kept as opaque text.  The runner
/// replays the actions, then generates `extend` more from `seed`.
#[derive(Clone, Debug, Hash, Serialize, Deserialize)]
pub struct Actions {
    pub header: String,
    pub actions: Vec<String>,
    pub seed: u64,
    pub extend: u32,
}

impl Input for Actions {}

impl Actions {
    /// Read a runner trace: the header line, then one action per line.
    pub fn from_trace(path: &Path, extend: u32) -> Result<Self, Error> {
        let text = fs::read_to_string(path)?;
        let mut lines = text.lines().filter(|line| !line.trim().is_empty());
        let header = lines
            .next()
            .ok_or_else(|| Error::illegal_argument(format!("empty trace: {}", path.display())))?;
        let seed = Regex::new(r":seed ([0-9]+)")
            .expect("valid regex")
            .captures(header)
            .and_then(|captures| captures[1].parse().ok())
            .ok_or_else(|| Error::illegal_argument(format!("no :seed in {}", path.display())))?;
        Ok(Self {
            header: header.to_owned(),
            actions: lines.map(str::to_owned).collect(),
            seed,
            extend,
        })
    }

    /// The trace text that the runner reads with `--replay`.
    pub fn trace(&self) -> String {
        let mut text = self.header.clone();
        text.push('\n');
        for action in &self.actions {
            text.push_str(action);
            text.push('\n');
        }
        text
    }
}

#[derive(Clone, Copy, Debug)]
enum Kind {
    Delete,
    Duplicate,
    Swap,
    Splice,
    Insert,
    Seed,
    Extend,
}

/// One small change to an [`Actions`] input.
#[derive(Debug)]
pub struct Edit {
    kind: Kind,
    name: Cow<'static, str>,
    max_actions: usize,
    max_extend: u32,
}

impl Named for Edit {
    fn name(&self) -> &Cow<'static, str> {
        &self.name
    }
}

pub type Edits = tuple_list_type!(Edit, Edit, Edit, Edit, Edit, Edit, Edit);

/// All edits.  Each keeps at most `max_actions` actions and sets `extend` to
/// at most `max_extend`.
pub fn edits(max_actions: usize, max_extend: u32) -> Edits {
    let edit = |kind, name| Edit {
        kind,
        name: Cow::Borrowed(name),
        max_actions,
        max_extend,
    };
    tuple_list!(
        edit(Kind::Delete, "delete"),
        edit(Kind::Duplicate, "duplicate"),
        edit(Kind::Swap, "swap"),
        edit(Kind::Splice, "splice"),
        edit(Kind::Insert, "insert"),
        edit(Kind::Seed, "seed"),
        edit(Kind::Extend, "extend"),
    )
}

/// A random non-empty range of at most [`MAX_RANGE`] items in `0..len`.
fn range<R: Rand>(rand: &mut R, len: usize) -> Option<(usize, usize)> {
    if len == 0 {
        return None;
    }
    let start = rand.below_or_zero(len);
    let end = rand.between(start + 1, len.min(start + MAX_RANGE));
    Some((start, end))
}

impl<S> Mutator<Actions, S> for Edit
where
    S: HasRand + HasCorpus<Actions>,
{
    fn mutate(&mut self, state: &mut S, input: &mut Actions) -> Result<MutationResult, Error> {
        let len = input.actions.len();
        match self.kind {
            Kind::Delete => {
                let Some((start, end)) = range(state.rand_mut(), len) else {
                    return Ok(MutationResult::Skipped);
                };
                input.actions.drain(start..end);
            }
            Kind::Duplicate => {
                let Some((start, end)) = range(state.rand_mut(), len) else {
                    return Ok(MutationResult::Skipped);
                };
                let copy = input.actions[start..end].to_vec();
                input.actions.splice(end..end, copy);
            }
            Kind::Swap => {
                if len < 2 {
                    return Ok(MutationResult::Skipped);
                }
                let bound = NonZeroUsize::new(len).expect("at least two actions");
                let first = state.rand_mut().below(bound);
                let second = state.rand_mut().below(bound);
                if first == second {
                    return Ok(MutationResult::Skipped);
                }
                input.actions.swap(first, second);
            }
            Kind::Splice => {
                let id = random_corpus_id!(state.corpus(), state.rand_mut());
                let other = state.corpus().cloned_input_for_id(id)?;
                let Some((start, end)) = range(state.rand_mut(), other.actions.len()) else {
                    return Ok(MutationResult::Skipped);
                };
                let at = state.rand_mut().between(0, len);
                input
                    .actions
                    .splice(at..at, other.actions[start..end].iter().cloned());
            }
            Kind::Insert => {
                let line = state
                    .rand_mut()
                    .choose(INSERTS)
                    .expect("INSERTS is not empty");
                let at = state.rand_mut().between(0, len);
                input.actions.insert(at, line.to_owned());
            }
            Kind::Seed => {
                // Below 2^32: the runner adds to the seed in shell arithmetic.
                input.seed = state.rand_mut().next() >> 32;
            }
            Kind::Extend => {
                let extend = state.rand_mut().between(0, self.max_extend as usize);
                input.extend = u32::try_from(extend).expect("at most max_extend");
            }
        }
        input.actions.truncate(self.max_actions);
        Ok(MutationResult::Mutated)
    }

    fn post_exec(
        &mut self,
        _state: &mut S,
        _new_corpus_id: Option<libafl::corpus::CorpusId>,
    ) -> Result<(), Error> {
        Ok(())
    }
}
