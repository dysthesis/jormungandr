//! Write the broker's statistics to a JSON file for `M-x fuzz-watch`.

use std::{fs, path::PathBuf, time::Duration};

use libafl::{
    Error,
    monitors::{
        Monitor,
        stats::{ClientStatsManager, UserStatsValue},
    },
};
use libafl_bolts::ClientId;
use serde_json::json;

/// Replaces OUT/stats.json on every event.  Times are seconds since the epoch.
pub struct StatsFile {
    path: PathBuf,
}

impl StatsFile {
    pub fn new(path: PathBuf) -> Self {
        Self { path }
    }
}

impl Monitor for StatsFile {
    fn display(
        &mut self,
        manager: &mut ClientStatsManager,
        _event_msg: &str,
        _sender_id: ClientId,
    ) -> Result<(), Error> {
        let start = manager.start_time();
        let clients = || {
            manager
                .client_stats()
                .values()
                .filter(|client| client.enabled())
        };
        // Each client keeps its own coverage map; report the largest.
        let edges = clients()
            .filter_map(|client| match client.get_user_stats("coverage")?.value() {
                UserStatsValue::Ratio(hit, _) => Some(*hit),
                _ => None,
            })
            .max()
            .unwrap_or(0);
        let latest = |times: &mut dyn Iterator<Item = Duration>| {
            times
                .max()
                .filter(|&time| time > start)
                .map(|time| time.as_secs_f64())
        };
        let last_new_corpus = latest(&mut clients().map(|client| client.last_corpus_time()));
        let last_new_objective = latest(&mut clients().map(|client| client.last_objective_time()));
        let global = manager.global_stats();
        let stats = json!({
            "run_time": global.run_time.as_secs_f64(),
            "clients": global.client_stats_count,
            "executions": global.total_execs,
            "exec_sec": global.execs_per_sec,
            "corpus": global.corpus_size,
            "objectives": global.objective_size,
            "edges": edges,
            "last_new_corpus": last_new_corpus,
            "last_new_objective": last_new_objective,
        });
        // Replace the file in one step, so a reader never sees half of it.
        let partial = self.path.with_extension("json.tmp");
        fs::write(&partial, format!("{stats}\n"))?;
        fs::rename(&partial, &self.path)?;
        Ok(())
    }
}
