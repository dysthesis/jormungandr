const READY: &str = "READY";

#[derive(Clone, Debug)]
struct Counter {
    values: Vec<i32>,
}

impl Counter {
    fn total(&self) -> i32 {
        self.values.iter().sum()
    }

    fn describe(&self) -> String {
        format!("[{}] lower: {}", READY, self.total())
    }
}

// Half-written edits below.
fn unfinished() {
    let values = vec![1, 2;
    let label = "stray;
}
