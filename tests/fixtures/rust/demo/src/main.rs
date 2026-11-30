use ide_model::{counter::Counter, labelled};

fn main() {
    let mut counter = Counter::default();
    counter.add(3);
    println!("{}", labelled!(counter));
}
