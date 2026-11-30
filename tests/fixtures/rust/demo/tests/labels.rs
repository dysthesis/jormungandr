use ide_model::{counter::Counter, describe};

#[test]
fn describes_counter() {
    assert_eq!(describe(&Counter::default()), "count: 0");
}
