use crate::Label;

#[derive(Debug, Default)]
pub struct Counter {
    value: u32,
}

impl Counter {
    pub fn add(&mut self, amount: u32) {
        self.value += amount;
    }

    pub fn value(&self) -> u32 {
        self.value
    }
}

impl Label for Counter {
    fn label(&self) -> String {
        format!("count: {}", self.value)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn adds_values() {
        let mut counter = Counter::default();
        counter.add(2);
        assert_eq!(counter.value(), 2);
    }
}
