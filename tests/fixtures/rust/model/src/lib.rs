//! A cross-crate definition for navigation, rename and documentation checks.

pub mod counter;

/// A value with a short user-facing label.
pub trait Label {
    fn label(&self) -> String;
}

pub fn describe(value: &impl Label) -> String {
    value.label()
}

#[macro_export]
macro_rules! labelled {
    ($value:expr) => {
        $crate::describe(&$value)
    };
}
