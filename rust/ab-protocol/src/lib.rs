//! The lines `translate-native` prints and `translate-ab` reads: the printer (`lines`) and the
//! parser (`listing`) live in one crate that both programs link, so they cannot drift apart.

pub mod lines;
pub mod listing;
