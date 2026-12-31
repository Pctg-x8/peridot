//! Opening Project Data

use std::path::PathBuf;

use crate::ApplicationAccess;

pub(super) struct State {
    pub(super) name: String,
    pub(super) root_dir: PathBuf,
}
impl State {
    pub(super) fn new(root_dir: PathBuf) -> Self {
        Self {
            name: "New Project".into(),
            root_dir,
        }
    }
}

pub fn name(state: &(impl ApplicationAccess + ?Sized)) -> &str {
    &state.application().project.name
}
