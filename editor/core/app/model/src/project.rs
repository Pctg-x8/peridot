//! Opening Project Data

use std::path::{Path, PathBuf};

use peridot_project_manifest::Project;

use crate::ApplicationAccess;

pub(super) struct State {
    pub(super) name: String,
    pub(super) root_dir: PathBuf,
}
impl State {
    pub(super) fn new(root_dir: PathBuf) -> Self {
        let project_manifest = Self::try_load_project_manifest(&root_dir);

        Self {
            name: project_manifest
                .as_ref()
                .map_or("Unknown Project", |m| {
                    m.title.as_deref().unwrap_or("Unnamed Project")
                })
                .into(),
            root_dir,
        }
    }

    #[tracing::instrument(fields(project_dir = %project_dir.as_ref().display()))]
    fn try_load_project_manifest(project_dir: impl AsRef<Path>) -> Option<Project> {
        let content = std::fs::read_to_string(Project::locate_file(project_dir))
            .inspect_err(|e| tracing::error!(reason = %e, "Failed to read the project manifest"))
            .ok()?;

        Project::from_str(&content)
            .inspect_err(
                |e| tracing::error!(reason = %e, "Failed to deserialize the project manifest"),
            )
            .ok()
    }
}

pub fn name(state: &(impl ApplicationAccess + ?Sized)) -> &str {
    &state.application().project.name
}
