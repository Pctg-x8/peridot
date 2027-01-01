use std::path::{Path, PathBuf};

use crate::{ApplicationAccess, ApplicationMutableAccess};

pub(super) struct State {
    breadcumbs: Vec<String>,
}
impl State {
    pub(super) fn new() -> Self {
        Self {
            breadcumbs: vec!["Project Root".into()],
        }
    }
}

pub fn breadcumb_elements(state: &(impl ApplicationAccess + ?Sized)) -> &[String] {
    &state.application().asset_explorer.breadcumbs
}

pub fn move_dir_by_breadcumb_index(
    state: &mut (impl ApplicationMutableAccess + ?Sized),
    index: usize,
) {
    state
        .application_mut()
        .asset_explorer
        .breadcumbs
        .truncate(index + 1);
    state.dispatch_view_feedback(ViewFeedbackCurrentDirectoryChanged);
}

pub fn breadcumb_next_directory_list(
    state: &(impl ApplicationAccess + ?Sized),
    index: usize,
) -> Vec<String> {
    let app = state.application();
    let base_dir = app
        .asset_explorer
        .breadcumbs
        .iter()
        .skip(1)
        .take(index)
        .fold(app.project.root_dir.clone(), |a, b| a.join(b));

    let mut candidates = std::fs::read_dir(base_dir)
        .expect("read_dir")
        .filter_map(|e| {
            let e = e.expect("read_dir.element");

            if e.metadata().expect("read_dir.element.metadata").is_dir() {
                Some(e.file_name().into_string().expect("invalid str"))
            } else {
                None
            }
        })
        .collect::<Vec<_>>();
    candidates.sort();
    candidates
}

pub fn move_dir_by_breadcumb_index_and_next_directory(
    state: &mut (impl ApplicationMutableAccess + ?Sized),
    breadcumb_index: usize,
    next_directory_name: String,
) {
    let app = state.application_mut();
    app.asset_explorer.breadcumbs.truncate(breadcumb_index + 1);
    app.asset_explorer.breadcumbs.push(next_directory_name);

    state.dispatch_view_feedback(ViewFeedbackCurrentDirectoryChanged);
}

pub fn current_path(state: &(impl ApplicationAccess + ?Sized)) -> PathBuf {
    let app = state.application();

    app.asset_explorer
        .breadcumbs
        .iter()
        .skip(1)
        .fold(app.project.root_dir.clone(), |a, b| a.join(b))
}

pub enum FileEntryType {
    File,
    Directory,
}

pub struct FileEntry {
    pub name: String,
    pub r#type: FileEntryType,
}

pub fn current_dir_entries(state: &(impl ApplicationAccess + ?Sized)) -> Vec<FileEntry> {
    let mut entries = std::fs::read_dir(current_path(state))
        .expect("read_dir")
        .filter_map(|e| {
            let e = e.expect("read_dir.iter");
            let name = e.file_name();

            if Path::new(&name).extension().is_some_and(|x| x == "p-meta") {
                // hide metadata files from asset explorer
                return None;
            }

            let Some(name) = name
                .into_string()
                .inspect_err(|e| tracing::error!(reason = ?e, "invalid file name"))
                .ok()
            else {
                return None;
            };

            Some(FileEntry {
                name,
                r#type: if e.metadata().is_ok_and(|e| e.is_dir()) {
                    FileEntryType::Directory
                } else {
                    FileEntryType::File
                },
            })
        })
        .collect::<Vec<_>>();
    entries.sort_by(|a, b| a.name.cmp(&b.name));
    entries
}

pub fn interact(state: &mut (impl ApplicationMutableAccess + ?Sized), e: &FileEntry) {
    match e.r#type {
        FileEntryType::File => {}
        FileEntryType::Directory => {
            state
                .application_mut()
                .asset_explorer
                .breadcumbs
                .push(e.name.clone());
            state.dispatch_view_feedback(ViewFeedbackCurrentDirectoryChanged);
        }
    }
}

pub struct ViewFeedbackCurrentDirectoryChanged;
