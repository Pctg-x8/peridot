use std::{
    collections::HashMap,
    path::{Path, PathBuf},
};

#[derive(serde::Deserialize, serde::Serialize)]
pub struct Project {
    pub app_package_id: String,
    pub title: Option<String>,
    pub entry_fn_name: Option<String>,
    pub asset_dir: Option<std::path::PathBuf>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub features: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub engine_features: Vec<String>,
    #[serde(default, skip_serializing_if = "PlatformOverrideMap::is_empty")]
    pub platform: PlatformOverrideMap,
}

#[derive(serde::Deserialize, serde::Serialize)]
pub struct PlatformOverrides {
    pub app_package_id: Option<String>,
    pub asset_dir: Option<std::path::PathBuf>,
    pub features: Option<Vec<String>>,
    pub engine_features: Option<Vec<String>>,
}

pub type PlatformOverrideMap = HashMap<String, PlatformOverrides>;

pub struct PlatformConfiguration<'s> {
    pub app_package_id: &'s str,
    pub asset_dir: Option<&'s std::path::Path>,
    pub features: &'s [String],
    pub engine_features: &'s [String],
}

impl Project {
    pub fn resolve_config<'x>(&'x self, platform: &str) -> PlatformConfiguration<'x> {
        let overrides = self.platform.get(platform);

        PlatformConfiguration {
            app_package_id: overrides
                .and_then(|o| o.app_package_id.as_deref())
                .unwrap_or(self.app_package_id.as_str()),
            asset_dir: overrides
                .and_then(|o| o.asset_dir.as_deref())
                .or(self.asset_dir.as_deref()),
            features: overrides
                .and_then(|o| o.features.as_ref())
                .unwrap_or(&self.features),
            engine_features: overrides
                .and_then(|o| o.engine_features.as_ref())
                .unwrap_or(&self.engine_features),
        }
    }

    #[inline(always)]
    pub fn serialize(&self) -> Result<String, toml::ser::Error> {
        toml::to_string_pretty(self)
    }

    #[inline(always)]
    pub fn from_str(str: &str) -> Result<Self, toml::de::Error> {
        toml::from_str(str)
    }

    #[inline(always)]
    pub fn locate_file(project_dir: impl AsRef<Path>) -> PathBuf {
        project_dir.as_ref().join("peridot.toml")
    }
}
