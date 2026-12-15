use std::path::Path;

use crate::{AssetProcessContext, AssetProcessResult, MetadataAccess, ProcessTargetFileData};

macro_rules! concat_2str_const {
    ($a: expr, $b: expr) => {{
        const LEN: usize = $a.len() + $b.len();
        const fn combine(a: &'static str, b: &'static str) -> [u8; LEN] {
            let mut sink = [0u8; LEN];
            unsafe {
                core::ptr::copy_nonoverlapping(a.as_ptr(), sink.as_mut_ptr(), a.len());
                core::ptr::copy_nonoverlapping(b.as_ptr(), sink.as_mut_ptr().add(a.len()), b.len());
            }

            sink
        }

        const COMBINED: [u8; LEN] = const { combine($a, $b) };
        const { unsafe { core::str::from_utf8_unchecked(&COMBINED) } }
    }};
}

#[derive(thiserror::Error, Debug)]
pub enum SoundAssetProcessError {
    #[error("Failed to copy asset file: {0}")]
    CopyFailed(std::io::Error),
}

pub struct SoundAssetProcessor;
impl SoundAssetProcessor {
    const META_KEY_PREFIX: &str = "io.ct2.peridot.asset-processor.sound";

    const META_GENERATED_ASSET_ID_KEY: &str =
        concat_2str_const!(SoundAssetProcessor::META_KEY_PREFIX, ".generated-asset-id");
}
impl crate::AssetProcessor for SoundAssetProcessor {
    fn can_process(&self, source_path: &Path) -> bool {
        source_path
            .extension()
            .is_some_and(|x| x == "wav" || x == "mp3" || x == "ogg" || x == "flac")
    }

    fn process(
        &self,
        source_path: &Path,
        data: &ProcessTargetFileData,
        asset_group_id: peridot::AssetID,
        metadata: &mut MetadataAccess,
        ctx: &mut AssetProcessContext,
    ) -> Result<AssetProcessResult, Box<dyn std::error::Error>> {
        if !data.is_dirty {
            return Ok(AssetProcessResult::Skipped);
        }

        // TODO: convert to what?
        let asset_id = ctx.acquire_asset_id(
            metadata,
            Self::META_GENERATED_ASSET_ID_KEY.into(),
            &asset_group_id,
            peridot::ASSET_TYPE_SOUND,
            0,
        );
        std::fs::copy(source_path, ctx.prepare_runtime_asset_output(&asset_id))
            .map_err(SoundAssetProcessError::CopyFailed)?;

        Ok(AssetProcessResult::Ok)
    }
}
