use std::path::Path;

use bedrock as br;
use ktx::Texture;
use peridot_asset_processing::{
    AssetProcessContext, AssetProcessResult, MetadataAccess, ProcessTargetFileData,
};

use crate::{
    StdTexture2DAssetGenerated, StdTextureSamplerAddressingMode, StdTextureSamplerConfig,
    StdTextureSamplerFilteringMode,
};

pub struct AssetProcessor;
impl AssetProcessor {
    const META_OPT_TYPE_KEY: &str = "peridot.type";
    const META_OPT_UASTC_LEVEL_KEY: &str = "peridot.image.uastc-level";
    const META_OPT_ZSTD_LEVEL_KEY: &str = "peridot.image.zstd-level";
    const META_OPT_GENERATE_MIPMAPS_KEY: &str = "peridot.image.generate-mipmaps";
    const META_GENERATED_ASSET_ID_KEY: &str =
        "io.ct2.peridot.image.asset-processor.generated-asset-id";
}
impl peridot_asset_processing::AssetProcessor for AssetProcessor {
    fn can_process(&self, source_path: &Path) -> bool {
        source_path
            .extension()
            .is_some_and(|x| x == "png" || x == "jpg" || x == "tiff" || x == "bmp" || x == "tga")
    }

    #[tracing::instrument(skip(self, ctx, metadata))]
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

        let r#type = metadata
            .get(Self::META_OPT_TYPE_KEY)
            .and_then(AssetType::from_metadata_value)
            .unwrap_or_default();
        if r#type == AssetType::Sprite {
            tracing::trace!("skipping `sprite` asset (packed by sprite atlas processor)");
            return Ok(AssetProcessResult::Skipped);
        }

        let asset_id = ctx.acquire_asset_id(
            metadata,
            Self::META_GENERATED_ASSET_ID_KEY.into(),
            &asset_group_id,
            peridot::ASSET_TYPE_IMAGE2D,
            0,
        );
        let img = image::open(source_path).map_err(ImageAssetProcessError::OpenFailed)?;

        let uastc_level_flag = metadata
            .get(Self::META_OPT_UASTC_LEVEL_KEY)
            .and_then(|x| match x {
                x if x.eq_ignore_ascii_case("slower") => {
                    Some(ktx::ffi::KTX_PACK_UASTC_LEVEL_VERYSLOW)
                }
                x if x.eq_ignore_ascii_case("slow") => Some(ktx::ffi::KTX_PACK_UASTC_LEVEL_SLOWER),
                x if x.eq_ignore_ascii_case("default") => {
                    Some(ktx::ffi::KTX_PACK_UASTC_LEVEL_DEFAULT)
                }
                x if x.eq_ignore_ascii_case("fast") => Some(ktx::ffi::KTX_PACK_UASTC_LEVEL_FASTER),
                x if x.eq_ignore_ascii_case("fastest") => {
                    Some(ktx::ffi::KTX_PACK_UASTC_LEVEL_FASTEST)
                }
                _ => None,
            })
            .unwrap_or(ktx::ffi::KTX_PACK_UASTC_LEVEL_DEFAULT);
        let zstd_level = metadata
            .get(Self::META_OPT_ZSTD_LEVEL_KEY)
            .and_then(|x| x.parse().ok())
            .unwrap_or(11);
        let generate_mipmaps = metadata
            .get(Self::META_OPT_GENERATE_MIPMAPS_KEY)
            .and_then(|x| match x {
                x if x.eq_ignore_ascii_case("true") => Some(true),
                x if x.eq_ignore_ascii_case("false") => Some(false),
                _ => None,
            })
            .unwrap_or(false);

        let rgba8 = img.to_rgba8();
        let data_ref = rgba8.as_raw();
        let mut ktx = ktx::Texture2::new(
            &ktx::ffi::ktxTextureCreateInfo {
                glInternalformat: 0,
                vkFormat: br::vk::VK_FORMAT_R8G8B8A8_UNORM as _,
                pDfd: core::ptr::null_mut(),
                baseWidth: img.width(),
                baseHeight: img.height(),
                baseDepth: 1,
                numDimensions: 2,
                numLevels: 1,
                numLayers: 1,
                numFaces: 1,
                isArray: false,
                generateMipmaps: generate_mipmaps,
            },
            true,
        )
        .map_err(ImageAssetProcessError::CreateKtx2Failed)?;
        ktx.set_image_from_memory(0, 0, 0, data_ref).map_err(|e| {
            ImageAssetProcessError::Ktx2OperationFailure("set_image_from_memory", e)
        })?;
        ktx.compress_basis_ex(
            &mut ktx::BasisParams::new()
                .uastc()
                .uastc_flags(uastc_level_flag)
                .uastc_rdo(),
        )
        .map_err(|e| ImageAssetProcessError::Ktx2OperationFailure("compress_basis_ex", e))?;
        ktx.deflate_zstd(zstd_level)
            .map_err(|e| ImageAssetProcessError::Ktx2OperationFailure("deflate_zstd", e))?;

        StdTexture2DAssetGenerated {
            tex: ktx,
            sampler: StdTextureSamplerConfig::from_metadata(metadata),
            buf: data_ref,
        }
        .write(
            &mut std::fs::File::options()
                .create(true)
                .write(true)
                .truncate(true)
                .open(ctx.prepare_runtime_asset_output(&asset_id))
                .map_err(ImageAssetProcessError::WriteFailed)?,
        )
        .map_err(ImageAssetProcessError::WriteFailed)?;

        Ok(AssetProcessResult::Ok)
    }
}

#[derive(thiserror::Error, Debug)]
pub enum ImageAssetProcessError {
    #[error("Failed to open asset: {0}")]
    OpenFailed(image::ImageError),
    #[error("Failed to create ktx2 texture: {0:?}")]
    CreateKtx2Failed(ktx::Error),
    #[error("Ktx2 Operation Failure({0}): {1:?}")]
    Ktx2OperationFailure(&'static str, ktx::Error),
    #[error("invalid utf-8 sequence in out path")]
    InvalidOutPath,
    #[error("Nul byte in out path")]
    NulByteInOutPath(std::ffi::NulError),
    #[error("write failed: {0}")]
    WriteFailed(std::io::Error),
}

#[derive(Default, PartialEq, Eq)]
pub enum AssetType {
    #[default]
    Texture,
    Sprite,
}
impl AssetType {
    pub fn from_metadata_value(value: &str) -> Option<Self> {
        if value.eq_ignore_ascii_case("texture") {
            return Some(Self::Texture);
        }
        if value.eq_ignore_ascii_case("sprite") {
            return Some(Self::Sprite);
        }

        None
    }
}

const META_OPT_SMP_MIN_FILTER_KEY: &str = "io.ct2.peridot.image.sampler.min-filter";
const META_OPT_SMP_MAG_FILTER_KEY: &str = "io.ct2.peridot.image.sampler.mag-filter";
const META_OPT_SMP_ADDRESSING_U_KEY: &str = "io.ct2.peridot.image.sampler.addressing.u";
const META_OPT_SMP_ADDRESSING_V_KEY: &str = "io.ct2.peridot.image.sampler.addressing.v";
const META_OPT_SMP_ADDRESSING_W_KEY: &str = "io.ct2.peridot.image.sampler.addressing.w";

impl StdTextureSamplerConfig {
    pub fn from_metadata(metadata: &MetadataAccess) -> Self {
        let mut sink = Self::default();

        if let Some(v) = metadata.get(META_OPT_SMP_MIN_FILTER_KEY) {
            sink.min_filter = StdTextureSamplerFilteringMode::parse_meta_value(v.trim())
                .unwrap_or_else(|| {
                    tracing::warn!(value = ?v, "invalid min-filter value");
                    Default::default()
                });
        }
        if let Some(v) = metadata.get(META_OPT_SMP_MAG_FILTER_KEY) {
            sink.mag_filter = StdTextureSamplerFilteringMode::parse_meta_value(v.trim())
                .unwrap_or_else(|| {
                    tracing::warn!(value = ?v, "invalid mag-filter value");
                    Default::default()
                });
        }
        if let Some(v) = metadata.get(META_OPT_SMP_ADDRESSING_U_KEY) {
            sink.addressing_u = StdTextureSamplerAddressingMode::parse_meta_value(v.trim())
                .unwrap_or_else(|| {
                    tracing::warn!(value = ?v, "invalid addressing value");
                    Default::default()
                });
        }
        if let Some(v) = metadata.get(META_OPT_SMP_ADDRESSING_V_KEY) {
            sink.addressing_v = StdTextureSamplerAddressingMode::parse_meta_value(v.trim())
                .unwrap_or_else(|| {
                    tracing::warn!(value = ?v, "invalid addressing value");
                    Default::default()
                });
        }
        if let Some(v) = metadata.get(META_OPT_SMP_ADDRESSING_W_KEY) {
            sink.addressing_w = StdTextureSamplerAddressingMode::parse_meta_value(v.trim())
                .unwrap_or_else(|| {
                    tracing::warn!(value = ?v, "invalid addressing value");
                    Default::default()
                });
        }

        sink
    }
}
