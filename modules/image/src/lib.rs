use core::pin::Pin;
use futures_io::AsyncRead;
use image::codecs::hdr::{HdrDecoder, HdrMetadata};
use image::{ImageDecoder, ImageError, ImageResult};
use ktx::Texture;
use peridot::{
    AssetBlob, DecodedPixelData, FromAssetBlob, FromAssetBlobAsync, LDRImageAsset,
    LogicalAssetData, PixelFormat,
};
use std::convert::{TryFrom, TryInto};
use std::io::{BufReader, Read, Seek, Write};

#[cfg(feature = "asset-processing")]
pub mod asset_processing;

fn load_image<D>(decoder: D) -> ImageResult<DecodedPixelData>
where
    D: ImageDecoder,
{
    let color = decoder.color_type();
    let (w, h) = decoder.dimensions();
    let mut pixels = Vec::with_capacity(decoder.total_bytes() as _);
    decoder.read_image(unsafe {
        core::mem::transmute::<&mut [core::mem::MaybeUninit<_>], &mut [_]>(
            pixels.spare_capacity_mut(),
        )
    })?;
    unsafe {
        pixels.set_len(pixels.capacity());
    }

    Ok(DecodedPixelData {
        pixels,
        size: peridot::math::Vector2(w as _, h as _),
        format: format_map(color),
        stride: w as _,
    })
}
fn format_map(fmt: image::ColorType) -> PixelFormat {
    match fmt {
        image::ColorType::Rgb8 => PixelFormat::RGB24,
        image::ColorType::Rgba8 => PixelFormat::RGBA32,
        image::ColorType::Rgb32F => PixelFormat::RGB96F,
        _ => unimplemented!("unsupported color type: {fmt:?}"),
    }
}

#[repr(transparent)]
pub struct PNG(pub DecodedPixelData);
#[repr(transparent)]
pub struct TGA(pub DecodedPixelData);
#[repr(transparent)]
pub struct TIFF(pub DecodedPixelData);
#[repr(transparent)]
pub struct WebP(pub DecodedPixelData);
#[repr(transparent)]
pub struct BMP(pub DecodedPixelData);
pub struct HDR {
    pub pixel_data: DecodedPixelData,
    pub hdr_metadata: HdrMetadata,
}

impl LogicalAssetData for PNG {
    const ASSET_TYPE: peridot::AssetType = peridot::ASSET_TYPE_IMAGE2D;
}
impl LogicalAssetData for TGA {
    const ASSET_TYPE: peridot::AssetType = peridot::ASSET_TYPE_IMAGE2D;
}
impl LogicalAssetData for TIFF {
    const ASSET_TYPE: peridot::AssetType = peridot::ASSET_TYPE_IMAGE2D;
}
impl LogicalAssetData for WebP {
    const ASSET_TYPE: peridot::AssetType = peridot::ASSET_TYPE_IMAGE2D;
}
impl LogicalAssetData for BMP {
    const ASSET_TYPE: peridot::AssetType = peridot::ASSET_TYPE_IMAGE2D;
}
impl LogicalAssetData for HDR {
    const ASSET_TYPE: peridot::AssetType = peridot::ASSET_TYPE_IMAGE2D;
}
impl FromAssetBlob for PNG {
    type Error = ImageError;

    fn from_asset_blob<'a, Blob: AssetBlob + 'a>(blob: Blob) -> Result<Self, ImageError> {
        image::codecs::png::PngDecoder::new(std::io::BufReader::new(
            peridot::native_io::RandomBlobReadSeekAdapter::new(blob),
        ))
        .and_then(load_image)
        .map(PNG)
    }
}
impl FromAssetBlob for TGA {
    type Error = ImageError;

    fn from_asset_blob<'a, Blob: AssetBlob + 'a>(blob: Blob) -> Result<Self, ImageError> {
        image::codecs::tga::TgaDecoder::new(std::io::BufReader::new(
            peridot::native_io::RandomBlobReadSeekAdapter::new(blob),
        ))
        .and_then(load_image)
        .map(TGA)
    }
}
impl FromAssetBlob for TIFF {
    type Error = ImageError;

    fn from_asset_blob<'a, Blob: AssetBlob + 'a>(blob: Blob) -> Result<Self, ImageError> {
        image::codecs::tiff::TiffDecoder::new(std::io::BufReader::new(
            peridot::native_io::RandomBlobReadSeekAdapter::new(blob),
        ))
        .and_then(load_image)
        .map(TIFF)
    }
}
impl FromAssetBlob for WebP {
    type Error = ImageError;

    fn from_asset_blob<'a, Blob: AssetBlob + 'a>(blob: Blob) -> Result<Self, ImageError> {
        image::codecs::webp::WebPDecoder::new(std::io::BufReader::new(
            peridot::native_io::RandomBlobReadSeekAdapter::new(blob),
        ))
        .and_then(load_image)
        .map(WebP)
    }
}
impl FromAssetBlob for BMP {
    type Error = ImageError;

    fn from_asset_blob<'a, Blob: AssetBlob + 'a>(blob: Blob) -> Result<Self, ImageError> {
        image::codecs::bmp::BmpDecoder::new(std::io::BufReader::new(
            peridot::native_io::RandomBlobReadSeekAdapter::new(blob),
        ))
        .and_then(load_image)
        .map(BMP)
    }
}
impl FromAssetBlob for HDR {
    type Error = ImageError;

    fn from_asset_blob<'a, Blob: AssetBlob + 'a>(blob: Blob) -> Result<Self, ImageError> {
        let reader = HdrDecoder::new(BufReader::new(
            peridot::native_io::RandomBlobReadSeekAdapter::new(blob),
        ))?;

        Ok(Self {
            hdr_metadata: reader.metadata(),
            pixel_data: load_image(reader)?,
        })
    }
}

impl LDRImageAsset for BMP {
    fn into_pixel_data_info(self) -> DecodedPixelData {
        self.0
    }
}
impl LDRImageAsset for PNG {
    fn into_pixel_data_info(self) -> DecodedPixelData {
        self.0
    }
}
impl LDRImageAsset for TGA {
    fn into_pixel_data_info(self) -> DecodedPixelData {
        self.0
    }
}
impl LDRImageAsset for TIFF {
    fn into_pixel_data_info(self) -> DecodedPixelData {
        self.0
    }
}
impl LDRImageAsset for WebP {
    fn into_pixel_data_info(self) -> DecodedPixelData {
        self.0
    }
}

#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum StdTextureSamplerAddressingMode {
    #[default]
    Wrap,
    Clamp,
    Mirror,
}
impl StdTextureSamplerAddressingMode {
    pub const fn parse_meta_value(v: &str) -> Option<Self> {
        match v {
            v if v.eq_ignore_ascii_case("wrap") || v.eq_ignore_ascii_case("repeat") => {
                Some(Self::Wrap)
            }
            v if v.eq_ignore_ascii_case("clamp") => Some(Self::Clamp),
            v if v.eq_ignore_ascii_case("mirror") || v.eq_ignore_ascii_case("mirrored") => {
                Some(Self::Mirror)
            }
            _ => None,
        }
    }
}
impl TryFrom<u8> for StdTextureSamplerAddressingMode {
    type Error = u8;

    #[inline(always)]
    fn try_from(value: u8) -> Result<Self, Self::Error> {
        if Self::Wrap as u8 <= value && value <= Self::Mirror as u8 {
            Ok(unsafe { core::mem::transmute::<u8, Self>(value) })
        } else {
            Err(value)
        }
    }
}

#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum StdTextureSamplerFilteringMode {
    Nearest,
    #[default]
    Linear,
}
impl StdTextureSamplerFilteringMode {
    pub const fn parse_meta_value(v: &str) -> Option<Self> {
        match v {
            v if v.eq_ignore_ascii_case("nearest") => Some(Self::Nearest),
            v if v.eq_ignore_ascii_case("linear") => Some(Self::Linear),
            _ => None,
        }
    }
}
impl TryFrom<u8> for StdTextureSamplerFilteringMode {
    type Error = u8;

    #[inline(always)]
    fn try_from(value: u8) -> Result<Self, Self::Error> {
        if Self::Nearest as u8 <= value && value <= Self::Linear as u8 {
            Ok(unsafe { core::mem::transmute::<u8, Self>(value) })
        } else {
            Err(value)
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Default)]
pub struct StdTextureSamplerConfig {
    pub min_filter: StdTextureSamplerFilteringMode,
    pub mag_filter: StdTextureSamplerFilteringMode,
    pub addressing_u: StdTextureSamplerAddressingMode,
    pub addressing_v: StdTextureSamplerAddressingMode,
    pub addressing_w: StdTextureSamplerAddressingMode,
}
impl StdTextureSamplerConfig {
    fn write(&self, w: &mut (impl Write + ?Sized)) -> std::io::Result<()> {
        // byte1: X(addressing_u:3)(mag_filter:2)(min_filter:2)
        // byte2: XX(addressing_w:3)(addressing_v:3)

        let byte1 = ((self.addressing_u as u8 & 0x07) << 4)
            | ((self.mag_filter as u8 & 0x03) << 2)
            | (self.min_filter as u8 & 0x03);
        let byte2 = ((self.addressing_w as u8 & 0x07) << 3) | (self.addressing_v as u8 & 0x07);
        w.write_all(&[byte1, byte2])
    }

    fn read(r: &mut (impl Read + ?Sized)) -> std::io::Result<Self> {
        let mut bytes = [0u8; 2];
        r.read_exact(&mut bytes)?;

        Ok(Self::reconstruct(bytes))
    }

    async fn read_async(
        r: core::pin::Pin<&mut (impl AsyncRead + ?Sized)>,
    ) -> std::io::Result<Self> {
        let mut bytes = [const { core::mem::MaybeUninit::<u8>::uninit() }; 2];
        pinned_futures_helper::read_exact_async_pinned(r, &mut bytes).await?;

        Ok(Self::reconstruct(unsafe {
            core::mem::transmute::<[core::mem::MaybeUninit<_>; _], [_; _]>(bytes)
        }))
    }

    fn reconstruct(bytes: [u8; 2]) -> Self {
        let min_filter = bytes[0] & 0x03;
        let mag_filter = (bytes[0] >> 2) & 0x03;
        let addressing_u = (bytes[0] >> 4) & 0x07;
        let addressing_v = bytes[1] & 0x07;
        let addressing_w = (bytes[1] >> 3) & 0x07;

        Self {
            min_filter: unsafe {
                core::mem::transmute::<u8, StdTextureSamplerFilteringMode>(min_filter)
            },
            mag_filter: unsafe {
                core::mem::transmute::<u8, StdTextureSamplerFilteringMode>(mag_filter)
            },
            addressing_u: unsafe {
                core::mem::transmute::<u8, StdTextureSamplerAddressingMode>(addressing_u)
            },
            addressing_v: unsafe {
                core::mem::transmute::<u8, StdTextureSamplerAddressingMode>(addressing_v)
            },
            addressing_w: unsafe {
                core::mem::transmute::<u8, StdTextureSamplerAddressingMode>(addressing_w)
            },
        }
    }
}

pub struct StdTexture2DAssetGenerated<'a> {
    pub tex: ktx::Owned<ktx::Texture2>,
    pub sampler: StdTextureSamplerConfig,
    pub buf: &'a [u8],
}
impl<'a> StdTexture2DAssetGenerated<'a> {
    pub fn write<W: Write + Seek>(&self, w: &mut W) -> std::io::Result<()> {
        self.sampler.write(w)?;

        struct WriteStreamData<'a, W> {
            ptr: &'a mut W,
            pos_base: u64,
        }
        extern "C" fn stream_read(
            _: *mut ktx::ffi::ktxStream,
            _: *mut core::ffi::c_void,
            _: usize,
        ) -> ktx::ffi::ktx_error_code_e {
            unimplemented!();
        }
        extern "C" fn stream_skip(
            _: *mut ktx::ffi::ktxStream,
            _: usize,
        ) -> ktx::ffi::ktx_error_code_e {
            unimplemented!();
        }
        extern "C" fn stream_write<W: Write>(
            this: *mut ktx::ffi::ktxStream,
            src: *const core::ffi::c_void,
            size: usize,
            count: usize,
        ) -> ktx::ffi::ktx_error_code_e {
            let writer =
                unsafe { &mut *((*this).data.custom_ptr.address as *mut WriteStreamData<W>) };
            writer
                .ptr
                .write_all(unsafe { core::slice::from_raw_parts(src.cast::<u8>(), size * count) })
                .expect("stream_write");
            0
        }
        extern "C" fn stream_getpos<W: Seek>(
            this: *mut ktx::ffi::ktxStream,
            pos: *mut i64,
        ) -> ktx::ffi::ktx_error_code_e {
            let writer =
                unsafe { &mut *((*this).data.custom_ptr.address as *mut WriteStreamData<W>) };
            unsafe {
                pos.write(
                    (writer
                        .ptr
                        .stream_position()
                        .expect("writer.stream_position")
                        - writer.pos_base)
                        .try_into()
                        .expect("invalid pos"),
                );
            }
            0
        }
        extern "C" fn stream_setpos(
            _: *mut ktx::ffi::ktxStream,
            _: i64,
        ) -> ktx::ffi::ktx_error_code_e {
            unimplemented!();
        }
        extern "C" fn stream_getsize(
            _: *mut ktx::ffi::ktxStream,
            _: *mut usize,
        ) -> ktx::ffi::ktx_error_code_e {
            unimplemented!();
        }
        extern "C" fn stream_destruct(_: *mut ktx::ffi::ktxStream) {
            println!("destruct");
        }

        let mut writer_stream_data = WriteStreamData {
            pos_base: w.stream_position().expect("stream_position"),
            ptr: w,
        };
        let mut stream = ktx::ffi::ktxStream {
            read: stream_read,
            skip: stream_skip,
            write: stream_write::<W>,
            getpos: stream_getpos::<W>,
            setpos: stream_setpos,
            getsize: stream_getsize,
            destruct: stream_destruct,
            r#type: ktx::ffi::eStreamTypeCustom,
            data: ktx::ffi::ktxStreamData {
                custom_ptr: ktx::ffi::ktxStreamDataCustomPtr {
                    address: core::ptr::from_mut(&mut writer_stream_data).cast(),
                    allocatorAddress: core::ptr::null_mut(),
                    size: 0,
                },
            },
            readpos: 0,
            closeOnDestruct: false,
        };
        unsafe {
            self.tex
                .write_to_stream_raw(&mut stream)
                .expect("content.write_to_stream_raw");
        }

        Ok(())
    }
}

pub struct StdTexture2DAsset {
    pub tex: ktx::Owned<ktx::Texture2>,
    pub sampler: StdTextureSamplerConfig,
    #[allow(dead_code)]
    pub buf: Pin<Box<[u8]>>,
}
impl LogicalAssetData for StdTexture2DAsset {
    const ASSET_TYPE: peridot::AssetType = peridot::ASSET_TYPE_IMAGE2D;
}
impl FromAssetBlob for StdTexture2DAsset {
    type Error = std::io::Error;

    fn from_asset_blob<'a, Blob: AssetBlob + 'a>(blob: Blob) -> Result<Self, Self::Error> {
        let mut step_reader = peridot_native_io::RandomBlobReadSeekAdapter::new(&blob);
        let sampler = StdTextureSamplerConfig::read(&mut step_reader)?;
        let data_offset = step_reader.readpos();

        let buf = blob.read_to_end(data_offset)?;
        let buf = Box::into_pin(buf.into_boxed_slice());
        let container = ktx::Texture2::from_memory(&buf, ktx::TextureCreateFlags::empty())
            .expect("Failed to load ktx2");

        Ok(Self {
            tex: container,
            sampler,
            buf,
        })
    }
}
impl FromAssetBlobAsync for StdTexture2DAsset {
    type Error = std::io::Error;

    fn from_asset_blob_async<'a, Blob: peridot::AssetBlobAsync + 'a>(
        blob: Blob,
    ) -> impl core::future::Future<Output = Result<Self, Self::Error>> {
        async move {
            let mut step_reader = core::pin::pin!(
                peridot_native_io::RandomBlobAsyncReadSeekAdapter::new(&blob)
            );
            let sampler = StdTextureSamplerConfig::read_async(step_reader.as_mut()).await?;
            let data_offset = step_reader.readpos();

            let buf = blob.read_to_end_async(data_offset).await?;
            let buf = Box::into_pin(buf.into_boxed_slice());
            let container = ktx::Texture2::from_memory(&buf, ktx::TextureCreateFlags::empty())
                .expect("Failed to load ktx2");

            Ok(Self {
                tex: container,
                sampler,
                buf,
            })
        }
    }
}
