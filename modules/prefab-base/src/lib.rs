use std::io::{BufRead, IoSlice, Read, Write};

use bitflags::bitflags;
use peridot::{AssetID, FromAssetBlob, LogicalAssetData};
use peridot_math::{QuaternionF32, Vector3F32};
use peridot_serialization_utils::{PascalStr, PascalString, VariableULong};
use vectored_io_helper::{mkioslicem_field, read_vectored_all, write_vectored_all};

#[derive(Debug, Clone)]
pub struct GeneratedPrefabAsset {
    pub root_entity: GeneratedPrefabEntity,
}
impl LogicalAssetData for GeneratedPrefabAsset {
    const ASSET_TYPE: peridot::AssetType = peridot::ASSET_TYPE_PREFAB_BASE;
}
impl FromAssetBlob for GeneratedPrefabAsset {
    type Error = AssetReadError;

    #[inline(always)]
    fn from_asset_blob<'a, Blob: peridot::AssetBlob + 'a>(blob: Blob) -> Result<Self, Self::Error> {
        Self::read(&mut std::io::BufReader::new(
            peridot_native_io::RandomBlobReadSeekAdapter::new(blob),
        ))
    }
}
impl GeneratedPrefabAsset {
    pub fn write(&self, w: &mut (impl Write + ?Sized)) -> std::io::Result<()> {
        // endian marker
        w.write_all(&0x1234u16.to_ne_bytes())?;

        self.root_entity.write(w)?;

        Ok(())
    }

    pub fn read(r: &mut (impl BufRead + ?Sized)) -> Result<Self, AssetReadError> {
        let mut endian_marker = [0u8; 2];
        r.read_exact(&mut endian_marker)?;
        let endian_marker = u16::from_ne_bytes(endian_marker);
        let is_native_endian = if endian_marker == 0x1234 {
            true
        } else if endian_marker.swap_bytes() == 0x1234 {
            false
        } else {
            return Err(AssetReadError::InvalidEndianMarker);
        };

        let root_entity = GeneratedPrefabEntity::read(r, is_native_endian)?;

        Ok(Self { root_entity })
    }
}

#[derive(thiserror::Error, Debug)]
pub enum AssetReadError {
    #[error("invalid endian marker")]
    InvalidEndianMarker,
    #[error(transparent)]
    IO(#[from] std::io::Error),
}

#[derive(Debug, Clone)]
pub struct GeneratedPrefabEntity {
    pub name: String,
    pub transform: GeneratedPrefabEntityTransformData,
    pub render: Option<GeneratedPrefabEntityRenderData>,
}
impl GeneratedPrefabEntity {
    fn write(&self, w: &mut (impl Write + ?Sized)) -> std::io::Result<()> {
        let mut content_flags = GeneratedPrefabEntityContentFlags::empty();
        if self.render.is_some() {
            content_flags.insert(GeneratedPrefabEntityContentFlags::HAS_RENDER);
        }

        w.write_all(&[content_flags.bits()])?;
        PascalStr(&self.name).write(w)?;
        self.transform.write(w)?;
        if let Some(ref x) = self.render {
            x.write(w)?;
        }

        // place children data after values
        VariableULong(self.transform.children.len() as _).write(w)?;
        for c in self.transform.children.iter() {
            c.write(w)?;
        }

        Ok(())
    }

    fn read(r: &mut (impl BufRead + ?Sized), is_native_endian: bool) -> std::io::Result<Self> {
        let mut bytes = [0u8];
        r.read_exact(&mut bytes)?;
        let content_flags = GeneratedPrefabEntityContentFlags::from_bits_truncate(bytes[0]);

        let PascalString(name) = PascalString::read(r)?;
        let mut transform = GeneratedPrefabEntityTransformData::read(r, is_native_endian)?;
        let render = if content_flags.contains(GeneratedPrefabEntityContentFlags::HAS_RENDER) {
            Some(GeneratedPrefabEntityRenderData::read(r)?)
        } else {
            None
        };

        let VariableULong(child_count) = VariableULong::read(r)?;
        transform.children.reserve(child_count as _);
        for _ in 0..child_count {
            transform.children.push(Self::read(r, is_native_endian)?);
        }

        Ok(Self {
            name,
            transform,
            render,
        })
    }
}

bitflags! {
    #[derive(Debug, Clone, Copy)]
    struct GeneratedPrefabEntityContentFlags : u8 {
        const HAS_RENDER = 0x01;
    }
}

#[derive(Debug, Clone)]
pub struct GeneratedPrefabEntityTransformData {
    pub position: Vector3F32,
    pub rotation: QuaternionF32,
    pub scale: Vector3F32,
    pub children: Vec<GeneratedPrefabEntity>,
}
impl GeneratedPrefabEntityTransformData {
    fn write(&self, w: &mut (impl Write + ?Sized)) -> std::io::Result<()> {
        write_vectored_all(
            w,
            &mut [
                IoSlice::new(&self.position.0.to_ne_bytes()),
                IoSlice::new(&self.position.1.to_ne_bytes()),
                IoSlice::new(&self.position.2.to_ne_bytes()),
                IoSlice::new(&self.rotation.0.to_ne_bytes()),
                IoSlice::new(&self.rotation.1.to_ne_bytes()),
                IoSlice::new(&self.rotation.2.to_ne_bytes()),
                IoSlice::new(&self.rotation.3.to_ne_bytes()),
                IoSlice::new(&self.scale.0.to_ne_bytes()),
                IoSlice::new(&self.scale.1.to_ne_bytes()),
                IoSlice::new(&self.scale.2.to_ne_bytes()),
            ],
        )?;

        Ok(())
    }

    fn read(r: &mut (impl Read + ?Sized), is_native_endian: bool) -> std::io::Result<Self> {
        let mut sink = core::mem::MaybeUninit::<Self>::uninit();

        read_vectored_all(
            r,
            &mut [
                mkioslicem_field!(sink, Self, position.0),
                mkioslicem_field!(sink, Self, position.1),
                mkioslicem_field!(sink, Self, position.2),
                mkioslicem_field!(sink, Self, rotation.0),
                mkioslicem_field!(sink, Self, rotation.1),
                mkioslicem_field!(sink, Self, rotation.2),
                mkioslicem_field!(sink, Self, rotation.3),
                mkioslicem_field!(sink, Self, scale.0),
                mkioslicem_field!(sink, Self, scale.1),
                mkioslicem_field!(sink, Self, scale.2),
            ],
        )?;
        unsafe {
            sink.as_mut_ptr()
                .byte_add(core::mem::offset_of!(Self, children))
                .cast::<Vec<GeneratedPrefabEntity>>()
                .write(Vec::new());
        }

        if !is_native_endian {
            let sink = unsafe { &mut *sink.as_mut_ptr() };
            sink.position.0 = f32::from_bits(sink.position.0.to_bits().swap_bytes());
            sink.position.1 = f32::from_bits(sink.position.1.to_bits().swap_bytes());
            sink.position.2 = f32::from_bits(sink.position.2.to_bits().swap_bytes());
            sink.rotation.0 = f32::from_bits(sink.rotation.0.to_bits().swap_bytes());
            sink.rotation.1 = f32::from_bits(sink.rotation.1.to_bits().swap_bytes());
            sink.rotation.2 = f32::from_bits(sink.rotation.2.to_bits().swap_bytes());
            sink.rotation.3 = f32::from_bits(sink.rotation.3.to_bits().swap_bytes());
            sink.scale.0 = f32::from_bits(sink.scale.0.to_bits().swap_bytes());
            sink.scale.1 = f32::from_bits(sink.scale.1.to_bits().swap_bytes());
            sink.scale.2 = f32::from_bits(sink.scale.2.to_bits().swap_bytes());
        }

        Ok(unsafe { sink.assume_init() })
    }
}

#[derive(Debug, Clone)]
pub struct GeneratedPrefabEntityRenderData {
    pub mesh: AssetID,
    pub material: AssetID,
}
impl GeneratedPrefabEntityRenderData {
    fn write(&self, w: &mut (impl Write + ?Sized)) -> std::io::Result<()> {
        write_vectored_all(
            w,
            &mut [
                IoSlice::new(self.mesh.as_bytes()),
                IoSlice::new(self.material.as_bytes()),
            ],
        )
    }

    fn read(r: &mut (impl Read + ?Sized)) -> std::io::Result<Self> {
        let mut sink = core::mem::MaybeUninit::<Self>::uninit();
        read_vectored_all(
            r,
            &mut [
                mkioslicem_field!(sink, Self, mesh),
                mkioslicem_field!(sink, Self, material),
            ],
        )?;

        Ok(unsafe { sink.assume_init() })
    }
}
