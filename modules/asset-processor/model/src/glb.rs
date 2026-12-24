use std::{
    collections::HashMap,
    fs::File,
    io::{BufReader, BufWriter, Read, Seek, SeekFrom, Write},
};

use peridot::{
    AssetID, LogicalAssetData,
    math::{One, Quaternion, Vector3, Zero},
};
use peridot_asset_processing::{AssetProcessContext, MetadataAccess};
use peridot_material::{
    CullingMode, MaterialAsset, MaterialPropertyBlock, MaterialPropertySlot, PrimitiveOrder,
};
use peridot_mesh::{
    Attribute, AttributeData, BufferElementType, Header, IndexStream, IndexType, PrimitiveTopology,
    SIGNATURE, StreamBuffer, VertexStream,
};
use peridot_prefab_base::{
    GeneratedPrefabAsset, GeneratedPrefabEntity, GeneratedPrefabEntityRenderData,
    GeneratedPrefabEntityTransformData,
};
use peridot_tp_gltf as gltf;

use crate::{DEFAULT_3D_PBR_SHADER_ASSET_ID, ProcessOptions};

macro_rules! file_assert {
    ($cond: expr, $msg: literal) => {
        if !$cond {
            return Err(ProcessError::FileCorruption($msg));
        }
    };
}

#[derive(thiserror::Error, Debug)]
pub enum ProcessError {
    #[error(transparent)]
    IO(#[from] std::io::Error),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    #[error("file corrupt: {0}")]
    FileCorruption(&'static str),
    #[error("file corrupt: invalid index buffer element type: {0:?}")]
    InvalidIndexBufferElementType(BufferElementType),
    #[error("too large index buffer")]
    TooLargeIndexBuffer,
    #[error("too many attributes")]
    TooManyAttributes,
    #[error("too many vertex streams")]
    TooManyVertexStreams,
    #[error("too many prefabs generated")]
    TooManyPrefabs,
}

pub fn process(
    mut r: BufReader<File>,
    asset_group_id: peridot::AssetID,
    opts: ProcessOptions,
    metadata: &mut peridot_asset_processing::MetadataAccess,
    ctx: &mut peridot_asset_processing::AssetProcessContext,
) -> Result<(), ProcessError> {
    let hdr = gltf::binary::Header::read(&mut r)?;
    // only v2 supported at this time
    file_assert!(hdr.version == 2, "unsupported glb version");

    let chunk0_hdr = gltf::binary::ChunkHeader::read(&mut r)?;
    file_assert!(
        chunk0_hdr.r#type == gltf::binary::ChunkType::Json,
        "chunk 0 must be a json"
    );
    let mut content = Vec::<u8>::with_capacity(chunk0_hdr.length as usize);
    r.read_exact(unsafe {
        core::mem::transmute::<&mut [core::mem::MaybeUninit<_>], &mut [_]>(
            &mut content.spare_capacity_mut()[..chunk0_hdr.length as usize],
        )
    })?;
    unsafe {
        content.set_len(chunk0_hdr.length as usize);
    }
    let content = unsafe { str::from_utf8_unchecked(&content) };
    r.seek(SeekFrom::Current(chunk0_hdr.padding_tail_length() as _))?; // skip for padding
    let bin_chunk_base = r.stream_position()?;
    let parsed = serde_json::from_str::<gltf::json::GLTF>(content)?;

    let buffers = parsed
        .buffers
        .iter()
        .enumerate()
        .map(|(n, b)| {
            if n == 0 && b.uri.is_none() {
                // first uri-null buffer is combined in glb file
                Buffer::Internal {
                    byte_length: b.byte_length,
                }
            } else {
                Buffer::External(b)
            }
        })
        .collect::<Vec<_>>();

    let internal_buffer_start = if buffers.iter().any(|x| matches!(x, Buffer::Internal { .. })) {
        r.seek(SeekFrom::Start(bin_chunk_base))?;
        let chunk1_hdr = gltf::binary::ChunkHeader::read(&mut r)?;
        file_assert!(
            chunk1_hdr.r#type == gltf::binary::ChunkType::Bin,
            "chunk 1 must be a bin"
        );

        Some(r.stream_position()?)
    } else {
        None
    };

    let mut generated_mat_asset_map = HashMap::new();
    if opts.extract_material {
        for (mat_index, mat) in parsed.materials.iter().enumerate() {
            let mat = MaterialAsset {
                shader: DEFAULT_3D_PBR_SHADER_ASSET_ID,
                properties: MaterialPropertyBlock {
                    map: [(
                        "materialProperties.roughness".into(),
                        MaterialPropertySlot::Float(mat.pbr_metallic_roughness.roughness_factor),
                    )]
                    .into_iter()
                    .collect(),
                },
                wireframed: false,
                culling: if mat.double_sided {
                    CullingMode::None
                } else {
                    CullingMode::Back
                },
                prim_order: PrimitiveOrder::CounterClockwise,
            };
            let mat_asset_id = ctx.acquire_asset_id(
                metadata,
                crate::Processor::meta_generated_material_asset_id_key(mat_index),
                &asset_group_id,
                peridot::ASSET_TYPE_MATERIAL,
                mat_index.try_into().expect("too many materials"),
            );
            mat.write(
                &mut std::fs::File::options()
                    .write(true)
                    .create(true)
                    .truncate(true)
                    .open(ctx.prepare_runtime_asset_output(&mat_asset_id))?,
            )?;

            generated_mat_asset_map.insert(mat_index, mat_asset_id);
        }
    }

    let mut generated_mesh_asset_map = HashMap::new();
    for (mesh_index, x) in parsed.meshes.iter().enumerate() {
        if !x.weights.is_empty() {
            tracing::warn!("TODO: mesh morphing is not supported by the processor");
        }

        for (prim_index, x) in x.primitives.iter().enumerate() {
            let topo = primitive_topology_from_gltf(x);

            #[derive(Debug)]
            struct SourceBufferData {
                buffer_index: usize,
                buffer_range: core::range::Range<usize>,
                byte_stride: usize,
            }
            let (mut index_stream, index_source_data) = if let Some(indices) = x.indices {
                let accessor = &parsed.accessors[indices];
                let buffer_view = match accessor.buffer_view {
                    Some(n) => &parsed.buffer_views[n],
                    None => todo!("accessor without buffer view"),
                };
                let buffer_element_type = buffer_element_type_from_accessor(accessor);

                (
                    IndexStream::Stream {
                        index_type: match buffer_element_type {
                            BufferElementType::Ushort => IndexType::UInt16,
                            e => return Err(ProcessError::InvalidIndexBufferElementType(e)),
                        },
                        buffer: StreamBuffer {
                            content_location: 0, // compute later
                            byte_length: (accessor.count * buffer_element_type.size())
                                .try_into()
                                .map_err(|_| ProcessError::TooLargeIndexBuffer)?,
                            device_alignment_requirement: buffer_element_type
                                .device_alignment_requirement(),
                        },
                    },
                    Some(SourceBufferData {
                        buffer_index: buffer_view.buffer,
                        buffer_range: (accessor.byte_offset + buffer_view.byte_offset
                            ..accessor.byte_offset
                                + buffer_view.byte_offset
                                + buffer_view.byte_length)
                            .into(),
                        byte_stride: buffer_view
                            .byte_stride
                            .unwrap_or(buffer_element_type.size()),
                    }),
                )
            } else {
                (IndexStream::None, None)
            };

            struct AttributeInfo {
                element_type: BufferElementType,
                source: SourceBufferData,
            }
            struct StreamInfo {
                attributes: HashMap<Attribute, AttributeInfo>,
            }
            let mut streams = Vec::new();
            let mut attribute_count = None;
            for (n, &x) in x.attributes.iter() {
                let Some(attr_name) = attribute_try_from_gltf_attr_name(n) else {
                    tracing::warn!(name = n, "[SKIP] unsupported attr name");
                    continue;
                };
                attr_name.assert_validate();

                let accessor = &parsed.accessors[x];
                let buffer_view = match accessor.buffer_view {
                    Some(n) => &parsed.buffer_views[n],
                    None => todo!("accessor without buffer view"),
                };
                let buffer_element_type = buffer_element_type_from_accessor(accessor);

                let stream_index = match attr_name {
                    // Positionのみ0にする
                    Attribute::Position => 0,
                    _ => 1,
                };
                while streams.len() <= stream_index {
                    streams.push(StreamInfo {
                        attributes: HashMap::new(),
                    });
                }
                match streams[stream_index].attributes.entry(attr_name) {
                    std::collections::hash_map::Entry::Occupied(e) => {
                        unreachable!("same attribute occured in a mesh primitive: {:?}", e.key());
                    }
                    std::collections::hash_map::Entry::Vacant(e) => {
                        e.insert(AttributeInfo {
                            element_type: buffer_element_type,
                            source: SourceBufferData {
                                buffer_index: buffer_view.buffer,
                                buffer_range: ((accessor.byte_offset + buffer_view.byte_offset)
                                    ..(accessor.byte_offset
                                        + buffer_view.byte_offset
                                        + buffer_view.byte_length))
                                    .into(),
                                byte_stride: buffer_view
                                    .byte_stride
                                    .unwrap_or(buffer_element_type.size()),
                            },
                        });
                    }
                }

                match attribute_count {
                    None => {
                        attribute_count = Some(accessor.count);
                    }
                    Some(count) => {
                        file_assert!(
                            count == accessor.count,
                            "accessor count is not unique in same mesh primitive"
                        );
                    }
                }
            }

            let attribute_count = attribute_count.unwrap_or(0);
            let mut stream_attributes = streams
                .into_iter()
                .map(|s| {
                    let mut attributes = s.attributes.into_iter().collect::<Vec<_>>();
                    attributes.sort_by_key(|x| x.0.order());

                    let mut attribute_data = Vec::with_capacity(attributes.len());
                    let mut offset = 0;
                    let mut device_alignment_requirement = 1;
                    for (a, x) in attributes {
                        attribute_data.push((
                            a,
                            AttributeData {
                                offset,
                                element_type: x.element_type,
                            },
                            x.source,
                        ));
                        offset += x.element_type.size() as u16;
                        // Note: 2^n想定 想定が崩れたら直す必要がある
                        device_alignment_requirement = device_alignment_requirement
                            .max(x.element_type.device_alignment_requirement());
                    }

                    Ok((
                        VertexStream {
                            buffer: StreamBuffer {
                                content_location: 0,
                                byte_length: (attribute_count * offset as usize) as _,
                                device_alignment_requirement,
                            },
                            attribute_count: attribute_data
                                .len()
                                .try_into()
                                .map_err(|_| ProcessError::TooManyAttributes)?,
                        },
                        attribute_data,
                    ))
                })
                .collect::<Result<Vec<_>, ProcessError>>()?;
            // println!("{index_stream:#?}");
            // println!("{index_source_data:#?}");
            // println!("{stream_attributes:#?}");

            let asset_id = ctx.acquire_asset_id(
                metadata,
                crate::Processor::meta_generated_mesh_asset_id_key(mesh_index * 1000 + prim_index),
                &asset_group_id,
                peridot::ASSET_TYPE_MESH,
                (mesh_index * 1000 + prim_index) as i32,
            );
            let mut mesh_out =
                BufWriter::new(File::create(ctx.prepare_runtime_asset_output(&asset_id))?);
            mesh_out.write_all(&SIGNATURE.to_ne_bytes())?;
            Header {
                primitive_topology: topo,
                vertex_stream_count: stream_attributes
                    .len()
                    .try_into()
                    .map_err(|_| ProcessError::TooManyVertexStreams)?,
            }
            .serialize(&mut mesh_out)?;

            // compute content offsets and write headers
            let mut content_offset = 4
                + Header::serialize_size()
                + index_stream.serialize_size()
                + stream_attributes
                    .iter()
                    .map(|(_, attrs)| {
                        VertexStream::serialize_size()
                            + attrs.len()
                                * (Attribute::serialize_size() + AttributeData::serialize_size())
                    })
                    .sum::<usize>();
            if let IndexStream::Stream { ref mut buffer, .. } = index_stream {
                buffer.content_location = content_offset as _;
                content_offset += buffer.byte_length as usize;
            }
            index_stream.serialize(&mut mesh_out)?;
            for (stream, attrs) in stream_attributes.iter_mut() {
                stream.buffer.content_location = content_offset as _;
                content_offset += stream.buffer.byte_length as usize;

                stream.serialize(&mut mesh_out)?;
                for (a, d, _) in attrs {
                    a.serialize(&mut mesh_out)?;
                    d.serialize(&mut mesh_out)?;
                }
            }

            // copy buffer data with transforming
            if let Some(source) = index_source_data {
                let dest_stride = match index_stream {
                    IndexStream::Stream {
                        index_type: IndexType::UInt16,
                        ..
                    } => 2,
                    IndexStream::Stream {
                        index_type: IndexType::UInt32,
                        ..
                    } => 4,
                    IndexStream::None => {
                        unreachable!("MeshIndexStream::None but index_source_data is some")
                    }
                };

                let mut source_ptr = source.buffer_range.start;
                while source_ptr < source.buffer_range.end {
                    // TODO: external buffer
                    r.seek(SeekFrom::Start(
                        internal_buffer_start.expect("no internal chunk found?")
                            + source_ptr as u64,
                    ))?;
                    let mut buffer = Vec::with_capacity(dest_stride);
                    r.read_exact(unsafe {
                        core::mem::transmute::<&mut [core::mem::MaybeUninit<_>], &mut [_]>(
                            &mut buffer.spare_capacity_mut()[..dest_stride],
                        )
                    })?;
                    unsafe {
                        buffer.set_len(dest_stride);
                    }
                    mesh_out.write_all(&buffer)?;

                    source_ptr += source.byte_stride;
                }
            }
            for (_, attrs) in stream_attributes {
                let dest_strides = attrs
                    .iter()
                    .map(|a| a.1.element_type.size())
                    .collect::<Vec<_>>();
                for n in 0..attribute_count {
                    for (a, &dest_stride) in attrs.iter().zip(dest_strides.iter()) {
                        let reader = match buffers[a.2.buffer_index] {
                            Buffer::Internal { byte_length } => {
                                let offset_in_buffer = a.2.buffer_range.start + n * a.2.byte_stride;
                                assert!(
                                    offset_in_buffer + dest_stride <= byte_length,
                                    "internal buffer read may out of range: {} <= {}",
                                    offset_in_buffer + dest_stride,
                                    byte_length
                                );

                                r.seek(SeekFrom::Start(
                                    internal_buffer_start.expect("no internal buffer chunk found?")
                                        + offset_in_buffer as u64,
                                ))?;
                                &mut r
                            }
                            Buffer::External(_) => todo!("external buffer support"),
                        };

                        let mut buffer = Vec::<u8>::with_capacity(dest_stride);
                        reader.read_exact(unsafe {
                            core::mem::transmute::<&mut [core::mem::MaybeUninit<_>], &mut [_]>(
                                &mut buffer.spare_capacity_mut()[..dest_stride],
                            )
                        })?;
                        unsafe {
                            buffer.set_len(dest_stride);
                        }

                        if matches!(
                            a.0,
                            Attribute::Position | Attribute::Normal | Attribute::Tangent
                        ) {
                            // gltfはzの向きがPeridotの想定と逆なので反転させる
                            unsafe {
                                *buffer.as_mut_ptr().byte_add(8).cast::<f32>() *= -1.0;
                            }
                        }

                        mesh_out.write_all(&buffer)?;
                    }
                }
            }

            generated_mesh_asset_map.insert((mesh_index, prim_index), asset_id);
        }
    }

    let mut default_material = None;
    let mut prefab_gen_ctx = PrefabGeneratorContext {
        mesh: &generated_mesh_asset_map,
        material: &generated_mat_asset_map,
        default_material: &mut default_material,
        ctx,
        metadata,
        asset_group_id: &asset_group_id,
    };
    for n in 0..parsed.scenes.len() {
        let scene_prefab_asset = GeneratedPrefabAsset {
            root_entity: generate_scene_prefab(&parsed, n, &mut prefab_gen_ctx),
        };

        let asset_id = prefab_gen_ctx.ctx.acquire_asset_id(
            prefab_gen_ctx.metadata,
            crate::Processor::meta_generated_prefab_asset_id_key(n),
            prefab_gen_ctx.asset_group_id,
            GeneratedPrefabAsset::ASSET_TYPE,
            n.try_into().map_err(|_| ProcessError::TooManyPrefabs)?,
        );
        scene_prefab_asset.write(
            &mut std::fs::File::options()
                .create(true)
                .truncate(true)
                .write(true)
                .open(prefab_gen_ctx.ctx.prepare_runtime_asset_output(&asset_id))?,
        )?;
    }

    Ok(())
}

struct PrefabGeneratorContext<'env, 'process_env> {
    pub material: &'env HashMap<usize, peridot::AssetID>,
    pub mesh: &'env HashMap<(usize, usize), peridot::AssetID>,
    pub default_material: &'env mut Option<peridot::AssetID>,
    ctx: &'env mut AssetProcessContext<'process_env>,
    metadata: &'env mut MetadataAccess,
    asset_group_id: &'env AssetID,
}
impl PrefabGeneratorContext<'_, '_> {
    pub fn request_default_material(&mut self) -> peridot::AssetID {
        self.default_material
            .get_or_insert_with(|| create_default_mat(self.ctx, self.metadata, self.asset_group_id))
            .clone()
    }
}

fn generate_scene_prefab(
    gltf: &peridot_tp_gltf::json::GLTF,
    scene_index: usize,
    ctx: &mut PrefabGeneratorContext,
) -> GeneratedPrefabEntity {
    let scene = &gltf.scenes[scene_index];

    GeneratedPrefabEntity {
        name: scene.name.as_deref().unwrap_or("Unnamed Scene").into(),
        transform: GeneratedPrefabEntityTransformData {
            position: Vector3::ZERO,
            rotation: Quaternion::ONE,
            scale: Vector3::ONE,
            children: scene
                .nodes
                .iter()
                .map(|&n| generate_node_prefab(gltf, n, ctx))
                .collect(),
        },
        render: None,
    }
}

fn generate_node_prefab(
    gltf: &peridot_tp_gltf::json::GLTF,
    node_index: usize,
    ctx: &mut PrefabGeneratorContext,
) -> GeneratedPrefabEntity {
    let node = &gltf.nodes[node_index];
    let mesh = node.mesh.map(|n| &gltf.meshes[n]);

    let children = node
        .children
        .iter()
        .map(|&n| generate_node_prefab(gltf, n, ctx))
        .collect::<Vec<_>>();
    if mesh.is_none_or(|m| m.primitives.len() <= 1) {
        // single mesh primitive or non-rendering node
        return GeneratedPrefabEntity {
            name: node.name.clone().unwrap_or_else(|| "Unnamed Entity".into()),
            transform: GeneratedPrefabEntityTransformData {
                position: Vector3(
                    node.translation[0],
                    node.translation[1],
                    node.translation[2],
                ),
                rotation: Quaternion(
                    node.rotation[0],
                    node.rotation[1],
                    node.rotation[2],
                    node.rotation[3],
                ),
                scale: Vector3(node.scale[0], node.scale[1], node.scale[2]),
                children,
            },
            render: mesh.and_then(|m| m.primitives.first()).and_then(|mp| {
                let Some(mesh) = ctx.mesh.get(&(node.mesh.expect("no mesh?"), 0)).cloned() else {
                    tracing::warn!("no mesh asset generated");
                    return None;
                };
                let mat = match mp.material {
                    None => ctx.request_default_material(),
                    Some(mat) => match ctx.material.get(&mat) {
                        None => {
                            tracing::warn!("no material asset generated");
                            return None;
                        }
                        Some(mat) => mat.clone(),
                    },
                };

                Some(GeneratedPrefabEntityRenderData {
                    mesh,
                    material: mat,
                })
            }),
        };
    }

    // generate child entity per mesh-primitive
    let mesh = mesh.expect("no mesh?");
    let mesh_index = node.mesh.expect("no mesh?");
    GeneratedPrefabEntity {
        name: node.name.clone().unwrap_or_else(|| "Unnamed Entity".into()),
        transform: GeneratedPrefabEntityTransformData {
            position: Vector3(
                node.translation[0],
                node.translation[1],
                node.translation[2],
            ),
            rotation: Quaternion(
                node.rotation[0],
                node.rotation[1],
                node.rotation[2],
                node.rotation[3],
            ),
            scale: Vector3(node.scale[0], node.scale[1], node.scale[2]),
            children: mesh
                .primitives
                .iter()
                .enumerate()
                .map(|(mp_index, mp)| GeneratedPrefabEntity {
                    name: format!(
                        "{}.{}.{mp_index}",
                        node.name.as_deref().unwrap_or("Unnamed Entity"),
                        mesh.name.as_deref().unwrap_or("Unnamed Mesh")
                    ),
                    transform: GeneratedPrefabEntityTransformData {
                        position: Vector3::ZERO,
                        rotation: Quaternion::ONE,
                        scale: Vector3::ONE,
                        children: vec![],
                    },
                    render: 'gen_render: {
                        let Some(mesh) = ctx.mesh.get(&(mesh_index, mp_index)).cloned() else {
                            tracing::warn!(
                                mesh_index,
                                prim_index = mp_index,
                                "no mesh asset generated"
                            );
                            break 'gen_render None;
                        };
                        let mat = match mp.material {
                            None => ctx.request_default_material(),
                            Some(mat) => match ctx.material.get(&mat) {
                                None => {
                                    tracing::warn!("no material asset generated");
                                    break 'gen_render None;
                                }
                                Some(mat) => mat.clone(),
                            },
                        };

                        Some(GeneratedPrefabEntityRenderData {
                            mesh,
                            material: mat,
                        })
                    },
                })
                .chain(children)
                .collect(),
        },
        render: None,
    }
}

fn create_default_mat(
    ctx: &mut AssetProcessContext,
    metadata: &mut MetadataAccess,
    asset_group_id: &AssetID,
) -> AssetID {
    let mat_asset_id = ctx.acquire_asset_id(
        metadata,
        crate::Processor::META_GENERATED_DEFAULT_MATERIAL_ASSET_ID_KEY.into(),
        asset_group_id,
        peridot::ASSET_TYPE_MATERIAL,
        -1,
    );
    MaterialAsset {
        shader: DEFAULT_3D_PBR_SHADER_ASSET_ID,
        properties: MaterialPropertyBlock {
            map: FromIterator::from_iter([(
                "materialProperties.roughness".into(),
                MaterialPropertySlot::Float(1.0),
            )]),
        },
        wireframed: false,
        culling: CullingMode::Back,
        prim_order: PrimitiveOrder::CounterClockwise,
    }
    .write(
        &mut std::fs::File::options()
            .write(true)
            .create(true)
            .truncate(true)
            .open(ctx.prepare_runtime_asset_output(&mat_asset_id))
            .expect("Failed to open default material asset"),
    )
    .expect("Failed to write default material asset");

    mat_asset_id
}

fn attribute_try_from_gltf_attr_name(name: &str) -> Option<Attribute> {
    if name.eq_ignore_ascii_case("position") {
        return Some(Attribute::Position);
    }

    if name.eq_ignore_ascii_case("normal") {
        return Some(Attribute::Normal);
    }

    if name.eq_ignore_ascii_case("tangent") {
        return Some(Attribute::Tangent);
    }

    if let Some(left) = name.strip_prefix("TEXCOORD_") {
        return Some(Attribute::Texcoord(left.parse().ok()?));
    }

    if let Some(left) = name.strip_prefix("COLOR_") {
        return Some(Attribute::Color(left.parse().ok()?));
    }

    if let Some(left) = name.strip_prefix("JOINTS_") {
        return Some(Attribute::Joints(left.parse().ok()?));
    }

    if let Some(left) = name.strip_prefix("WEIGHTS_") {
        return Some(Attribute::Weights(left.parse().ok()?));
    }

    None
}

fn primitive_topology_from_gltf(mesh_primitive: &gltf::json::MeshPrimitive) -> PrimitiveTopology {
    match mesh_primitive.mode {
        gltf::json::MESH_PRIMITIVE_MODE_POINTS => PrimitiveTopology::Points,
        gltf::json::MESH_PRIMITIVE_MODE_LINES => PrimitiveTopology::Lines,
        gltf::json::MESH_PRIMITIVE_MODE_LINE_LOOP => PrimitiveTopology::LineLoop,
        gltf::json::MESH_PRIMITIVE_MODE_LINE_STRIP => PrimitiveTopology::LineStrip,
        gltf::json::MESH_PRIMITIVE_MODE_TRIANGLES => PrimitiveTopology::Triangles,
        gltf::json::MESH_PRIMITIVE_MODE_TRIANGLE_STRIP => PrimitiveTopology::TriangleStrip,
        gltf::json::MESH_PRIMITIVE_MODE_TRIANGLE_FAN => PrimitiveTopology::TriangleFan,
        x => unreachable!("unhandled mesh primitive mode: {x:?}"),
    }
}

fn buffer_element_type_from_accessor(a: &gltf::json::Accessor) -> BufferElementType {
    match (a.r#type, a.component_type, a.normalized) {
        (gltf::json::AccessorType::Scalar, gltf::json::COMPONENT_TYPE_UNSIGNED_BYTE, false) => {
            BufferElementType::Byte
        }
        (gltf::json::AccessorType::Vec2, gltf::json::COMPONENT_TYPE_UNSIGNED_BYTE, false) => {
            BufferElementType::Byte2
        }
        (gltf::json::AccessorType::Vec3, gltf::json::COMPONENT_TYPE_UNSIGNED_BYTE, false) => {
            BufferElementType::Byte3
        }
        (gltf::json::AccessorType::Vec4, gltf::json::COMPONENT_TYPE_UNSIGNED_BYTE, false) => {
            BufferElementType::Byte4
        }
        (gltf::json::AccessorType::Scalar, gltf::json::COMPONENT_TYPE_UNSIGNED_BYTE, true) => {
            BufferElementType::ByteNormalized
        }
        (gltf::json::AccessorType::Vec2, gltf::json::COMPONENT_TYPE_UNSIGNED_BYTE, true) => {
            BufferElementType::Byte2Normalized
        }
        (gltf::json::AccessorType::Vec3, gltf::json::COMPONENT_TYPE_UNSIGNED_BYTE, true) => {
            BufferElementType::Byte3Normalized
        }
        (gltf::json::AccessorType::Vec4, gltf::json::COMPONENT_TYPE_UNSIGNED_BYTE, true) => {
            BufferElementType::Byte4Normalized
        }
        (gltf::json::AccessorType::Scalar, gltf::json::COMPONENT_TYPE_UNSIGNED_SHORT, false) => {
            BufferElementType::Ushort
        }
        (gltf::json::AccessorType::Scalar, gltf::json::COMPONENT_TYPE_UNSIGNED_SHORT, true) => {
            BufferElementType::UshortNormalized
        }
        (gltf::json::AccessorType::Vec2, gltf::json::COMPONENT_TYPE_UNSIGNED_SHORT, true) => {
            BufferElementType::Ushort2Normalized
        }
        (gltf::json::AccessorType::Vec3, gltf::json::COMPONENT_TYPE_UNSIGNED_SHORT, true) => {
            BufferElementType::Ushort3Normalized
        }
        (gltf::json::AccessorType::Vec4, gltf::json::COMPONENT_TYPE_UNSIGNED_SHORT, true) => {
            BufferElementType::Ushort4Normalized
        }
        (gltf::json::AccessorType::Vec2, gltf::json::COMPONENT_TYPE_FLOAT, false) => {
            BufferElementType::Float2
        }
        (gltf::json::AccessorType::Vec3, gltf::json::COMPONENT_TYPE_FLOAT, false) => {
            BufferElementType::Float3
        }
        (gltf::json::AccessorType::Vec4, gltf::json::COMPONENT_TYPE_FLOAT, false) => {
            BufferElementType::Float4
        }
        (t, c, n) => unreachable!("unhandled element type: {t:?} {c} normalized={n}"),
    }
}

#[derive(Debug)]
pub enum Buffer<'a> {
    Internal { byte_length: usize },
    External(&'a gltf::json::Buffer),
}
