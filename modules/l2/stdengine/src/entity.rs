use core::num::NonZeroUsize;
use std::collections::{BTreeMap, HashMap, HashSet};

use bedrock as br;
use bitflags::bitflags;
use peridot_material::MaterialPropertySlot;
use peridot_math::{
    Matrix4, Matrix4F32, One, ProjectionMethod, Quaternion, QuaternionF32, Vector2, Vector3,
    Vector3F32, Zero,
};
use peridot_runtime_asset_manager::{
    AssetResourceHandle, RuntimeAssetManager, RuntimeMaterial, RuntimeMesh, RuntimeSprite,
    TypedAssetResourceHandle,
};
use peridot_shader::engine_params::{CameraParameters, ObjectParameters};

use crate::{Engine, FinalRenderTarget, MaterialPropertyBlock};

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct EntityHandle(pub(crate) NonZeroUsize);
impl EntityHandle {
    #[inline(always)]
    pub const fn expose_scripting_bridge_value(&self) -> u64 {
        self.0.get() as u64
    }

    #[inline(always)]
    pub const fn from_exposed_scripting_bridge_value(v: u64) -> Self {
        Self(unsafe { NonZeroUsize::new_unchecked(v as _) })
    }

    #[inline(always)]
    pub fn get_transform<'a>(&self, e: &'a Engine) -> &'a TransformData {
        e.object_storage.get_transform(*self)
    }

    #[inline(always)]
    pub fn modify_transform<'a>(&self, e: &'a mut Engine) -> &'a mut TransformData {
        e.object_storage.modify_transform(*self)
    }

    #[inline(always)]
    pub fn set_parent(&self, parent: EntityHandle, e: &mut Engine) {
        e.object_storage.set_parent(*self, parent)
    }

    #[inline(always)]
    pub fn iter_child_entity_handles<'e>(
        &self,
        e: &'e mut Engine,
    ) -> impl Iterator<Item = EntityHandle> + 'e {
        e.object_storage.transforms[self.0.get() - 1]
            .children
            .iter()
            .map(|x| e.object_storage.transforms[x.0.get() - 1].bound_entity)
    }

    #[inline(always)]
    pub fn set_render_data(&self, data: EntityRenderData, e: &mut Engine) {
        *e.object_storage
            .modify_render_data(*self, &e.runtime_asset_manager) = Some(data);
    }

    #[inline(always)]
    pub fn modify_render_data<'a>(&self, e: &'a mut Engine) -> Option<ModifyEntityRenderData<'a>> {
        let Some(d) = e
            .object_storage
            .modify_render_data(*self, &e.runtime_asset_manager)
        else {
            // no render data bound
            return None;
        };

        Some(ModifyEntityRenderData {
            data: d,
            gfx: &mut e.gfx,
            runtime_asset_manager: &e.runtime_asset_manager,
        })
    }

    #[inline(always)]
    pub fn set_camera(&self, data: CameraData, e: &mut Engine) {
        e.object_storage.set_camera(*self, data)
    }
}

pub struct ModifyEntityRenderData<'a> {
    data: &'a mut EntityRenderData,
    gfx: &'a mut crate::gfx::vk::GfxDevice,
    runtime_asset_manager: &'a RuntimeAssetManager,
}
impl ModifyEntityRenderData<'_> {
    #[inline(always)]
    pub fn replace_material(
        &mut self,
        mat: TypedAssetResourceHandle<RuntimeMaterial>,
        initial_property_overrides: HashMap<String, MaterialPropertySlot<AssetResourceHandle>>,
    ) {
        self.data.material = mat;
        self.data.material_property_block = MaterialPropertyBlock::new_internal(
            mat,
            initial_property_overrides,
            self.runtime_asset_manager,
            self.gfx,
        )
    }

    #[inline(always)]
    pub fn material_set_sprite2d(
        &mut self,
        name: String,
        r: TypedAssetResourceHandle<RuntimeSprite>,
    ) {
        self.data.material_property_block.set_sprite2d_internal(
            name,
            r,
            self.gfx,
            self.runtime_asset_manager,
        );
    }

    #[inline(always)]
    pub fn material_set_float(&mut self, name: String, value: f32) {
        self.data.material_property_block.set_float_internal(
            name,
            value,
            self.gfx,
            self.runtime_asset_manager,
        );
    }

    #[inline(always)]
    pub fn material_set_float2(&mut self, name: String, value: Vector2<f32>) {
        self.data.material_property_block.set_float2_internal(
            name,
            value,
            self.gfx,
            self.runtime_asset_manager,
        );
    }
}

pub struct EntityData {
    pub graphic_device_uniform_offset: Option<usize>,
    pub transform: TransformHandle,
    pub render_data: Option<EntityRenderData>,
    pub camera: Option<CameraHandle>,
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct TransformHandle(NonZeroUsize);

pub struct TransformData {
    bound_entity: EntityHandle,
    parent: Option<TransformHandle>,
    children: HashSet<TransformHandle>,
    pub position: Vector3F32,
    pub rotation: QuaternionF32,
    pub scale: Vector3F32,
}
impl TransformData {
    pub fn build_matrix(&self) -> Matrix4F32 {
        Matrix4::trs(self.position, self.rotation, self.scale)
    }
}

struct TransformInternalData {
    cached_matrix: Option<Matrix4F32>,
}

pub struct EntityRenderData {
    pub mesh: TypedAssetResourceHandle<RuntimeMesh>,
    pub material: TypedAssetResourceHandle<RuntimeMaterial>,
    pub material_property_block: MaterialPropertyBlock,
    pub order_override: Option<i32>,
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct CameraHandle(pub(crate) NonZeroUsize);

pub struct CameraData {
    pub projection_method: ProjectionMethod,
    pub depth_range: core::range::Range<f32>,
    pub output_size: CameraOutputSize,
    pub depth_stencil: CameraDepthStencilBufferRequirement,
    pub order: i32,
}

pub enum CameraOutputSize {
    FinalRenderTarget,
    Custom(Vector2<u32>),
}

pub(crate) struct CameraActiveDepthBufferData {
    pub gfx_resource: br::ImageViewObject<peridot_memory_manager::Image>,
    pub size: Vector2<u32>,
    pub format: br::Format,
}

pub(crate) struct CameraInternalData {
    pub bound_entity: EntityHandle,
    pub graphic_device_data_slot_index: Option<usize>,
    pub depth_buffer: Option<CameraActiveDepthBufferData>,
}

bitflags! {
    /// Depth/Stencilバッファの要求フラグ emptyの場合(DEPTHもSTENCILも指定しない場合)は要求なし
    #[derive(Debug, Clone, Copy)]
    pub struct CameraDepthStencilBufferRequirement : u8 {
        /// Depthが必要
        const DEPTH = 0x01;
        /// Stencilが必要
        const STENCIL = 0x02;
        /// より精度（ビット幅）の高いDepth形式を優先する
        /// 指定しない場合は低いものが優先される（メモリ使用量が少ないものを選ぶ）
        const PRECISE_DEPTH = 0x04;
    }
}

pub struct ObjectDataStorage {
    pub(crate) entities: Vec<EntityData>,
    transforms: Vec<TransformData>,
    transform_internals: Vec<TransformInternalData>,
    dirty_transform_handles: HashSet<TransformHandle>,
    cameras: Vec<CameraData>,
    pub(crate) camera_internals: Vec<CameraInternalData>,
    dirty_camera_handles: HashMap<CameraHandle, Option<i32>>,
    dirty_render_data: HashMap<EntityHandle, Option<i32>>,
    pub ordered_cameras: BTreeMap<i32, HashSet<CameraHandle>>,
    dirty_ordered_camera: bool,
    pub ordered_render_entities: BTreeMap<i32, HashSet<EntityHandle>>,
    dirty_ordered_render_entities: bool,
}
impl ObjectDataStorage {
    pub fn new() -> Self {
        Self {
            entities: Vec::with_capacity(1024),
            transforms: Vec::with_capacity(1024),
            transform_internals: Vec::with_capacity(1024),
            dirty_transform_handles: HashSet::new(),
            cameras: Vec::with_capacity(8),
            camera_internals: Vec::with_capacity(8),
            dirty_camera_handles: HashMap::new(),
            dirty_render_data: HashMap::new(),
            ordered_cameras: BTreeMap::new(),
            dirty_ordered_camera: true,
            ordered_render_entities: BTreeMap::new(),
            dirty_ordered_render_entities: true,
        }
    }

    pub fn create_entity(&mut self) -> EntityHandle {
        let entity_handle =
            EntityHandle(unsafe { NonZeroUsize::new_unchecked(self.entities.len() + 1) });
        let transform_handle =
            TransformHandle(unsafe { NonZeroUsize::new_unchecked(self.transforms.len() + 1) });
        self.transforms.push(TransformData {
            bound_entity: entity_handle,
            parent: None,
            children: HashSet::new(),
            position: Vector3::ZERO,
            rotation: Quaternion::ONE,
            scale: Vector3::ONE,
        });
        self.transform_internals.push(TransformInternalData {
            cached_matrix: None,
        });
        self.entities.push(EntityData {
            graphic_device_uniform_offset: None,
            transform: transform_handle,
            render_data: None,
            camera: None,
        });

        // should update for newly-created objects
        self.dirty_transform_handles.insert(transform_handle);

        entity_handle
    }

    pub fn get_transform(&self, entity: EntityHandle) -> &TransformData {
        &self.transforms[self.entities[entity.0.get() - 1].transform.0.get() - 1]
    }

    pub fn modify_transform(&mut self, entity: EntityHandle) -> &mut TransformData {
        let t = self.entities[entity.0.get() - 1].transform;

        self.dirtify_transform_recursive(t);
        self.transform_internals[t.0.get() - 1].cached_matrix = None;
        &mut self.transforms[t.0.get() - 1]
    }

    pub fn set_parent(&mut self, child: EntityHandle, parent: EntityHandle) {
        let parent_transform = self.entities[parent.0.get() - 1].transform;
        let child_transform = self.entities[child.0.get() - 1].transform;

        let old_parent_transform = self.transforms[child_transform.0.get() - 1]
            .parent
            .replace(parent_transform);
        if let Some(t) = old_parent_transform {
            self.transforms[t.0.get() - 1]
                .children
                .remove(&child_transform);
        }
        self.transforms[parent_transform.0.get() - 1]
            .children
            .insert(child_transform);

        self.dirtify_transform_recursive(child_transform);
    }

    fn dirtify_transform_recursive(&mut self, target: TransformHandle) {
        let mut next_work = vec![target];
        let mut backbuffer = Vec::new();
        while !next_work.is_empty() {
            for n in next_work.drain(..) {
                if !self.dirty_transform_handles.insert(n) {
                    // already dirty
                    continue;
                }

                self.transform_internals[n.0.get() - 1].cached_matrix = None;
                backbuffer.extend(self.transforms[n.0.get() - 1].children.iter().copied());
            }

            core::mem::swap(&mut next_work, &mut backbuffer);
        }
    }

    pub fn get_render_data(&self, entity: EntityHandle) -> &Option<EntityRenderData> {
        &self.entities[entity.0.get() - 1].render_data
    }

    pub fn get_render_data_mut(&mut self, entity: EntityHandle) -> &mut Option<EntityRenderData> {
        &mut self.entities[entity.0.get() - 1].render_data
    }

    pub fn modify_render_data(
        &mut self,
        entity: EntityHandle,
        asset_mgr: &RuntimeAssetManager,
    ) -> &mut Option<EntityRenderData> {
        self.dirty_render_data.entry(entity).or_insert_with(|| {
            self.entities[entity.0.get() - 1]
                .render_data
                .as_ref()
                .map(|rd| {
                    rd.order_override.unwrap_or_else(|| {
                        asset_mgr
                            .get_typed(
                                &asset_mgr
                                    .get_typed(&rd.material)
                                    .expect("invalid material ref")
                                    .shader,
                            )
                            .expect("invalid shader ref")
                            .asset
                            .render_order
                    })
                })
        });

        &mut self.entities[entity.0.get() - 1].render_data
    }

    pub fn set_camera(&mut self, entity: EntityHandle, data: CameraData) {
        match self.entities[entity.0.get() - 1].camera {
            Some(c) => {
                debug_assert_eq!(
                    entity,
                    self.camera_internals[c.0.get() - 1].bound_entity,
                    "internal state drifting"
                );

                let before_order = self.cameras[c.0.get() - 1].order;
                self.cameras[c.0.get() - 1] = data;
                self.dirty_camera_handles
                    .entry(c)
                    .or_insert(Some(before_order));
            }
            None => {
                // new camera
                self.cameras.push(data);
                self.camera_internals.push(CameraInternalData {
                    bound_entity: entity,
                    graphic_device_data_slot_index: None,
                    depth_buffer: None,
                });
                let camera_handle =
                    CameraHandle(unsafe { NonZeroUsize::new_unchecked(self.cameras.len()) });
                self.entities[entity.0.get() - 1].camera = Some(camera_handle);
                self.dirty_camera_handles
                    .entry(camera_handle)
                    .or_insert(None);
            }
        }
    }

    pub fn get_camera(&self, entity: EntityHandle) -> Option<&CameraData> {
        self.entities[entity.0.get() - 1]
            .camera
            .map(|x| &self.cameras[x.0.get() - 1])
    }

    pub fn get_camera_direct(&self, handle: CameraHandle) -> &CameraData {
        &self.cameras[handle.0.get() - 1]
    }

    pub fn sync_graphic_device_data(
        &mut self,
        gfx: &mut crate::gfx::vk::GfxDevice,
        asset_mgr: &RuntimeAssetManager,
        final_rt: &FinalRenderTarget,
        final_rt_size_changed: bool,
    ) -> SyncGraphicDeviceData {
        let mut extreq = SyncGraphicDeviceData {
            object_uniform_copies: Vec::new(),
            camera_uniform_copies: Vec::new(),
            entity_render_data_uniform_copies: Vec::new(),
            descriptor_update_required_entities: Vec::new(),
            invalidate_render_commands: false,
        };

        // update transform
        let mut process_stack = Vec::new();
        while let Some(&target) = self.dirty_transform_handles.iter().next() {
            let mut lookup_current = target;
            let computed_base_transform;
            loop {
                match self.transform_internals[lookup_current.0.get() - 1].cached_matrix {
                    Some(_) => {
                        // computed
                        computed_base_transform = Some(lookup_current);
                        break;
                    }
                    None => {
                        process_stack.push(lookup_current);
                        match self.transforms[lookup_current.0.get() - 1].parent {
                            None => {
                                // recompute from root
                                computed_base_transform = None;
                                break;
                            }
                            Some(p) => {
                                lookup_current = p;
                            }
                        }
                    }
                }
            }

            let mut parent_matrix = match computed_base_transform {
                None => Matrix4::ONE,
                Some(t) => self.transform_internals[t.0.get() - 1]
                    .cached_matrix
                    .as_ref()
                    .expect("unreachable")
                    .clone(),
            };
            while let Some(t) = process_stack.pop() {
                parent_matrix = parent_matrix * self.transforms[t.0.get() - 1].build_matrix();
                self.transform_internals[t.0.get() - 1].cached_matrix = Some(parent_matrix.clone());
                let transform = &self.transforms[t.0.get() - 1];

                if let Some(h) = self.entities[transform.bound_entity.0.get() - 1].camera {
                    // update camera data(transform changed)
                    self.dirty_camera_handles
                        .entry(h)
                        .or_insert(Some(self.cameras[h.0.get() - 1].order));
                }

                if let Some(_) = self.entities[transform.bound_entity.0.get() - 1].render_data {
                    let uniform_offset = *self.entities[transform.bound_entity.0.get() - 1]
                        .graphic_device_uniform_offset
                        .get_or_insert_with(|| gfx.object_uniform_buffer.allocate());
                    let staging_offset = gfx.staging_scratch_buffer.push_data(ObjectParameters {
                        transform_matrix: parent_matrix.clone(),
                    });
                    extreq.object_uniform_copies.push((
                        uniform_offset,
                        staging_offset,
                        size_of::<ObjectParameters>(),
                    ));
                }

                self.dirty_transform_handles.remove(&t);
            }
        }

        if final_rt_size_changed {
            // all FinalRenderTarget output cameras are dirty
            for (n, c) in self.cameras.iter().enumerate() {
                if matches!(c.output_size, CameraOutputSize::FinalRenderTarget) {
                    // 既に登録されてるものはそのままにする
                    self.dirty_camera_handles
                        .entry(CameraHandle(unsafe { NonZeroUsize::new_unchecked(n + 1) }))
                        .or_insert_with(|| Some(c.order));
                }
            }
        }

        for (c, before_order) in self.dirty_camera_handles.drain() {
            let camera = &mut self.cameras[c.0.get() - 1];
            let camera_internal = &mut self.camera_internals[c.0.get() - 1];
            let transform = &self.transforms[self.entities
                [camera_internal.bound_entity.0.get() - 1]
                .transform
                .0
                .get()
                - 1];

            let actual_output_size = match camera.output_size {
                CameraOutputSize::FinalRenderTarget => final_rt.size(),
                CameraOutputSize::Custom(x) => x,
            };

            let uniform_offset = *camera_internal
                .graphic_device_data_slot_index
                .get_or_insert_with(|| gfx.camera_param_buffer.alloc());
            let staging_offset = gfx.staging_scratch_buffer.push_data(CameraParameters {
                view_projection_matrix: peridot_math::Camera {
                    projection: Some(camera.projection_method.clone()),
                    depth_range: camera.depth_range.into(),
                    position: transform.position,
                    rotation: transform.rotation,
                }
                .view_projection_matrix(actual_output_size.0 as f32 / actual_output_size.1 as f32),
            });
            extreq
                .camera_uniform_copies
                .push((uniform_offset, staging_offset));

            let depth_stencil_format = if !camera.depth_stencil.intersects(
                CameraDepthStencilBufferRequirement::DEPTH
                    | CameraDepthStencilBufferRequirement::STENCIL,
            ) {
                // neither DEPTH nor STENCIL selected
                None
            } else {
                let mut candidates = gfx
                    .base
                    .core()
                    .supported_depth_stencil_attachment_formats
                    .iter()
                    .filter(|(_, c)| {
                        let cond1 = if camera
                            .depth_stencil
                            .contains(CameraDepthStencilBufferRequirement::DEPTH)
                        {
                            c.depth.is_some()
                        } else {
                            // not specified: dont care
                            true
                        };
                        let cond2 = if camera
                            .depth_stencil
                            .contains(CameraDepthStencilBufferRequirement::STENCIL)
                        {
                            c.stencil.is_some()
                        } else {
                            // not specified: dont care
                            true
                        };

                        cond1 && cond2
                    })
                    .collect::<Vec<_>>();

                let prefer_precise_depth = camera
                    .depth_stencil
                    .contains(CameraDepthStencilBufferRequirement::PRECISE_DEPTH);

                if prefer_precise_depth {
                    // prefer precise(more-bits) depth
                    candidates.sort_by(|(_, a), (_, b)| b.depth.cmp(&a.depth));
                } else {
                    // prefer coarse(less-memory) depth
                    candidates.sort_by(|(_, a), (_, b)| a.depth.cmp(&b.depth));
                }

                Some(
                    candidates
                        .first()
                        .expect("no required depth-stencil format is available")
                        .0,
                )
            };

            match camera_internal.depth_buffer {
                None => {
                    if let Some(df) = depth_stencil_format {
                        // activate depth buffer
                        let b = gfx
                            .device_memory_manager
                            .allocate_device_local_image(
                                &gfx.base,
                                br::ImageCreateInfo::new(
                                    br::Extent2D::from(actual_output_size),
                                    df,
                                )
                                .set_usage(br::ImageUsageFlags::DEPTH_STENCIL_ATTACHMENT),
                            )
                            .expect("camera.depth_buffer.create");

                        camera_internal.depth_buffer = Some(CameraActiveDepthBufferData {
                            gfx_resource: br::ImageViewBuilder::new(
                                b,
                                br::ImageSubresourceRange::new(br::AspectMask::DEPTH, 0..1, 0..1),
                            )
                            .create()
                            .expect("camera.depth_buffer.view.create"),
                            size: actual_output_size,
                            format: df,
                        });
                    }
                }
                Some(ref x) => match depth_stencil_format {
                    None => {
                        // release buffer
                        camera_internal.depth_buffer = None;
                    }
                    Some(df2) => {
                        if df2 != x.format || actual_output_size != x.size {
                            // recreate
                            let b = gfx
                                .device_memory_manager
                                .allocate_device_local_image(
                                    &gfx.base,
                                    br::ImageCreateInfo::new(
                                        br::Extent2D::from(actual_output_size),
                                        df2,
                                    )
                                    .set_usage(br::ImageUsageFlags::DEPTH_STENCIL_ATTACHMENT),
                                )
                                .expect("camera.depth_buffer.create");

                            camera_internal.depth_buffer = Some(CameraActiveDepthBufferData {
                                gfx_resource: br::ImageViewBuilder::new(
                                    b,
                                    br::ImageSubresourceRange::new(
                                        br::AspectMask::DEPTH,
                                        0..1,
                                        0..1,
                                    ),
                                )
                                .create()
                                .expect("camera.depth_buffer.view.create"),
                                size: actual_output_size,
                                format: df2,
                            });
                        }
                    }
                },
            }

            match (before_order, camera.order) {
                (Some(b), a) if b == a => { /* nop(no changes) */ }
                (Some(b), a) => {
                    // reorder
                    let should_remove = if let Some(d) = self.ordered_cameras.get_mut(&b) {
                        d.remove(&c);
                        d.is_empty()
                    } else {
                        false
                    };
                    if should_remove {
                        self.ordered_cameras.remove(&b);
                    }

                    self.ordered_cameras
                        .entry(a)
                        .or_insert_with(HashSet::new)
                        .insert(c);
                    self.dirty_ordered_camera = true;
                }
                (None, a) => {
                    // added
                    self.ordered_cameras
                        .entry(a)
                        .or_insert_with(HashSet::new)
                        .insert(c);
                    self.dirty_ordered_camera = true;
                }
            }
        }

        for (e, org_order) in self.dirty_render_data.drain() {
            match (org_order, &self.entities[e.0.get() - 1].render_data) {
                (None, None) => { /* nop(no changes?) */ }
                (Some(ord), None) => {
                    // removed
                    let should_remove = if let Some(d) = self.ordered_render_entities.get_mut(&ord)
                    {
                        d.remove(&e);
                        d.is_empty()
                    } else {
                        false
                    };
                    if should_remove {
                        self.ordered_render_entities.remove(&ord);
                    }
                    self.dirty_ordered_render_entities = true;
                }
                (None, Some(rd)) => {
                    // added
                    self.ordered_render_entities
                        .entry(rd.order_override.unwrap_or_else(|| {
                            asset_mgr
                                .get_typed(
                                    &asset_mgr
                                        .get_typed(&rd.material)
                                        .expect("invalid material ref")
                                        .shader,
                                )
                                .expect("invalid shader ref")
                                .asset
                                .render_order
                        }))
                        .or_insert_with(HashSet::new)
                        .insert(e);
                    self.dirty_ordered_render_entities = true;
                }
                (Some(ord), Some(rd)) => {
                    // maybe reorder
                    let new_ord = rd.order_override.unwrap_or_else(|| {
                        asset_mgr
                            .get_typed(
                                &asset_mgr
                                    .get_typed(&rd.material)
                                    .expect("invalid material ref")
                                    .shader,
                            )
                            .expect("invalid shader ref")
                            .asset
                            .render_order
                    });
                    if ord != new_ord {
                        // reorder
                        let should_remove =
                            if let Some(d) = self.ordered_render_entities.get_mut(&ord) {
                                d.remove(&e);
                                d.is_empty()
                            } else {
                                false
                            };
                        if should_remove {
                            self.ordered_render_entities.remove(&ord);
                        }
                        self.ordered_render_entities
                            .entry(new_ord)
                            .or_insert_with(HashSet::new)
                            .insert(e);

                        self.dirty_ordered_render_entities = true;
                    }
                }
            }

            let render_data_uniform_copies = self.entities[e.0.get() - 1]
                .render_data
                .iter_mut()
                .flat_map(|rd| {
                    rd.material_property_block
                        .dirty_uniform_property_staging_offset
                        .drain()
                        .map(|(_, (so, r#do, size))| (so, r#do, size))
                })
                .collect::<Vec<_>>();
            if !render_data_uniform_copies.is_empty() {
                extreq
                    .entity_render_data_uniform_copies
                    .push((e, render_data_uniform_copies));
            }

            if self.entities[e.0.get() - 1]
                .render_data
                .as_ref()
                .is_some_and(|x| {
                    !x.material_property_block
                        .dirty_tex2d_property_write_batch_offset
                        .is_empty()
                })
            {
                extreq.descriptor_update_required_entities.push(e);
            }
        }

        let dirty_ordered_render_entities =
            core::mem::replace(&mut self.dirty_ordered_render_entities, false);
        let dirty_ordered_camera = core::mem::replace(&mut self.dirty_ordered_camera, false);
        if dirty_ordered_render_entities || dirty_ordered_camera {
            extreq.invalidate_render_commands = true;
        }

        extreq
    }
}

pub struct SyncGraphicDeviceData {
    pub object_uniform_copies: Vec<(usize, usize, usize)>,
    pub camera_uniform_copies: Vec<(usize, usize)>,
    pub entity_render_data_uniform_copies: Vec<(EntityHandle, Vec<(usize, br::DeviceSize, usize)>)>,
    pub descriptor_update_required_entities: Vec<EntityHandle>,
    pub invalidate_render_commands: bool,
}
