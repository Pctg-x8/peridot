use parking_lot::RwLock;
use peridot::audio::PreloadedPlayableWav;
use peridot::math::{ProjectionMethod, Quaternion, Vector3};
use peridot_math::{PhysicalScreenFitting, Vector2};
use peridot_runtime_asset_manager::{
    AssetResourceHandle, RuntimeMaterial, RuntimeMesh, RuntimeMeshConstruct,
    RuntimeMeshConstructIndexStream, RuntimeMeshConstructPrimitiveTopology,
    RuntimeMeshConstructVertexAttribute, RuntimeMeshConstructVertexFormat,
    RuntimeMeshConstructVertexSemantic, RuntimeMeshConstructVertexStream,
};
use peridot_stdengine::{
    CameraData, CameraDepthStencilBufferRequirement, CameraOutputSize, Engine as StdEngine,
    EntityHandle, EntityRenderData, MaterialPropertyBlock,
};
use std::sync::Arc;

struct ScriptingState {
    wasi_ctx: wasmtime_wasi::WasiCtx,
    res_table: wasmtime::component::ResourceTable,
    base_engine_ptr: std::sync::atomic::AtomicPtr<()>,
    std_engine_ptr: std::sync::atomic::AtomicPtr<StdEngine>,
    active_frame_delta_time: f32,
}
impl wasmtime_wasi::WasiView for ScriptingState {
    #[inline(always)]
    fn ctx(&mut self) -> wasmtime_wasi::WasiCtxView<'_> {
        wasmtime_wasi::WasiCtxView {
            ctx: &mut self.wasi_ctx,
            table: &mut self.res_table,
        }
    }
}

mod wit_bindings {
    wasmtime::component::bindgen!({ path: "./wit", inline: "package peridot:combined; world exposed { include peridot:peridot/core; import peridot:peridot/stdengine; }" });

    pub const PREDEFINED_ASSET_TYPE_SHADER: u64 = 0;
    pub const PREDEFINED_ASSET_TYPE_MATERIAL: u64 = 1;
    pub const PREDEFINED_ASSET_TYPE_MESH: u64 = 2;
    pub const PREDEFINED_ASSET_TYPE_PREFAB: u64 = 3;
}

pub async fn game_main<'q, NL: peridot::NativeLinker>(e: &mut peridot::Engine<'q, NL>) {
    let mut std_engine = StdEngine::new(e);

    let script_engine =
        wasmtime::Engine::new(&wasmtime::Config::default()).expect("script_engine.init");
    let mut global_store = wasmtime::Store::new(
        &script_engine,
        ScriptingState {
            wasi_ctx: wasmtime_wasi::WasiCtx::builder().build(),
            res_table: wasmtime::component::ResourceTable::new(),
            base_engine_ptr: std::sync::atomic::AtomicPtr::new(core::ptr::from_mut(e).cast::<()>()),
            std_engine_ptr: std::sync::atomic::AtomicPtr::new(&mut std_engine),
            active_frame_delta_time: 0.0,
        },
    );
    let mut linker = wasmtime::component::Linker::<ScriptingState>::new(&script_engine);
    wasmtime_wasi::p2::add_to_linker_sync(&mut linker).expect("wasi.init");
    linker
        .instance("peridot:peridot/debug")
        .expect("peridot.peridot.debug.init")
        .func_wrap("log", |_store, params: (String,)| {
            println!("[script debug log] {}", params.0);

            Ok(())
        })
        .expect("peridot.peridot.debug.log.init");
    linker
        .instance("peridot:peridot/time")
        .expect("peridot.peridot.time.init")
        .func_wrap("delta-time", |store, _params: ()| {
            Ok((store.data().active_frame_delta_time,))
        })
        .expect("peridot.peridot.time.delta-time.init");
    let mut stdengine_if = linker
        .instance("peridot:peridot/stdengine")
        .expect("peridot.stdengine.init");
    stdengine_if
        .func_wrap("load-asset", |mut store, params: (String, u64)| {
            let std_engine = unsafe { &mut **store.data_mut().std_engine_ptr.get_mut() };
            let base_engine = unsafe {
                &mut *(*store.data_mut().base_engine_ptr.get_mut())
                    .cast::<peridot::Engine<'q, NL>>()
            };

            match params.1 {
                wit_bindings::PREDEFINED_ASSET_TYPE_SHADER => {
                    match std_engine
                        .load_asset::<peridot_stdengine::ShaderAsset>(&params.0, base_engine)
                    {
                        Ok(None) => Ok((Ok(None),)),
                        Ok(Some(a)) => Ok((Ok(Some(a.into_untyped().expose_scripting_value())),)),
                        Err(e) => {
                            tracing::error!(reason = %e, "load-asset failed");
                            Ok((Err(()),))
                        }
                    }
                }
                wit_bindings::PREDEFINED_ASSET_TYPE_MATERIAL => {
                    match std_engine
                        .load_asset::<peridot_stdengine::MaterialAsset>(&params.0, base_engine)
                    {
                        Ok(None) => Ok((Ok(None),)),
                        Ok(Some(a)) => Ok((Ok(Some(a.into_untyped().expose_scripting_value())),)),
                        Err(e) => {
                            tracing::error!(reason = %e, "load-asset failed");
                            Ok((Err(()),))
                        }
                    }
                }
                wit_bindings::PREDEFINED_ASSET_TYPE_MESH => {
                    match std_engine
                        .load_asset::<peridot_stdengine::MeshAsset>(&params.0, base_engine)
                    {
                        Ok(None) => Ok((Ok(None),)),
                        Ok(Some(a)) => Ok((Ok(Some(a.into_untyped().expose_scripting_value())),)),
                        Err(e) => {
                            tracing::error!(reason = %e, "load-asset failed");
                            Ok((Err(()),))
                        }
                    }
                }
                wit_bindings::PREDEFINED_ASSET_TYPE_PREFAB => {
                    match std_engine
                        .load_asset::<peridot_stdengine::PrefabAsset>(&params.0, base_engine)
                    {
                        Ok(None) => Ok((Ok(None),)),
                        Ok(Some(a)) => Ok((Ok(Some(a.into_untyped().expose_scripting_value())),)),
                        Err(e) => {
                            tracing::error!(reason = %e, "load-asset failed");
                            Ok((Err(()),))
                        }
                    }
                }
                _ => {
                    tracing::error!("unknown asset type");
                    Ok((Err(()),))
                }
            }
        })
        .expect("peridot.stdengine.load-asset.init");
    stdengine_if
        .func_wrap(
            "create-runtime-asset-mesh",
            |mut store, params: (wit_bindings::peridot::peridot::stdengine::Mesh,)| {
                let std_engine = unsafe { &mut **store.data_mut().std_engine_ptr.get_mut() };
                let base_engine = unsafe {
                    &mut *(*store.data_mut().base_engine_ptr.get_mut())
                        .cast::<peridot::Engine<'q, NL>>()
                };

                Ok((std_engine
                    .create_runtime_asset(RuntimeMeshConstruct {
                        index: params.0.index.map(|x| match x {
                            wit_bindings::peridot::peridot::stdengine::MeshIndex::U16(xs) => RuntimeMeshConstructIndexStream::U16(xs),
                            wit_bindings::peridot::peridot::stdengine::MeshIndex::U32(xs) => RuntimeMeshConstructIndexStream::U32(xs),
                        }),
                        vertex_streams: params.0.vertex_streams.into_iter().map(|vs| RuntimeMeshConstructVertexStream {
                            attributes: vs.attributes.into_iter().map(|a| RuntimeMeshConstructVertexAttribute {
                                semantic: match a.semantic {
                                    wit_bindings::peridot::peridot::stdengine::MeshVertexSemantic::Position(n) => RuntimeMeshConstructVertexSemantic::Position(n),
                                    wit_bindings::peridot::peridot::stdengine::MeshVertexSemantic::Texcoord(n) => RuntimeMeshConstructVertexSemantic::Texcoord(n),
                                },
                                format: match a.format {
                                    wit_bindings::peridot::peridot::stdengine::MeshVertexFormat::Float2 => RuntimeMeshConstructVertexFormat::Float2,
                                    wit_bindings::peridot::peridot::stdengine::MeshVertexFormat::Float3 => RuntimeMeshConstructVertexFormat::Float3,
                                },
                                offset: a.offset,
                            }).collect(),
                            stride: vs.stride,
                            data: vs.data,
                        }).collect(),
                        primitive_topology: match params.0.primitive_topology {
                            wit_bindings::peridot::peridot::stdengine::MeshPrimitiveTopology::TriangleList => RuntimeMeshConstructPrimitiveTopology::TriangleList,
                        }
                    }, base_engine)
                    .into_untyped()
                    .expose_scripting_value(),))
            },
        )
        .expect("peridot.stdengine.create-runtime-asset-mesh.init");
    stdengine_if
        .func_wrap("create-entity", |mut store, _params: ()| {
            Ok((unsafe { &mut **store.data_mut().std_engine_ptr.get_mut() }
                .create_entity()
                .expose_scripting_bridge_value(),))
        })
        .expect("peridot.stdengine.create-entity.init");
    stdengine_if
        .func_wrap(
            "entity-set-camera",
            |mut store,
             params: (
                u64,
                wit_bindings::peridot::peridot::stdengine::EntityCameraData,
            )| {
                EntityHandle::from_exposed_scripting_bridge_value(params.0)
                    .set_camera(CameraData {
                        projection_method: match params.1.projection_method {
                            wit_bindings::peridot::peridot::stdengine::EntityCameraProjectionMethod::Perspective(x) => ProjectionMethod::Perspective {
                                fov: x.fov
                            },
                            wit_bindings::peridot::peridot::stdengine::EntityCameraProjectionMethod::Orthographic(x) => ProjectionMethod::Orthographic {
                                size: x.size
                            },
                            wit_bindings::peridot::peridot::stdengine::EntityCameraProjectionMethod::Physical(x) => ProjectionMethod::Physical {
                                focal_length: x.focal_length,
                                sensor_size: Vector2(x.sensor_size.0, x.sensor_size.1),
                                screen_fitting: match x.screen_fitting {
                                    wit_bindings::peridot::peridot::stdengine::EntityCameraScreenFitting::Vertical => PhysicalScreenFitting::Vertical,
                                    wit_bindings::peridot::peridot::stdengine::EntityCameraScreenFitting::Horizontal => PhysicalScreenFitting::Horizontal,
                                    wit_bindings::peridot::peridot::stdengine::EntityCameraScreenFitting::Shrink => PhysicalScreenFitting::Shrink,
                                    wit_bindings::peridot::peridot::stdengine::EntityCameraScreenFitting::Enlarge => PhysicalScreenFitting::Enlarge,
                                },
                                lens_shift: Vector2(x.lens_shift.0, x.lens_shift.1)
                            },
                            wit_bindings::peridot::peridot::stdengine::EntityCameraProjectionMethod::Ui(x) => ProjectionMethod::UI {
                                design_width: x.design_width,
                                design_height: x.design_height,
                            }
                        },
                        depth_range: (params.1.min_depth..params.1.max_depth).into(),
                        output_size: match params.1.output_size {
                            wit_bindings::peridot::peridot::stdengine::EntityCameraOutputSize::FinalRenderTarget => CameraOutputSize::FinalRenderTarget,
                            wit_bindings::peridot::peridot::stdengine::EntityCameraOutputSize::Custom(x) => CameraOutputSize::Custom(Vector2(x.0, x.1))
                        },
                        depth_stencil: CameraDepthStencilBufferRequirement::from_bits_truncate(params.1.depth_stencil.as_array()[0] as _),
                        order: params.1.order
                    }, unsafe {
                        &mut **store.data_mut().std_engine_ptr.get_mut()
                    });

                Ok(())
            },
        )
        .expect("peridot.stdengine.entity-set-camera.init");
    stdengine_if
        .func_wrap("entity-transform-get-position", |store, params: (u64,)| {
            let v = EntityHandle::from_exposed_scripting_bridge_value(params.0)
                .get_transform(unsafe { &**store.data().std_engine_ptr.as_ptr() })
                .position;

            Ok(((v.0, v.1, v.2),))
        })
        .expect("peridot.stdengine.entity-transform-get-position.init");
    stdengine_if
        .func_wrap(
            "entity-transform-set-position",
            |mut store, params: (u64, f32, f32, f32)| {
                EntityHandle::from_exposed_scripting_bridge_value(params.0)
                    .modify_transform(unsafe { &mut **store.data_mut().std_engine_ptr.get_mut() })
                    .position = Vector3(params.1, params.2, params.3);

                Ok(())
            },
        )
        .expect("peridot.stdengine.entity-transform-set-position.init");
    stdengine_if
        .func_wrap("entity-transform-get-rotation", |store, params: (u64,)| {
            let v = EntityHandle::from_exposed_scripting_bridge_value(params.0)
                .get_transform(unsafe { &**store.data().std_engine_ptr.as_ptr() })
                .rotation;

            Ok(((v.0, v.1, v.2, v.3),))
        })
        .expect("peridot.stdengine.entity-transform-get-rotation.init");
    stdengine_if
        .func_wrap(
            "entity-transform-set-rotation",
            |mut store, params: (u64, f32, f32, f32, f32)| {
                EntityHandle::from_exposed_scripting_bridge_value(params.0)
                    .modify_transform(unsafe { &mut **store.data_mut().std_engine_ptr.get_mut() })
                    .rotation = Quaternion(params.1, params.2, params.3, params.4);

                Ok(())
            },
        )
        .expect("peridot.stdengine.entity-transform-set-rotation.init");
    stdengine_if
        .func_wrap("entity-transform-get-scale", |store, params: (u64,)| {
            let v = EntityHandle::from_exposed_scripting_bridge_value(params.0)
                .get_transform(unsafe { &**store.data().std_engine_ptr.as_ptr() })
                .scale;

            Ok(((v.0, v.1, v.2),))
        })
        .expect("peridot.stdengine.entity-transform-get-scale.init");
    stdengine_if
        .func_wrap(
            "entity-transform-set-scale",
            |mut store, params: (u64, f32, f32, f32)| {
                EntityHandle::from_exposed_scripting_bridge_value(params.0)
                    .modify_transform(unsafe { &mut **store.data_mut().std_engine_ptr.get_mut() })
                    .scale = Vector3(params.1, params.2, params.3);

                Ok(())
            },
        )
        .expect("peridot.stdengine.entity-transform-set-scale.init");
    stdengine_if
        .func_wrap(
            "entity-set-render-data",
            |mut store, params: (u64, u64, u64)| {
                let std_engine = unsafe { &mut **store.data_mut().std_engine_ptr.get_mut() };
                let mesh = unsafe {
                    AssetResourceHandle::from_exposed_scripting_value(params.1)
                        .into_typed_unchecked::<RuntimeMesh>()
                };
                let material = unsafe {
                    AssetResourceHandle::from_exposed_scripting_value(params.2)
                        .into_typed_unchecked::<RuntimeMaterial>()
                };

                EntityHandle::from_exposed_scripting_bridge_value(params.0).set_render_data(
                    EntityRenderData {
                        mesh,
                        material,
                        material_property_block: MaterialPropertyBlock::new(
                            std_engine,
                            material,
                            Default::default(),
                        ),
                        order_override: None,
                    },
                    std_engine,
                );

                Ok(())
            },
        )
        .expect("peridot.stdengine.entity-set-render-data.init");
    // let script_component = wasmtime::component::Component::from_file(&script_engine, std::env::current_exe().unwrap().parent().unwrap().join("../../../../../examples/image-plane/scripts/test/target/wasm32-wasip2/debug/test_script.wasm")).unwrap();
    let script_component = wasmtime::component::Component::from_file(&script_engine, std::env::current_exe().unwrap().parent().unwrap().join("../../../../../examples/image-plane/scripts/test-cs/bin/Debug/net10.0/wasi-wasm/publish/test-cs.wasm")).unwrap();
    let script_instance = linker
        .instantiate_async(&mut global_store, &script_component)
        .await
        .expect("instantiate");
    println!("[script instantiated] {script_instance:?}");
    script_instance
        .get_typed_func::<(), ()>(&mut global_store, "setup")
        .expect("no setup function exposed")
        .call_async(&mut global_store, ())
        .await
        .expect("script.setup.execute");
    let script_update_fn = script_instance
        .get_typed_func::<(), ()>(&mut global_store, "update")
        .expect("script.update.lookup");

    let (bgm,): (PreloadedPlayableWav,) =
        futures_util::try_join!(e.load_async("bgm")).expect("asset loading");

    // TODO: streamingなassetが複数ある時に相性が悪い どうしたものか
    let bgm = Arc::new(RwLock::new(bgm));
    e.audio_mixer().write().add_process(bgm.clone());
    e.audio_mixer().write().set_master_volume(0.5);

    bgm.write().play();

    peridot_stdengine::run(&mut std_engine, e, |std_engine, _e, fd| {
        global_store.data_mut().active_frame_delta_time = fd.delta_time.as_secs_f32();
        script_update_fn
            .call(&mut global_store, ())
            .expect("script.update.execute");
    })
    .await;
}
