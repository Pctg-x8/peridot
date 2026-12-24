use parking_lot::RwLock;
use peridot::audio::PreloadedPlayableWav;
use peridot::math::{ProjectionMethod, Quaternion, Vector3};
use peridot_math::{PhysicalScreenFitting, Vector2, Zero};
use peridot_stdengine::{
    CameraData, CameraDepthStencilBufferRequirement, CameraOutputSize, Engine as StdEngine,
    EntityHandle, EntityRenderData, MaterialPropertyBlock,
};
use std::sync::Arc;

struct ScriptingState {
    wasi_ctx: wasmtime_wasi::WasiCtx,
    res_table: wasmtime::component::ResourceTable,
    std_engine_ptr: std::sync::atomic::AtomicPtr<StdEngine>,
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
}

pub async fn game_main<'q>(e: &mut peridot::Engine<'q, impl peridot::NativeLinker>) {
    let mut std_engine = StdEngine::new(e);

    let script_engine =
        wasmtime::Engine::new(&wasmtime::Config::default()).expect("script_engine.init");
    let mut global_store = wasmtime::Store::new(
        &script_engine,
        ScriptingState {
            wasi_ctx: wasmtime_wasi::WasiCtx::builder().build(),
            res_table: wasmtime::component::ResourceTable::new(),
            std_engine_ptr: std::sync::atomic::AtomicPtr::new(&mut std_engine),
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
    let mut stdengine_if = linker
        .instance("peridot:peridot/stdengine")
        .expect("peridot.stdengine.init");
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
    let script_component = wasmtime::component::Component::from_file(&script_engine, std::env::current_exe().unwrap().parent().unwrap().join("../../../../../examples/image-plane/scripts/test/target/wasm32-wasip2/debug/test_script.wasm")).unwrap();
    let script_instance = linker
        .instantiate(&mut global_store, &script_component)
        .expect("instantiate");
    let script_main_fn = script_instance
        .get_typed_func::<(), ()>(&mut global_store, "main")
        .unwrap();
    script_main_fn.call(&mut global_store, ()).unwrap();

    let (bgm,): (PreloadedPlayableWav,) =
        futures_util::try_join!(e.load_async("bgm")).expect("asset loading");

    // TODO: streamingなassetが複数ある時に相性が悪い どうしたものか
    let bgm = Arc::new(RwLock::new(bgm));
    e.audio_mixer().write().add_process(bgm.clone());
    e.audio_mixer().write().set_master_volume(0.5);

    let plane_mesh =
        std_engine.create_runtime_asset(peridot::Primitive::uv_plane_centric_xy(1.0, 0.0), e);
    let mat = std_engine
        .load_asset::<peridot_material::MaterialAsset>("plane", e)
        .expect("loading plane mat")
        .expect("missing plane mat");
    let plane_object = std_engine.create_entity();
    plane_object.set_render_data(
        EntityRenderData {
            mesh: plane_mesh,
            material: mat,
            material_property_block: MaterialPropertyBlock::new(
                &mut std_engine,
                mat,
                Default::default(),
            ),
            order_override: None,
        },
        &mut std_engine,
    );

    bgm.write().play();

    peridot_stdengine::run(&mut std_engine, e, |std_engine, _e, fd| {
        let dtsec = fd.delta_time.as_secs_f32();
        plane_object.modify_transform(std_engine).rotation *=
            Quaternion::new((dtsec * 90.0).to_radians(), Vector3::up());
    })
    .await;
}
