use parking_lot::RwLock;
use peridot::audio::PreloadedPlayableWav;
use peridot::math::{ProjectionMethod, Quaternion, Vector3};
use peridot_math::Zero;
use peridot_stdengine::{
    CameraData, CameraDepthStencilBufferRequirement, Engine as StdEngine, EntityRenderData,
    MaterialPropertyBlock,
};
use std::sync::Arc;

pub async fn game_main<'q>(e: &mut peridot::Engine<'q, impl peridot::NativeLinker>) {
    peridot_perf_profiler::init_profiler();
    let mut std_engine = StdEngine::new(e);

    let (bgm,): (PreloadedPlayableWav,) =
        futures_util::try_join!(e.load_async("bgm")).expect("asset loading");

    // TODO: streamingなassetが複数ある時に相性が悪い どうしたものか
    let bgm = Arc::new(RwLock::new(bgm));
    e.audio_mixer().write().add_process(bgm.clone());
    e.audio_mixer().write().set_master_volume(0.5);

    let camera_object = std_engine.create_entity();
    camera_object.set_camera(
        CameraData {
            projection_method: ProjectionMethod::Physical {
                focal_length: 30.0,
                sensor_size: peridot_math::Vector2(35.0, 24.0),
                screen_fitting: peridot_math::PhysicalScreenFitting::Shrink,
                lens_shift: peridot_math::Vector2(0.0, 0.0),
            },
            depth_range: (0.1f32..10.0f32).into(),
            output_size: peridot_stdengine::CameraOutputSize::FinalRenderTarget,
            depth_stencil: CameraDepthStencilBufferRequirement::empty(),
            order: 0,
        },
        &mut std_engine,
    );
    {
        let tf = camera_object.modify_transform(&mut std_engine);
        tf.position = Vector3(-4.0, -1.0, -3.0);
        tf.rotation = tf.position.look_at(Vector3::ZERO, None);
    }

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

    peridot_perf_profiler::fini_profiler();
}
