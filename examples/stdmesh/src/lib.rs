use peridot::math::{Quaternion, Vector3};
use peridot_stdengine::{
    CameraData, CameraDepthStencilBufferRequirement, Engine as StdEngine, PrefabAsset,
};

pub async fn game_main<'e, NL: peridot::NativeLinker>(e: &mut peridot::Engine<'e, NL>) {
    let mut std_engine = StdEngine::new(e);

    let main_camera = std_engine.create_entity();
    main_camera.set_camera(
        CameraData {
            projection_method: peridot::math::ProjectionMethod::Perspective {
                fov: 60.0f32.to_radians(),
            },
            depth_range: (0.1f32..100.0f32).into(),
            output_size: peridot_stdengine::CameraOutputSize::FinalRenderTarget,
            depth_stencil: CameraDepthStencilBufferRequirement::DEPTH,
            order: 0,
        },
        &mut std_engine,
    );
    {
        let tf = main_camera.modify_transform(&mut std_engine);
        tf.position = peridot::math::Vector3(2.0, 5.0, -10.0);
        tf.rotation = tf
            .position
            .look_at(peridot::math::Vector3(0.0, 0.0, 0.0), None);
    }

    let prefab = std_engine
        .load_asset::<PrefabAsset>("test", e)
        .expect("invalid prefab asset")
        .expect("no prefab asset");
    let object = std_engine.instantiate_prefab(prefab);

    peridot_stdengine::run(&mut std_engine, e, |std_engine, _e, fd| {
        object.modify_transform(std_engine).rotation *= Quaternion::new(
            (30.0f32 * fd.delta_time.as_secs_f32()).to_radians(),
            Vector3::up(),
        ) * Quaternion::new(
            (12.0f32 * fd.delta_time.as_secs_f32()).to_radians(),
            Vector3::left(),
        );
    })
    .await;
}
