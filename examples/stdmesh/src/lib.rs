use bedrock::{self as br};
use peridot_stdengine::{CameraData, Engine as StdEngine, EntityRenderData, MaterialPropertyBlock, CameraDepthStencilBufferRequirement};

pub async fn game_main<'e, NL: peridot::NativeLinker>(e: &mut peridot::Engine<'e, NL>) {
    let mut std_engine = StdEngine::new(e);

    let main_camera = std_engine.create_entity();
    main_camera.set_camera(
        CameraData {
            projection_method: peridot::math::ProjectionMethod::Perspective {
                fov: 60.0f32.to_radians(),
            },
            depth_range: (0.1f32..100.0f32).into(),
            output_size: std_engine.final_rt_size(),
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

    let mesh = std_engine
        .load_asset::<peridot_stdengine::MeshAsset>("test", e)
        .expect("asset.load")
        .expect("asset.missing");
    let mat = std_engine
        .load_asset::<peridot_stdengine::MaterialAsset>("test", e)
        .expect("asset.mat.load")
        .expect("asset.mat.missing");

    let object = std_engine.create_entity();
    object.set_render_data(
        EntityRenderData {
            mesh,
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

    peridot_stdengine::run(&mut std_engine, e, |_std_engine, _e, _fd| {}).await;
}
