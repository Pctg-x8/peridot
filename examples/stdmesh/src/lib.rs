use peridot_stdengine::{
    CameraData, CameraDepthStencilBufferRequirement, Engine as StdEngine, EntityHandle,
    EntityRenderData, MaterialAsset, MaterialPropertyBlock, MeshAsset,
};

pub async fn game_main<'e, NL: peridot::NativeLinker>(e: &mut peridot::Engine<'e, NL>) {
    let mut std_engine = StdEngine::new(e);

    let o = e
        .load::<peridot_prefab_base::GeneratedPrefabAsset>("test")
        .expect("no prefab asset");
    println!("{:#?}", o.root_entity);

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

    let object = instantiate_prefab(&mut std_engine, e, &o.root_entity);

    peridot_stdengine::run(&mut std_engine, e, |_std_engine, _e, _fd| {}).await;
}

fn instantiate_prefab(
    std_engine: &mut StdEngine,
    e: &mut peridot::Engine<impl peridot::NativeLinker>,
    base: &peridot_prefab_base::GeneratedPrefabEntity,
) -> EntityHandle {
    let entity = std_engine.create_entity();
    let tf = entity.modify_transform(std_engine);
    tf.position = base.transform.position;
    tf.rotation = base.transform.rotation;
    tf.scale = base.transform.scale;
    if let Some(ref x) = base.render {
        let mesh = std_engine
            .load_asset_by_id::<MeshAsset>(&x.mesh, e)
            .expect("invalid asset ref")
            .expect("missing asset ref");
        let mat = std_engine
            .load_asset_by_id::<MaterialAsset>(&x.material, e)
            .expect("invalid asset ref")
            .expect("missing asset ref");
        entity.set_render_data(
            EntityRenderData {
                mesh,
                material: mat,
                material_property_block: MaterialPropertyBlock::new(
                    std_engine,
                    mat,
                    Default::default(),
                ),
                order_override: None,
            },
            std_engine,
        );
    }

    for c in base.transform.children.iter() {
        let child_entity = instantiate_prefab(std_engine, e, c);
        child_entity.set_parent(entity, std_engine);
    }

    entity
}
