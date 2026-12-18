use bedrock::{self as br};
use peridot_material::MaterialPropertySlot;
use peridot_stdengine::{CameraData, EntityRenderData, MaterialPropertyBlock};
use rand::{Rng, seq::IndexedRandom};

// TODO: 自動で推定できるようにする
const DEPTH_BUFFER_FORMAT: br::Format = br::vk::VK_FORMAT_D32_SFLOAT;

pub async fn game_main(e: &mut peridot::Engine<'_, impl peridot::NativeLinker>) {
    let mut std_engine = peridot_stdengine::Engine::new(e);

    let camera_object = std_engine.create_entity();
    camera_object.set_camera(
        CameraData {
            projection_method: peridot::math::ProjectionMethod::Perspective {
                fov: 60.0f32.to_radians(),
            },
            depth_range: (0.1f32..100.0f32).into(),
            output_size: std_engine.final_rt_size(),
            depth_buffer_format: Some(DEPTH_BUFFER_FORMAT),
            order: 0,
        },
        &mut std_engine,
    );
    {
        let tf = camera_object.modify_transform(&mut std_engine);
        tf.position = peridot::math::Vector3(0.0, 0.0, -20.0);
        tf.rotation = tf
            .position
            .look_at(peridot::math::Vector3(0.0, 0.0, 0.0), None);
    }

    let base_mesh =
        std_engine.create_runtime_asset(peridot::Primitive::uv_plane_centric_xy(1.0, 0.0), e);
    let base_mat = std_engine
        .load_asset::<peridot_material::MaterialAsset>("base", e)
        .expect("invalid base mat")
        .expect("no base mat");
    let sprites = [
        std_engine
            .load_asset::<peridot_sprite_atlas::SpriteAsset>("images.testpic1", e)
            .expect("load failed")
            .expect("no sprite"),
        std_engine
            .load_asset::<peridot_sprite_atlas::SpriteAsset>("images.testpic2", e)
            .expect("load failed")
            .expect("no sprite"),
        std_engine
            .load_asset::<peridot_sprite_atlas::SpriteAsset>("images.testpic3", e)
            .expect("load failed")
            .expect("no sprite"),
        std_engine
            .load_asset::<peridot_sprite_atlas::SpriteAsset>("images.testpic4", e)
            .expect("load failed")
            .expect("no sprite"),
    ];

    const OBJECTS: usize = 100;
    let mut rng = rand::rng();
    let objects = (0..OBJECTS)
        .map(|_| {
            let entity = std_engine.create_entity();
            entity.set_render_data(
                EntityRenderData {
                    mesh: base_mesh,
                    material: base_mat,
                    material_property_block: MaterialPropertyBlock::new(
                        &mut std_engine,
                        base_mat,
                        // initial sprite choice
                        FromIterator::from_iter([(
                            "material-properties.main-sprite".into(),
                            MaterialPropertySlot::Sprite2D(
                                sprites[rng.random_range(0..sprites.len())].into_untyped(),
                            ),
                        )]),
                    ),
                    order_override: None,
                },
                &mut std_engine,
            );

            // initial pos
            let tf = entity.modify_transform(&mut std_engine);
            tf.position = peridot::math::Vector3(
                rng.random_range(-10.0..=10.0),
                rng.random_range(-10.0..=10.0),
                rng.random_range(-10.0..=10.0),
            );
            tf.rotation = peridot::math::Quaternion::new(
                rng.random_range(0.0f32..=360.0f32).to_radians(),
                peridot::math::Vector3::up(),
            );

            entity
        })
        .collect::<Vec<_>>();

    peridot_stdengine::run(&mut std_engine, e, |std_engine, _e, fd| {
        for o in objects.iter() {
            let tf = o.modify_transform(std_engine);
            tf.rotation *= peridot::math::Quaternion::new(
                (60.0 * fd.delta_time.as_secs_f32()).to_radians(),
                peridot::math::Vector3::up(),
            );
            tf.position += peridot::math::Vector3::down() * (1.0 * fd.delta_time.as_secs_f32());
            if tf.position.1 < -10.0 {
                // reuse
                tf.position = peridot::math::Vector3(
                    rng.random_range(-10.0..=10.0),
                    tf.position.1 + 20.0,
                    rng.random_range(-10.0..=10.0),
                );
                o.modify_render_data(std_engine)
                    .expect("no render data setup?")
                    .material_set_sprite2d(
                        "material-properties.main-sprite".into(),
                        *sprites.choose(&mut rng).expect("empty sprites"),
                    );
            }
        }
    })
    .await;
}
