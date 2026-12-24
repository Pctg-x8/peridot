use peridot_stdengine::{CameraData, Engine as StdEngine, EntityRenderData, MaterialPropertyBlock, CameraDepthStencilBufferRequirement};

pub const INPUT_PLANE_DOWN: u16 = 0;
pub const INPUT_PLANE_LEFT: u8 = 0;
pub const INPUT_PLANE_TOP: u8 = 1;
fn init_controls(e: &mut peridot::Engine<impl peridot::NativeLinker>) {
    e.input_mut()
        .map(peridot::NativeButtonInput::Mouse(0), INPUT_PLANE_DOWN);
    e.input_mut()
        .map(peridot::NativeButtonInput::Touch(0), INPUT_PLANE_DOWN);
    e.input_mut()
        .map(peridot::NativeAnalogInput::MouseX, INPUT_PLANE_LEFT);
    e.input_mut()
        .map(peridot::NativeAnalogInput::TouchMoveX(0), INPUT_PLANE_LEFT);
    e.input_mut()
        .map(peridot::NativeAnalogInput::MouseY, INPUT_PLANE_TOP);
    e.input_mut()
        .map(peridot::NativeAnalogInput::TouchMoveY(0), INPUT_PLANE_TOP);
}

pub async fn game_main<'q>(e: &mut peridot::Engine<'q, impl peridot::NativeLinker>) {
    init_controls(e);
    let mut std_engine = StdEngine::new(e);

    let main_camera = std_engine.create_entity();
    main_camera.set_camera(
        CameraData {
            projection_method: peridot::math::ProjectionMethod::UI {
                design_width: std_engine.final_rt_size().0 as _,
                design_height: std_engine.final_rt_size().1 as _,
            },
            depth_range: (0.1f32..10.0f32).into(),
            output_size: peridot_stdengine::CameraOutputSize::Custom(std_engine.final_rt_size()),
            depth_stencil: CameraDepthStencilBufferRequirement::empty(),
            order: 0,
        },
        &mut std_engine,
    );

    let sprite_plane =
        std_engine.create_runtime_asset(peridot::Primitive::uv_plane_centric(32.0), e);
    let plane_mat = std_engine
        .load_asset::<peridot_stdengine::MaterialAsset>("materials.plane", e)
        .expect("materials.plane.load")
        .expect("materials.plane.notfound");

    let plane = std_engine.create_entity();
    plane.set_render_data(
        EntityRenderData {
            mesh: sprite_plane,
            material: plane_mat,
            material_property_block: MaterialPropertyBlock::new(
                &mut std_engine,
                plane_mat,
                Default::default(),
            ),
            order_override: None,
        },
        &mut std_engine,
    );

    let mut time = 1.0;
    let mut last_mouse_input = false;
    peridot_stdengine::run(&mut std_engine, e, |std_engine, e, fd| {
        time += fd.delta_time.as_secs_f32();

        let current_mouse_input =
            e.input().button_pressing_time(INPUT_PLANE_DOWN) > std::time::Duration::default();
        if !last_mouse_input && current_mouse_input {
            time = 0.0;
            let (ox, oy) = e.input().get_plane_position(0).unwrap_or((0.0, 0.0));
            plane
                .modify_render_data(std_engine)
                .expect("no render data setup")
                .material_set_float2("params.offset".into(), peridot::math::Vector2(ox, oy));
        }
        last_mouse_input = current_mouse_input;

        plane
            .modify_render_data(std_engine)
            .expect("no render data setup")
            .material_set_float("params.time".into(), time);
    })
    .await;
}
