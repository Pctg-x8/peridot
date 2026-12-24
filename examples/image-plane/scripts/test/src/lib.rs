wit_bindgen::generate!({ path: "../../wit", inline: "package peridot:combined; world exposure { include peridot:peridot/core; import peridot:peridot/stdengine; }", generate_all });

pub struct Script;
export!(Script);
impl Guest for Script {
    fn main() {
        peridot::peridot::debug::log("script main");

        let main_camera = peridot::peridot::stdengine::create_entity();
        peridot::peridot::stdengine::entity_set_camera(
            main_camera,
            peridot::peridot::stdengine::EntityCameraData {
                projection_method:
                    peridot::peridot::stdengine::EntityCameraProjectionMethod::Physical(
                        peridot::peridot::stdengine::EntityCameraProjectionMethodPhysical {
                            focal_length: 30.0,
                            sensor_size: (35.0, 24.0),
                            screen_fitting:
                                peridot::peridot::stdengine::EntityCameraScreenFitting::Shrink,
                            lens_shift: (0.0, 0.0),
                        },
                    ),
                min_depth: 0.1,
                max_depth: 10.0,
                output_size: peridot::peridot::stdengine::EntityCameraOutputSize::FinalRenderTarget,
                depth_stencil:
                    peridot::peridot::stdengine::EntityCameraDepthStencilBufferRequirement::empty(),
                order: 0,
            },
        );
        let pos = peridot_math::Vector3(-4.0f32, -1.0f32, -3.0f32);
        let rot = pos.look_at(peridot_math::Vector3(0.0, 0.0, 0.0), None);
        peridot::peridot::stdengine::entity_transform_set_position(
            main_camera,
            pos.0,
            pos.1,
            pos.2,
        );
        peridot::peridot::stdengine::entity_transform_set_rotation(
            main_camera,
            rot.0,
            rot.1,
            rot.2,
            rot.3,
        );
    }
}
