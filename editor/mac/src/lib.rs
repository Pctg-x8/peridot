mod logging;

#[unsafe(no_mangle)]
pub extern "C" fn rs_launch() {
    logging::init();

    peridot_marble_editor_core::launch();
}
