mod logging;

#[unsafe(no_mangle)]
pub extern "C" fn rs_launch() {
    let logging_drop = logging::init();

    peridot_marble_editor_core::launch();

    drop(logging_drop);
}
