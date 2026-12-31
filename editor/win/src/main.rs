#![windows_subsystem = "windows"]

use windows::{
    Win32::System::Diagnostics::Debug::{OutputDebugStringA, OutputDebugStringW},
    core::{PCSTR, PCWSTR},
};

fn main() {
    // forward panic to debug console
    std::panic::set_hook(Box::new(|panic| unsafe {
        let panic_msg = std::ffi::CString::new(panic.to_string())
            .unwrap_or_else(|_| c"<<Could not convert panic message!>>".into());

        OutputDebugStringA(PCSTR(panic_msg.as_ptr().cast()));
    }));

    tracing_subscriber::fmt()
        .pretty()
        .with_ansi(false)
        // TODO: リリース番では制限したい
        .with_max_level(tracing::Level::TRACE)
        // .with_env_filter(tracing_subscriber::EnvFilter::from_default_env())
        .with_writer(DebugOutputWriter)
        .init();

    peridot_marble_editor_core::launch();
}

pub struct DebugOutputWriter;
impl<'a> tracing_subscriber::fmt::MakeWriter<'a> for DebugOutputWriter {
    type Writer = &'a Self;

    fn make_writer(&'a self) -> Self::Writer {
        self
    }
}
impl std::io::Write for &'_ DebugOutputWriter {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        let zero_terminated = unsafe {
            core::str::from_utf8_unchecked(buf)
                .encode_utf16()
                .chain(core::iter::once(0))
                .collect::<Vec<_>>()
        };

        unsafe {
            OutputDebugStringW(PCWSTR(zero_terminated.as_ptr()));
        }

        Ok(buf.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}
