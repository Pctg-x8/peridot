use std::{
    cell::RefCell,
    fs::File,
    io::{BufWriter, Write},
    path::Path,
    sync::Mutex,
    thread::Thread,
};

use time::OffsetDateTime;
use tracing::{Event, Level, Subscriber, subscriber::DefaultGuard};
use tracing_subscriber::{
    Layer,
    fmt::{FormatFields, format::DefaultFields},
    layer::{Context, SubscriberExt},
    registry::LookupSpan,
    util::SubscriberInitExt,
};

pub fn init() -> DefaultGuard {
    let drop_guard = tracing_subscriber::registry()
        .with(LogLayer {
            fs: LogFile::try_init().map(Mutex::new),
        })
        .with(tracing_subscriber::EnvFilter::from_default_env())
        .set_default();

    std::panic::set_hook(Box::new(|info| {
        tracing::error!(?info, stack = ?std::backtrace::Backtrace::capture(), "application has panicked!");
    }));

    drop_guard
}

struct LogFile(BufWriter<File>);
impl LogFile {
    fn try_init() -> Option<Self> {
        let fs_log_file_dir = Path::new(
            unsafe { core::ffi::CStr::from_ptr(fs_logs_dir_path().cast()) }
                .to_str()
                .inspect_err(|_| unsafe {
                    ni_log_err(c"invalid utf-8 sequence in a path".as_ptr().cast())
                })
                .ok()?,
        );
        if let Err(_) = std::fs::create_dir_all(&fs_log_file_dir) {
            unsafe {
                ni_log_err(c"create_dir_all failed".as_ptr().cast());
            }
            return None;
        }

        Some(Self(BufWriter::new(
            File::options()
                .create(true)
                .truncate(true)
                .write(true)
                .open(fs_log_file_dir.join("editor.log"))
                .inspect_err(|_| unsafe { ni_log_err(c"failed to open file".as_ptr().cast()) })
                .ok()?,
        )))
    }
}

struct LogLayer {
    fs: Option<Mutex<LogFile>>,
}
impl<S: Subscriber + for<'lookup> LookupSpan<'lookup>> Layer<S> for LogLayer {
    fn on_event(&self, event: &Event<'_>, ctx: Context<'_, S>) {
        thread_local! {
            static BUF: RefCell<String> = RefCell::new(String::new());
        }

        BUF.with(|buf| {
            let current_thread = std::thread::current();
            let nowtime = OffsetDateTime::now_utc();

            let mut buflock = buf.try_borrow_mut();
            let mut tmpbuf;
            let buf = match buflock.as_mut() {
                Ok(x) => &mut *x,
                Err(_) => {
                    tmpbuf = String::new();
                    &mut tmpbuf
                }
            };

            if Self::format_event(buf, event, &nowtime, &current_thread, &ctx) {
                match event.metadata().level() {
                    &Level::ERROR => unsafe { ni_log_err(buf.as_ptr()) },
                    &Level::WARN => unsafe { ni_log_warn(buf.as_ptr()) },
                    &Level::INFO => unsafe { ni_log_info(buf.as_ptr()) },
                    &Level::DEBUG => unsafe { ni_log_debug(buf.as_ptr()) },
                    _ => unsafe { ni_log_trace(buf.as_ptr()) },
                }

                if let Some(ref fs) = self.fs {
                    let mut fs = fs.lock().expect("poisoned");
                    if let Err(_) = fs.0.write_all(&buf.as_bytes()[..buf.len() - 1]) {
                        unsafe {
                            ni_log_err(c"Failed to write fs log".as_ptr().cast());
                        }
                    }
                    if let Err(_) = fs.0.write_all(b"\n\n") {
                        unsafe {
                            ni_log_err(c"Failed to write fs log".as_ptr().cast());
                        }
                    }

                    if let Err(_) = fs.0.flush() {
                        unsafe {
                            ni_log_err(c"Failed to flush fs log".as_ptr().cast());
                        }
                    }
                }
            }

            buf.clear();
        })
    }
}
impl LogLayer {
    fn format_event<S: Subscriber + for<'lookup> LookupSpan<'lookup>>(
        sink: &mut String,
        event: &Event,
        at: &OffsetDateTime,
        on_thread: &Thread,
        ctx: &Context<'_, S>,
    ) -> bool {
        if let Err(_) = at.format_into(
            StringIoWriteWrapper::from_ref_mut(sink),
            &time::format_description::well_known::Iso8601::DEFAULT,
        ) {
            unsafe {
                ni_log_err(c"unable to format event".as_ptr().cast());
            }

            return false;
        }

        let mut writer = tracing_subscriber::fmt::format::Writer::new(sink);
        if let Err(_) = write!(
            writer,
            " [{}] {}: ",
            event.metadata().level(),
            event.metadata().target()
        ) {
            unsafe {
                ni_log_err(c"unable to format event".as_ptr().cast());
            }

            return false;
        }
        if let Err(_) = DefaultFields::new().format_fields(writer.by_ref(), event) {
            unsafe {
                ni_log_err(c"unable to format event".as_ptr().cast());
            }

            return false;
        }
        if let Err(_) = write!(
            writer,
            "\n  at {}:{} ",
            event.metadata().file().unwrap_or("<unknown file>"),
            event.metadata().line().unwrap_or(0)
        ) {
            unsafe {
                ni_log_err(c"unable to format event".as_ptr().cast());
            }

            return false;
        }
        if let Err(_) = match on_thread.name() {
            Some(n) => write!(writer, "[{n}]"),
            None => write!(writer, "[ThreadID#{:?}]", on_thread.id()),
        } {
            unsafe {
                ni_log_err(c"unable to format event".as_ptr().cast());
            }

            return false;
        }

        if let Some(scope) = ctx.event_scope(event) {
            for s in scope {
                if let Err(_) = write!(
                    writer,
                    "\n  in {}:{} {}",
                    s.metadata().file().unwrap_or("<unknown file>"),
                    s.metadata().line().unwrap_or(0),
                    s.name()
                ) {
                    unsafe {
                        ni_log_err(c"unable to format event".as_ptr().cast());
                    }

                    return false;
                }
            }
        }

        if let Err(_) = write!(writer, "\0") {
            unsafe {
                ni_log_err(c"unable to format event".as_ptr().cast());
            }
            return false;
        }

        true
    }
}

#[repr(transparent)]
struct StringIoWriteWrapper(pub String);
impl StringIoWriteWrapper {
    #[inline(always)]
    pub const fn from_ref_mut(v: &mut String) -> &mut Self {
        unsafe { core::mem::transmute::<&mut String, &mut Self>(v) }
    }
}
impl std::io::Write for StringIoWriteWrapper {
    #[inline(always)]
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        self.0.push_str(unsafe { str::from_utf8_unchecked(buf) });
        Ok(buf.len())
    }

    #[inline(always)]
    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

unsafe extern "C" {
    fn ni_log_err(msg: *const u8);
    fn ni_log_warn(msg: *const u8);
    fn ni_log_info(msg: *const u8);
    fn ni_log_debug(msg: *const u8);
    fn ni_log_trace(msg: *const u8);

    fn fs_logs_dir_path() -> *const u8;
}
