use std::future::Future;
use std::mem::MaybeUninit;
mod audio;
use audio::NativeAudioEngine;
use log::*;
use parking_lot::RwLock;
use windows::Win32::System::Threading::{CreateEventW, SetEvent, INFINITE};
mod input;
mod userlib;
use std::ffi::CStr;
use std::sync::Arc;
use tracing_subscriber::prelude::__tracing_subscriber_SubscriberExt;
use tracing_subscriber::util::SubscriberInitExt;
use windows::Win32::Foundation::{
    CloseHandle, HANDLE, HINSTANCE, HWND, LPARAM, LRESULT, POINT, RECT, WAIT_FAILED, WAIT_OBJECT_0,
    WAIT_TIMEOUT, WPARAM,
};
use windows::Win32::Graphics::Gdi::MapWindowPoints;
use windows::Win32::System::Com::{CoInitializeEx, CoUninitialize, COINIT, COINIT_MULTITHREADED};
use windows::Win32::System::LibraryLoader::GetModuleHandleA;
use windows::Win32::UI::HiDpi::{SetProcessDpiAwareness, PROCESS_SYSTEM_DPI_AWARE};
use windows::Win32::UI::WindowsAndMessaging::{
    AdjustWindowRectEx, CreateWindowExA, DefWindowProcA, DispatchMessageA, GetClientRect,
    GetWindowLongPtrA, LoadCursorW, MsgWaitForMultipleObjectsEx, PeekMessageA, PostQuitMessage,
    RegisterClassExA, SetWindowLongPtrA, ShowWindow, TranslateMessage, CW_USEDEFAULT,
    GWLP_USERDATA, IDC_ARROW, MWMO_INPUTAVAILABLE, PM_REMOVE, QS_ALLINPUT, SW_SHOWNORMAL,
    WINDOW_LONG_PTR_INDEX, WM_DESTROY, WM_INPUT, WM_QUIT, WM_SIZE, WNDCLASSEXA, WS_EX_APPWINDOW,
    WS_EX_NOREDIRECTIONBITMAP, WS_OVERLAPPEDWINDOW,
};

mod presenter;
use self::presenter::Presenter;

const LPSZCLASSNAME: &'static str = "mainWindow\0";

#[inline]
const fn loword(dw: usize) -> u16 {
    (dw & 0xffff) as _
}
#[inline]
const fn hiword(dw: usize) -> u16 {
    ((dw >> 16) & 0xffff) as _
}

#[inline]
fn module_handle() -> HINSTANCE {
    unsafe { core::mem::transmute(GetModuleHandleA(None).expect("Failed to get module handle")) }
}

struct CoScopeGuard;
impl CoScopeGuard {
    fn init(apartment: COINIT) -> windows::core::Result<Self> {
        unsafe { CoInitializeEx(None, apartment).map(|_| Self) }
    }
}
impl Drop for CoScopeGuard {
    fn drop(&mut self) {
        unsafe { CoUninitialize() }
    }
}

pub struct ThreadsafeWindowOps(HWND);
unsafe impl Sync for ThreadsafeWindowOps {}
unsafe impl Send for ThreadsafeWindowOps {}
impl ThreadsafeWindowOps {
    #[inline]
    pub fn map_points_from_desktop(&self, p: &mut [POINT]) {
        unsafe {
            MapWindowPoints(None, self.0, p);
        }
    }

    #[inline]
    pub fn get_client_rect(&self) -> RECT {
        let mut rc = std::mem::MaybeUninit::uninit();
        unsafe {
            GetClientRect(self.0, rc.as_mut_ptr()).expect("Failed to get client rect");
            rc.assume_init()
        }
    }

    #[inline]
    pub fn set_window_long_ptr(&mut self, index: WINDOW_LONG_PTR_INDEX, long: isize) -> isize {
        unsafe { SetWindowLongPtrA(self.0, index, long) }
    }
}

pub struct GameDriver {
    base: peridot::Engine<'static, NativeLink>,
    _snd: NativeAudioEngine,
    current_size: peridot::math::Vector2<u32>,
    ri_handler: self::input::RawInputHandler,
    event_sender: async_std::channel::Sender<peridot::EngineEvent>,
}

struct Event(HANDLE);
impl Drop for Event {
    fn drop(&mut self) {
        if let Err(e) = unsafe { CloseHandle(self.0) } {
            tracing::error!(reason = %e, "event.close");
        }
    }
}
impl Event {
    pub fn new(manual_reset: bool, initial_signaled: bool) -> windows::core::Result<Self> {
        let h = unsafe { CreateEventW(None, manual_reset, initial_signaled, None)? };
        Ok(Self(h))
    }

    pub fn set(&self) -> windows::core::Result<()> {
        unsafe { SetEvent(self.0) }
    }

    pub const fn handle(&self) -> HANDLE {
        self.0
    }
}

static USERCODE_WAKER_VTABLE: core::task::RawWakerVTable = core::task::RawWakerVTable::new(
    |ptr| core::task::RawWaker::new(ptr, &USERCODE_WAKER_VTABLE),
    |ptr| {
        if let Err(e) = unsafe { &*ptr.cast::<Event>() }.set() {
            tracing::error!(reason = %e, "usercode_thread.wake");
        }
    },
    |ptr| {
        if let Err(e) = unsafe { &*ptr.cast::<Event>() }.set() {
            tracing::error!(reason = %e, "usercode_thread.wake");
        }
    },
    |_| {},
);
#[inline(always)]
fn create_waker(notify: &Event) -> core::task::Waker {
    unsafe { core::task::Waker::new(core::ptr::from_ref(notify).cast(), &USERCODE_WAKER_VTABLE) }
}

#[async_std::main]
async fn main() {
    let fmt = tracing_subscriber::fmt::layer().pretty();
    let filter = tracing_subscriber::filter::EnvFilter::from_default_env();
    tracing_subscriber::registry().with(fmt).with(filter).init();

    let _co = CoScopeGuard::init(COINIT_MULTITHREADED).expect("Initializing COM");

    unsafe {
        SetProcessDpiAwareness(PROCESS_SYSTEM_DPI_AWARE).expect("Failed to set dpi awareness");
    }

    let wca = WNDCLASSEXA {
        cbSize: std::mem::size_of::<WNDCLASSEXA>() as _,
        hInstance: module_handle(),
        lpszClassName: windows::core::PCSTR(LPSZCLASSNAME.as_ptr() as *const _),
        lpfnWndProc: Some(window_callback),
        hCursor: unsafe { LoadCursorW(None, IDC_ARROW).expect("Failed to load default cursor") },
        ..unsafe { MaybeUninit::zeroed().assume_init() }
    };
    let wcatom = unsafe { RegisterClassExA(&wca) };
    if wcatom <= 0 {
        panic!("Register Class Failed!");
    }

    let wname_c =
        std::ffi::CString::new(userlib::APP_TITLE).expect("Unable to generate a c-style string");
    let wsex = if cfg!(feature = "transparent") {
        WS_EX_APPWINDOW | WS_EX_NOREDIRECTIONBITMAP
    } else {
        WS_EX_APPWINDOW
    };
    let style = WS_OVERLAPPEDWINDOW;
    let mut wrect = RECT {
        left: 0,
        top: 0,
        right: 640,
        bottom: 480,
    };
    unsafe {
        AdjustWindowRectEx(&mut wrect, style, false, WS_EX_APPWINDOW)
            .expect("Failed to calculate window geometry");
    }
    let w = unsafe {
        CreateWindowExA(
            wsex,
            windows::core::PCSTR(core::ptr::without_provenance(wcatom as _)),
            windows::core::PCSTR(wname_c.as_ptr() as _),
            style,
            CW_USEDEFAULT,
            CW_USEDEFAULT,
            wrect.right - wrect.left,
            wrect.bottom - wrect.top,
            None,
            None,
            wca.hInstance,
            None,
        )
    };
    if w.0 == 0 {
        panic!("Create Window Failed!");
    }

    unsafe {
        ShowWindow(w, SW_SHOWNORMAL);
    }

    let w = Arc::new(RwLock::new(ThreadsafeWindowOps(w)));
    let io_reactor_thread = peridot::native_io::windows::spawn_io_reactor_thread();

    // Resizeをここに入れると詰まるので対策が必要（結局個別のイベントバスになるのか.......
    let (events_sender, events_receiver) = async_std::channel::unbounded::<peridot::EngineEvent>();
    let (_frame_timing_sender, frame_timing_receiver) = async_std::channel::bounded::<()>(1);
    let events_sender_th = events_sender.clone();

    let event_queue = core::pin::pin!(peridot::EventQueue::new());
    let event_queue_lifetime_extended: &'static peridot::EventQueue =
        unsafe { &*(&*event_queue as *const _) };
    let mut frame_draining = false;
    let frame_draining_lifetime_extended: &'static mut bool =
        unsafe { &mut *core::ptr::from_mut(&mut frame_draining) };

    run(
        async move {
            let mut base = peridot::Engine::new(
                userlib::APP_IDENTIFIER,
                userlib::APP_VERSION,
                NativeLink {
                    al: AssetProvider::new(),
                    window: w.clone(),
                },
                bedrock::vk::VkPhysicalDeviceFeatures {
                    ..unsafe { core::mem::MaybeUninit::zeroed().assume_init() }
                },
                (events_sender_th.clone(), events_receiver),
                frame_timing_receiver,
                event_queue_lifetime_extended,
                frame_draining_lifetime_extended,
            );
            let ri_handler = self::input::RawInputHandler::init();
            base.input_mut()
                .set_nativelink(Box::new(self::input::NativeInputHandler::new(w.clone())));
            base.post_init();
            let _snd = NativeAudioEngine::new(base.audio_mixer().clone())
                .expect("Initializing AudioEngine");

            let mut driver = GameDriver {
                base,
                _snd,
                current_size: peridot::math::Vector2(640, 480),
                ri_handler,
                event_sender: events_sender_th,
            };
            w.write()
                .set_window_long_ptr(GWLP_USERDATA, &mut driver as *mut GameDriver as _);

            userlib::game_main(&mut driver.base).await;
        },
        &mut frame_draining,
        &event_queue,
    );

    drop(io_reactor_thread);
}

fn run(
    usercode_task: impl Future<Output = ()> + 'static,
    frame_draining: &mut bool,
    event_queue: &peridot::EventQueue,
) {
    let mut usercode_task = core::pin::pin!(usercode_task);
    let usercode_wake_notify = Event::new(false, false).expect("usercode_waker.native.create");
    let usercode_waker = create_waker(&usercode_wake_notify);
    let mut usercode_ctx = core::task::Context::from_waker(&usercode_waker);

    // initial poll
    let initial_terminated = usercode_task.as_mut().poll(&mut usercode_ctx).is_ready();
    if initial_terminated {
        tracing::warn!("usercode thread has terminated in the initial phase?");
        return;
    }

    let mut msg = core::mem::MaybeUninit::uninit();
    'app: loop {
        let r = unsafe {
            MsgWaitForMultipleObjectsEx(
                Some(&[usercode_wake_notify.handle()]),
                if *frame_draining { 0 } else { INFINITE },
                QS_ALLINPUT,
                MWMO_INPUTAVAILABLE,
            )
        };
        if r == WAIT_FAILED {
            let reason = std::io::Error::last_os_error();
            tracing::error!(%reason, "mainloop.call.native");
            break 'app;
        }
        if r == WAIT_TIMEOUT {
            if *frame_draining {
                event_queue.enqueue(peridot::Event::NextFrame);
            }
            continue;
        }
        if r.0 == WAIT_OBJECT_0.0 + 0 {
            let terminated = usercode_task.as_mut().poll(&mut usercode_ctx).is_ready();
            if terminated {
                tracing::info!("cradle is ongoing to shut down due to usercode thread termination");
                break 'app;
            }

            continue;
        }
        if r.0 == WAIT_OBJECT_0.0 + 1 {
            while unsafe { PeekMessageA(msg.as_mut_ptr(), None, 0, 0, PM_REMOVE).as_bool() } {
                if unsafe { (*msg.as_ptr()).message } == WM_QUIT {
                    tracing::info!("cradle is going to shut down due to quit sysapi call");
                    break 'app;
                }

                unsafe {
                    TranslateMessage(msg.as_ptr());
                    DispatchMessageA(msg.as_ptr());
                }
            }

            if *frame_draining {
                event_queue.enqueue(peridot::Event::NextFrame);
            }
            continue;
        }

        tracing::warn!(?r, "unhandled main loop wait result");
    }

    event_queue.enqueue(peridot::Event::Shutdown);
    let waker = unsafe {
        core::task::Waker::from_raw(core::task::RawWaker::new(
            core::ptr::null(),
            &USERCODE_WAKER_VTABLE,
        ))
    };
    let mut term_ctx = core::task::Context::from_waker(&waker);
    while usercode_task.as_mut().poll(&mut term_ctx).is_pending() {}
}

extern "system" fn window_callback(w: HWND, msg: u32, wparam: WPARAM, lparam: LPARAM) -> LRESULT {
    if msg == WM_DESTROY {
        unsafe {
            PostQuitMessage(0);
        }
        return LRESULT(0);
    }

    if msg == WM_SIZE {
        let p = unsafe { GetWindowLongPtrA(w, GWLP_USERDATA) as *mut GameDriver };
        if let Some(driver) = unsafe { p.as_mut() } {
            let (w, h) = (loword(lparam.0 as _), hiword(lparam.0 as _));
            let size = peridot::math::Vector2(w as u32, h as u32);
            if driver.current_size != size {
                driver.current_size = size.clone();
                async_std::task::spawn(
                    driver.event_sender.send(peridot::EngineEvent::Resize(size)),
                );
            }
        }

        return LRESULT(0);
    }

    if msg == WM_INPUT {
        let p = unsafe { GetWindowLongPtrA(w, GWLP_USERDATA) as *mut GameDriver };
        if let Some(driver) = unsafe { p.as_mut() } {
            driver
                .ri_handler
                .handle_wm_input(driver.base.input_mut(), lparam);
        }

        return LRESULT(0);
    }

    unsafe { DefWindowProcA(w, msg, wparam, lparam) }
}

use std::path::PathBuf;

struct AssetProvider {
    base: PathBuf,
    #[cfg(feature = "IterationBuild")]
    builtin_assets_base: PathBuf,
    assetdb: peridot::AssetDatabase,
}
impl AssetProvider {
    fn new() -> Self {
        #[cfg(feature = "UseExternalAssetPath")]
        let base = PathBuf::from(env!("PERIDOT_EXTERNAL_ASSET_PATH"));
        #[cfg(not(feature = "UseExternalAssetPath"))]
        let base = {
            let mut exe =
                std::env::current_exe().expect("Unable to determine the location of exe file");
            exe.pop();
            exe.push("/assets");
            exe
        };
        trace!("Asset BaseDirectory={}", base.display());

        let assetdb = match peridot::AssetDatabase::open(&base) {
            Ok(x) => x,
            Err(e) => {
                tracing::error!(reason = ?e, "Failed to open asset database");
                std::process::abort();
            }
        };

        AssetProvider {
            base,
            #[cfg(feature = "IterationBuild")]
            builtin_assets_base: PathBuf::from(env!("PERIDOT_BUILTIN_ASSET_PATH")),
            assetdb,
        }
    }
}
impl peridot::PlatformAssetLoader for AssetProvider {
    type AssetBlob<'a> = peridot::native_io::windows::NativeFileBlobRandomReader;
    type AssetBlobAsync<'a> = peridot::native_io::windows::NativeFileBlobAsyncRandomReader;
    type StreamingAsset<'a> = std::fs::File;

    #[inline(always)]
    fn asset_db<'a>(&'a self) -> &'a peridot::AssetDatabase {
        &self.assetdb
    }

    #[tracing::instrument(name = "AssetProvider::get", skip(self))]
    fn get<'a>(&'a self, id: peridot::AssetID) -> std::io::Result<Self::AssetBlob<'a>> {
        peridot::native_io::windows::NativeFileBlobRandomReader::open(
            &self.base.join(id.build_runtime_asset_path_relative()),
        )
    }

    #[tracing::instrument(name = "AssetProvider(windows)::get_async", skip(self))]
    fn get_async<'a>(
        &'a self,
        id: peridot::AssetID,
    ) -> impl core::future::Future<Output = std::io::Result<Self::AssetBlobAsync<'a>>> {
        async move {
            peridot::native_io::windows::NativeFileBlobAsyncRandomReader::open(
                &self.base.join(id.build_runtime_asset_path_relative()),
            )
        }
    }

    fn get_streaming<'a>(
        &'a self,
        id: peridot::AssetID,
    ) -> std::io::Result<Self::StreamingAsset<'a>> {
        std::fs::File::open(&self.base.join(id.build_runtime_asset_path_relative()))
    }
}

struct NativeLink {
    al: AssetProvider,
    window: Arc<RwLock<ThreadsafeWindowOps>>,
}
impl peridot::NativeLinker for NativeLink {
    type AssetLoader = AssetProvider;
    type Presenter = Presenter;

    #[cfg(not(feature = "transparent"))]
    fn instance_extensions(&self) -> Vec<&CStr> {
        vec![c"VK_KHR_surface", c"VK_KHR_win32_surface"]
    }
    #[cfg(feature = "transparent")]
    fn instance_extensions(&self) -> Vec<&CStr> {
        vec![
            c"VK_KHR_external_memory_capabilities",
            c"VK_KHR_external_semaphore_capabilities",
        ]
    }
    #[cfg(not(feature = "transparent"))]
    fn device_extensions(&self) -> Vec<&CStr> {
        vec![c"VK_KHR_swapchain"]
    }
    #[cfg(feature = "transparent")]
    fn device_extensions(&self) -> Vec<&CStr> {
        vec![
            c"VK_KHR_external_memory",
            c"VK_KHR_external_memory_win32",
            c"VK_KHR_external_semaphore",
            c"VK_KHR_external_semaphore_win32",
        ]
    }

    fn asset_loader(&self) -> &AssetProvider {
        &self.al
    }
    fn new_presenter(&self, g: &peridot::Graphics) -> Presenter {
        Presenter::new(g, self.window.clone())
    }
}
