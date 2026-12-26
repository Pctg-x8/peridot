#[repr(transparent)]
pub struct UnsafeSyncCell<T>(pub core::cell::Cell<T>);
unsafe impl<T> Sync for UnsafeSyncCell<T> where T: Sync {}
unsafe impl<T> Send for UnsafeSyncCell<T> where T: Send {}
