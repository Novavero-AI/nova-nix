use std::cell::Cell;
use std::collections::HashMap;
use std::panic;
use std::thread;

// Imported through an import library that rustc makes with dlltool.
#[link(name = "kernel32", kind = "raw-dylib")]
extern "system" {
    fn GetCurrentProcessId() -> u32;
}

thread_local! {
    static SLOT: Cell<u32> = const { Cell::new(0) };
}

fn main() {
    println!("build script: {}", env!("CHECKS_BUILD_SCRIPT"));
    println!("proc macro: {}", checks_macros::forty_two!());

    // The one crates.io dependency: cargo runs --frozen, so this line builds
    // only if the crate came from the vendored directory.
    let mut digits = itoa::Buffer::new();
    println!("crates.io crate: {}", digits.format(u64::MAX));

    let process_id = unsafe { GetCurrentProcessId() };
    println!("raw-dylib: {}", if process_id != 0 { "called" } else { "returned 0" });

    panic::set_hook(Box::new(|_| {}));
    let outcome = panic::catch_unwind(|| -> u32 { panic!("unwind check") });
    println!("unwind: {}", if outcome.is_err() { "caught" } else { "not raised" });

    let mut map = HashMap::new();
    map.insert("one", 1);
    println!("hashmap: {}", map["one"]);

    let worker = thread::spawn(|| {
        SLOT.with(|slot| slot.set(7));
        SLOT.with(Cell::get)
    });
    println!("thread: {}", worker.join().expect("the worker thread panicked"));
}
