use std::process::ExitCode;

// mimalloc handles a server's many small, short-lived allocations across threads faster than the system allocator...
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() -> ExitCode {
    unsafe {
        if std::env::var_os("APP_ENV").is_none() {
            std::env::set_var("APP_ENV", "production");
        }
        if std::env::var_os("APP_URL").is_none() {
            std::env::set_var("APP_URL", "http://127.0.0.1:3000");
        }
        if std::env::var_os("APP_KEY").is_none() {
            std::env::set_var("APP_KEY", "base64:AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=");
        }
    }

    if std::env::args_os().len() <= 1 {
        let exe = std::env::current_exe().unwrap();
        let status = std::process::Command::new(exe)
            .args(["serve", "--host", "0.0.0.0", "--port", "3000"])
            .status()
            .unwrap();
        ExitCode::from(status.code().unwrap_or(1) as u8)
    } else {
        app::configure().run()
    }
}
