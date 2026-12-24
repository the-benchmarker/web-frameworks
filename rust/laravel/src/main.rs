use std::process::ExitCode;

// mimalloc handles a server's many small, short-lived allocations across threads faster than the system allocator...
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() -> ExitCode {
    if std::env::args_os().len() <= 1 {
        let exe = std::env::current_exe().unwrap();
        let host = std::env::var("HOST").unwrap_or_else(|_| "0.0.0.0".into());
        let port = std::env::var("PORT").unwrap_or_else(|_| "3000".into());
        let status = std::process::Command::new(exe)
            .args(["serve", "--quiet", "--host", &host, "--port", &port])
            .status()
            .unwrap();
        ExitCode::from(status.code().unwrap_or(1) as u8)
    } else {
        app::configure().run()
    }
}
