use axum::extract::Path;
use pakem::prelude::*;

#[tokio::main]
async fn main() {
    unsafe {
        std::env::set_var("DATABASE_URL", "sqlite::memory:");
        std::env::set_var("APP_ENV", "production");
    }

    let router = Router::new()
        .get("/", || async { "" })
        .get("/user/{id}", |Path(id): Path<String>| async move { id })
        .post("/user", || async { "" });

    Application::new()
        .without_default_middleware()
        .with_web(router)
        .serve("0.0.0.0:3000")
        .await;
}
