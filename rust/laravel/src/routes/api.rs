use laravel::prelude::*;
use laravel::axum::extract::Path;
use serde_json::json;

pub fn routes(route: &mut Router) {
    route.get("/version", async || Json(json!({ "laravel": laravel::VERSION })));
    route.get("/", async || "");
    route.post("/user", async || "");
    route.get("/user/{id}", async |Path(id): Path<String>| id);
}
