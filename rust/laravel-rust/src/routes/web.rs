use laravel::prelude::*;
use laravel::axum::extract::Path;

pub fn routes(route: &mut Router) {
    route.get("/", async || "");
    route.post("/user", async || "");
    route.get("/user/{id}", async |Path(id): Path<String>| id);

    route.fallback(async || laravel::abort(404));
}
