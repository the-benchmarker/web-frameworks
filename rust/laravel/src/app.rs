use laravel::foundation::ApplicationBuilder;
use laravel::Application;

use crate::routes;

pub fn configure() -> ApplicationBuilder {
    Application::configure()
        .with_routing(|routing, _| {
            routing
                .api_prefix("")
                .api(routes::web::routes);
        })
}

pub fn create() -> Application {
    configure().create()
}
