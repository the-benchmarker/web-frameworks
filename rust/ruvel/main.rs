mod app;
mod bootstrap;
mod routes;

#[tokio::main]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
    // Instantiate application through bootstrap file
    let app = bootstrap::app().await;
    let port = std::env::var("PORT")
        .ok()
        .and_then(|port| port.parse::<u16>().ok())
        .unwrap_or(3000);
    let listener = tokio::net::TcpListener::bind(("0.0.0.0", port)).await?;

    // Serve directly so the framework's startup banner is not printed.
    app.serve(listener).await
}
