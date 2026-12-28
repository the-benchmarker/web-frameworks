use laravel::event::{Event, listener};

use crate::events::ExampleEvent;

#[listener]
pub async fn handle_example(_event: Event<ExampleEvent>) {}
