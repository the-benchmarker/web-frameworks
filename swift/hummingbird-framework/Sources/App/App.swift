import Configuration
import Hummingbird
import Logging

@main
struct App {
    static func main() async throws {
        // Application will read configuration from the following in the order listed
        // Environment variables, defaults provided in memory
        let reader = ConfigReader(providers: [
            EnvironmentVariablesProvider(),
            InMemoryProvider(values: [:]),
        ])
        let app = try await buildApplication(reader: reader)
        try await app.runService()
    }
}
