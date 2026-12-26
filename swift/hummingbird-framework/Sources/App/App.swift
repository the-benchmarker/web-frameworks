import Configuration
import Hummingbird
import Logging

@main
struct App {
    static func main() async throws {
        // Application will read configuration from the following in the order listed
        // Command line, Environment variables, dotEnv file, defaults provided in memory
        let reader = ConfigReader(providers: [
            CommandLineArgumentsProvider(),
            EnvironmentVariablesProvider(),
            InMemoryProvider(values: [
                "http.serverName": "Benchmarker",
                "http.port": 3000,
            ]),
        ])
        let app = try await buildApplication(reader: reader)
        try await app.runService()
    }
}
