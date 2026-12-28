# Dart

Each framework is a standalone Dart application. Its `-vm` directory holds
the VM leaderboard entry and points back to the same source. Change the
application once to update both builds.

Run a server from its application directory with Dart 3.14.

```sh
cd dart/shelf
dart pub get
dart run server.dart
```

For Dox, run `dart run build_runner build` after `dart pub get` to generate
the DTOs and dependency injection container. Docker runs this step for you.

Keep routing, request parsing and responses in the framework. Use the local
[`benchmark`](benchmark/lib) package for the [v2](../SCENARIO.md) payloads,
validation and upload checksums. Each application resolves its own dependencies
so a framework's build tools can evolve independently.
