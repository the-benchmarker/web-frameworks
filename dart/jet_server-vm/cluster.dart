import 'dart:io';
import 'dart:isolate';

/// Start one worker per CPU. Each framework binds its own shared listener.
Future<void> runWorkers(Future<void> Function() start) async {
  // Jet Server's shared listener is native-only on Linux. Elsewhere its
  // Dart IO adapter must run as a single process.
  if (!Platform.isLinux) {
    await start();
    return;
  }
  for (var i = 1; i < Platform.numberOfProcessors; i++) {
    await Isolate.spawn((_) => start(), null);
  }
  await start();
}
