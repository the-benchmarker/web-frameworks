import 'dart:io';
import 'dart:isolate';

/// Start one worker per CPU. Each framework binds its own shared listener.
Future<void> runWorkers(Future<void> Function() start) async {
  for (var i = 1; i < Platform.numberOfProcessors; i++) {
    await Isolate.spawn((_) => start(), null);
  }
  await start();
}
