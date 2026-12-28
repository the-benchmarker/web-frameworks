// GENERATED CODE - DO NOT MODIFY BY HAND
// Made by dox_builder. Run `dart run build_runner build`.
// ignore_for_file: type=lint

import 'package:dox_core/dox_core.dart';
import 'package:dox_app/benchmark.controller.dart' as i1;
import 'package:dox_app/benchmark.service.dart' as i2;
import 'package:dox_app/routes.dart' as i3;
import 'package:dox_app/upload.reader.dart' as i4;

/// Puts every class of the app into the container: the
/// `@Inject()` classes, routers, providers, model binders and the
/// JSON writers of the `@Serialize()` classes.
/// Use it in `AppConfig(container: registerContainer)`.
void registerContainer(IocContainer c) {
  c.singleton<i1.BenchmarkController>(
    (IocContainer c) => i1.BenchmarkController(
      c.get<i2.BenchmarkService>(),
      c.get<i4.UploadReader>(),
    ),
  );
  c.singleton<i2.BenchmarkService>((IocContainer c) => i2.BenchmarkService());
  c.router<i3.AppRouter>((IocContainer c) => i3.AppRouter());
  c.singleton<i4.UploadReader>((IocContainer c) => i4.UploadReader());
}
