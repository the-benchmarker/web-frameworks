import 'package:dox_app/benchmark.controller.dart';
import 'package:dox_app/content_type.middleware.dart';
import 'package:dox_core/dox_core.dart';

class AppRouter extends Router {
  @override
  void register() {
    Route.get('/', (BenchmarkController c) => c.index);
    Route.get(
      '/user/{id}',
      (BenchmarkController c) => c.showUser,
    ).where('id', '[0-9]{8}');
    Route.post('/user', (BenchmarkController c) => c.createUser);
    Route.get('/serialization', (BenchmarkController c) => c.serialization);
    Route.post('/deserialization', <dynamic>[
      ContentTypeMiddleware.json(),
      (BenchmarkController c) => c.deserialization,
    ]).renderErrorsWith(ContentTypeMiddleware.renderNotJson);
    Route.post('/upload', <dynamic>[
      ContentTypeMiddleware.multipart(),
      (BenchmarkController c) => c.upload,
    ]);
  }
}
