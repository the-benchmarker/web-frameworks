import 'package:dox_app/config.dart';
import 'package:dox_core/dox_core.dart';

Future<void> main() async {
  Dox().initialize(appConfig);
  await Dox().startServer();
}
