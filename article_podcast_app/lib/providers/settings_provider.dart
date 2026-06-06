import 'package:flutter_riverpod/flutter_riverpod.dart';
import '../services/settings_service.dart';

final settingsServiceProvider = FutureProvider<SettingsService>((ref) async {
  return SettingsService.create();
});

final settingsProvider = Provider<SettingsService?>((ref) {
  return ref.watch(settingsServiceProvider).valueOrNull;
});
