import 'package:shared_preferences/shared_preferences.dart';

class SettingsService {
  static const _keyElevenLabs = 'api_key_elevenlabs';
  static const _keyNewsApi = 'api_key_newsapi';
  static const _keyAnthropic = 'api_key_anthropic';
  static const _keyDefaultLength = 'default_podcast_length';

  final SharedPreferences _prefs;

  SettingsService(this._prefs);

  static Future<SettingsService> create() async {
    final prefs = await SharedPreferences.getInstance();
    return SettingsService(prefs);
  }

  String get elevenLabsKey => _prefs.getString(_keyElevenLabs) ?? '';
  String get newsApiKey => _prefs.getString(_keyNewsApi) ?? '';
  String get anthropicKey => _prefs.getString(_keyAnthropic) ?? '';
  int get defaultPodcastLength => _prefs.getInt(_keyDefaultLength) ?? 12;

  Future<void> setElevenLabsKey(String key) =>
      _prefs.setString(_keyElevenLabs, key);
  Future<void> setNewsApiKey(String key) =>
      _prefs.setString(_keyNewsApi, key);
  Future<void> setAnthropicKey(String key) =>
      _prefs.setString(_keyAnthropic, key);
  Future<void> setDefaultPodcastLength(int minutes) =>
      _prefs.setInt(_keyDefaultLength, minutes);

  bool get hasRequiredKeys =>
      elevenLabsKey.isNotEmpty && anthropicKey.isNotEmpty;
}
