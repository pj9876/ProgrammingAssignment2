import 'dart:io';
import 'package:dio/dio.dart';
import 'package:path_provider/path_provider.dart';

class ElevenLabsService {
  static const _baseUrl = 'https://api.elevenlabs.io/v1';

  final Dio _dio;

  ElevenLabsService() : _dio = Dio(BaseOptions(baseUrl: _baseUrl));

  Future<String> generateAudio({
    required String apiKey,
    required String text,
    required String voiceId,
    required String podcastId,
    void Function(double progress)? onProgress,
  }) async {
    final outputDir = await getApplicationDocumentsDirectory();
    final outputPath = '${outputDir.path}/podcasts/$podcastId.mp3';

    await Directory('${outputDir.path}/podcasts').create(recursive: true);

    // ElevenLabs supports up to ~5000 chars per request; chunk if needed
    final chunks = _chunkText(text);
    final audioChunks = <List<int>>[];

    for (var i = 0; i < chunks.length; i++) {
      onProgress?.call((i / chunks.length) * 0.9);

      final response = await _dio.post(
        '/text-to-speech/$voiceId',
        options: Options(
          headers: {
            'xi-api-key': apiKey,
            'Content-Type': 'application/json',
          },
          responseType: ResponseType.bytes,
        ),
        data: {
          'text': chunks[i],
          'model_id': 'eleven_turbo_v2_5',
          'voice_settings': {
            'stability': 0.5,
            'similarity_boost': 0.75,
            'style': 0.3,
            'use_speaker_boost': true,
          },
        },
      );

      audioChunks.add(response.data as List<int>);
    }

    // Concatenate all audio chunks
    final file = File(outputPath);
    final sink = file.openWrite();
    for (final chunk in audioChunks) {
      sink.add(chunk);
    }
    await sink.close();

    onProgress?.call(1.0);
    return outputPath;
  }

  Future<List<Map<String, dynamic>>> getAvailableVoices(String apiKey) async {
    final response = await _dio.get(
      '/voices',
      options: Options(headers: {'xi-api-key': apiKey}),
    );
    return List<Map<String, dynamic>>.from(response.data['voices'] as List);
  }

  List<String> _chunkText(String text, {int maxChars = 4500}) {
    if (text.length <= maxChars) return [text];

    final chunks = <String>[];
    var remaining = text;

    while (remaining.isNotEmpty) {
      if (remaining.length <= maxChars) {
        chunks.add(remaining);
        break;
      }

      // Find a sentence boundary near the limit
      var splitAt = maxChars;
      for (var i = maxChars; i > maxChars - 500 && i > 0; i--) {
        if (remaining[i] == '.' || remaining[i] == '!' || remaining[i] == '?') {
          splitAt = i + 1;
          break;
        }
      }

      chunks.add(remaining.substring(0, splitAt).trim());
      remaining = remaining.substring(splitAt).trim();
    }

    return chunks;
  }
}
