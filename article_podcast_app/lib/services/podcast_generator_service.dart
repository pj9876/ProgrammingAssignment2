import '../models/article.dart';
import '../models/podcast.dart';
import '../models/podcast_voice.dart';
import 'ai_service.dart';
import 'elevenlabs_service.dart';
import 'settings_service.dart';

class PodcastGeneratorService {
  final AiService _ai;
  final ElevenLabsService _tts;
  final SettingsService _settings;

  PodcastGeneratorService(this._settings)
      : _ai = AiService(),
        _tts = ElevenLabsService();

  Stream<PodcastGenerationEvent> generate({
    required List<Article> articles,
    required PodcastVoice voice,
    required int targetMinutes,
  }) async* {
    yield const PodcastGenerationEvent(step: GenerationStep.generatingTitle, progress: 0.05);

    final title = await _ai.generatePodcastTitle(
      apiKey: _settings.anthropicKey,
      articles: articles,
    );

    yield PodcastGenerationEvent(
      step: GenerationStep.writingScript,
      progress: 0.1,
      title: title,
    );

    final script = await _ai.generatePodcastScript(
      apiKey: _settings.anthropicKey,
      articles: articles,
      voice: voice,
      targetMinutes: targetMinutes,
    );

    yield PodcastGenerationEvent(
      step: GenerationStep.generatingAudio,
      progress: 0.4,
      title: title,
      script: script,
    );

    final podcastId = DateTime.now().millisecondsSinceEpoch.toString();
    double audioProgress = 0;

    final audioPath = await _tts.generateAudio(
      apiKey: _settings.elevenLabsKey,
      text: script,
      voiceId: voice.elevenLabsVoiceId,
      podcastId: podcastId,
      onProgress: (p) => audioProgress = p,
    );

    yield PodcastGenerationEvent(
      step: GenerationStep.done,
      progress: 1.0,
      title: title,
      script: script,
      audioPath: audioPath,
    );
  }
}

enum GenerationStep {
  generatingTitle,
  writingScript,
  generatingAudio,
  done,
}

class PodcastGenerationEvent {
  final GenerationStep step;
  final double progress;
  final String? title;
  final String? script;
  final String? audioPath;

  const PodcastGenerationEvent({
    required this.step,
    required this.progress,
    this.title,
    this.script,
    this.audioPath,
  });

  String get stepLabel {
    switch (step) {
      case GenerationStep.generatingTitle:
        return 'Crafting episode title...';
      case GenerationStep.writingScript:
        return 'Writing your podcast script...';
      case GenerationStep.generatingAudio:
        return 'Generating audio with AI voice...';
      case GenerationStep.done:
        return 'Your podcast is ready!';
    }
  }
}
