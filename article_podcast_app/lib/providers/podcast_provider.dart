import 'package:flutter_riverpod/flutter_riverpod.dart';
import '../models/podcast.dart';
import '../models/podcast_voice.dart';
import '../models/article.dart';
import '../services/podcast_generator_service.dart';
import '../services/elevenlabs_service.dart';
import 'settings_provider.dart';

// --- Podcast list ---

class PodcastListNotifier extends Notifier<List<Podcast>> {
  @override
  List<Podcast> build() => [];

  void add(Podcast podcast) {
    state = [podcast, ...state];
  }

  void update(Podcast podcast) {
    state = state.map((p) => p.id == podcast.id ? podcast : p).toList();
  }

  void remove(String id) {
    state = state.where((p) => p.id != id).toList();
  }
}

final podcastListProvider = NotifierProvider<PodcastListNotifier, List<Podcast>>(
  PodcastListNotifier.new,
);

// --- Generation state ---

class GenerationState {
  final bool isGenerating;
  final double progress;
  final String stepLabel;
  final String? error;

  const GenerationState({
    this.isGenerating = false,
    this.progress = 0,
    this.stepLabel = '',
    this.error,
  });

  GenerationState copyWith({
    bool? isGenerating,
    double? progress,
    String? stepLabel,
    String? error,
  }) =>
      GenerationState(
        isGenerating: isGenerating ?? this.isGenerating,
        progress: progress ?? this.progress,
        stepLabel: stepLabel ?? this.stepLabel,
        error: error ?? this.error,
      );
}

class GenerationNotifier extends Notifier<GenerationState> {
  @override
  GenerationState build() => const GenerationState();

  Future<Podcast?> generate({
    required List<Article> articles,
    required PodcastVoice voice,
    required int targetMinutes,
  }) async {
    final settings = ref.read(settingsProvider);
    if (settings == null) return null;

    final generator = PodcastGeneratorService(settings);
    final podcastListNotifier = ref.read(podcastListProvider.notifier);

    // Create a placeholder podcast
    final podcastId = DateTime.now().millisecondsSinceEpoch.toString();
    var podcast = Podcast(
      id: podcastId,
      title: 'Generating...',
      articles: articles,
      voice: voice,
      targetMinutes: targetMinutes,
      createdAt: DateTime.now(),
      status: PodcastStatus.generating,
    );
    podcastListNotifier.add(podcast);

    state = const GenerationState(
      isGenerating: true,
      progress: 0,
      stepLabel: 'Starting...',
    );

    try {
      await for (final event in generator.generate(
        articles: articles,
        voice: voice,
        targetMinutes: targetMinutes,
      )) {
        state = GenerationState(
          isGenerating: event.step != GenerationStep.done,
          progress: event.progress,
          stepLabel: event.stepLabel,
        );

        if (event.title != null) {
          podcast = podcast.copyWith(title: event.title);
        }
        if (event.script != null) {
          podcast = podcast.copyWith(script: event.script);
        }
        if (event.audioPath != null) {
          podcast = podcast.copyWith(
            audioPath: event.audioPath,
            status: PodcastStatus.ready,
          );
        }
        podcastListNotifier.update(podcast);
      }

      return podcast;
    } catch (e) {
      state = GenerationState(
        isGenerating: false,
        progress: 0,
        error: e.toString(),
      );
      podcast = podcast.copyWith(
        status: PodcastStatus.error,
        errorMessage: e.toString(),
      );
      podcastListNotifier.update(podcast);
      return null;
    }
  }

  void clearError() {
    state = const GenerationState();
  }
}

final generationProvider = NotifierProvider<GenerationNotifier, GenerationState>(
  GenerationNotifier.new,
);

// --- Audio player ---

final elevenLabsServiceProvider = Provider((ref) => ElevenLabsService());
