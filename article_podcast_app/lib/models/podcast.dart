import 'article.dart';
import 'podcast_voice.dart';

enum PodcastStatus { pending, generating, ready, error }

class Podcast {
  final String id;
  final String title;
  final List<Article> articles;
  final PodcastVoice voice;
  final int targetMinutes;
  final String? script;
  final String? audioPath;
  final DateTime createdAt;
  final PodcastStatus status;
  final String? errorMessage;

  const Podcast({
    required this.id,
    required this.title,
    required this.articles,
    required this.voice,
    required this.targetMinutes,
    this.script,
    this.audioPath,
    required this.createdAt,
    this.status = PodcastStatus.pending,
    this.errorMessage,
  });

  Podcast copyWith({
    String? title,
    String? script,
    String? audioPath,
    PodcastStatus? status,
    String? errorMessage,
  }) =>
      Podcast(
        id: id,
        title: title ?? this.title,
        articles: articles,
        voice: voice,
        targetMinutes: targetMinutes,
        script: script ?? this.script,
        audioPath: audioPath ?? this.audioPath,
        createdAt: createdAt,
        status: status ?? this.status,
        errorMessage: errorMessage ?? this.errorMessage,
      );

  bool get isReady => status == PodcastStatus.ready && audioPath != null;
  bool get isGenerating => status == PodcastStatus.generating;
  bool get hasError => status == PodcastStatus.error;
}
