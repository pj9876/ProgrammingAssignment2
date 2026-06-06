import 'package:dio/dio.dart';
import '../models/article.dart';
import '../models/podcast_voice.dart';

class AiService {
  static const _anthropicUrl = 'https://api.anthropic.com/v1/messages';
  // Claude Haiku 3.5 — best cost/quality for summarization
  static const _model = 'claude-haiku-4-5-20251001';

  final Dio _dio;

  AiService() : _dio = Dio();

  Future<String> generatePodcastScript({
    required String apiKey,
    required List<Article> articles,
    required PodcastVoice voice,
    required int targetMinutes,
  }) async {
    final wordCount = targetMinutes * 140; // ~140 wpm for podcast pacing
    final articleSummaries = articles
        .map((a) => '### ${a.title}\nSource: ${a.source ?? a.url}\n\n${_truncate(a.content, 3000)}')
        .join('\n\n---\n\n');

    final systemPrompt = _buildSystemPrompt(voice);
    final userPrompt = '''
Create a ${targetMinutes}-minute podcast script (~$wordCount words) based on these articles.

ARTICLES:
$articleSummaries

REQUIREMENTS:
- Write as natural spoken word — contractions, pauses, personality
- Include a compelling intro that hooks the listener
- Cover each article with the most interesting angle, not just a summary
- Add your own commentary and connections between stories
- End with a memorable sign-off
- Target exactly $wordCount words for $targetMinutes minutes of audio
- Do NOT include stage directions, [PAUSE], or formatting markers — only the spoken words
- Write the full script in one continuous block
''';

    final response = await _dio.post(
      _anthropicUrl,
      options: Options(headers: {
        'x-api-key': apiKey,
        'anthropic-version': '2023-06-01',
        'content-type': 'application/json',
      }),
      data: {
        'model': _model,
        'max_tokens': 8192,
        'system': systemPrompt,
        'messages': [
          {'role': 'user', 'content': userPrompt}
        ],
      },
    );

    final content = response.data['content'] as List;
    return content.first['text'] as String;
  }

  Future<String> generatePodcastTitle({
    required String apiKey,
    required List<Article> articles,
  }) async {
    final titles = articles.map((a) => '- ${a.title}').join('\n');

    final response = await _dio.post(
      _anthropicUrl,
      options: Options(headers: {
        'x-api-key': apiKey,
        'anthropic-version': '2023-06-01',
        'content-type': 'application/json',
      }),
      data: {
        'model': _model,
        'max_tokens': 100,
        'messages': [
          {
            'role': 'user',
            'content':
                'Create a short, catchy podcast episode title (max 8 words) that captures the theme of these articles:\n$titles\n\nRespond with ONLY the title, nothing else.'
          }
        ],
      },
    );

    final content = response.data['content'] as List;
    return (content.first['text'] as String).trim().replaceAll('"', '');
  }

  String _buildSystemPrompt(PodcastVoice voice) {
    final styles = {
      'rogan': '''You are a podcast host with the style of Joe Rogan — deeply curious,
conversational, and willing to explore any angle. You're talking with genuine enthusiasm.
You say things like "it's fascinating to me that..." and "what I find wild is...".
You make complex topics feel like conversations with a friend over coffee.''',
      'npr': '''You are an NPR-style radio host — authoritative, calm, and precise.
Your delivery is measured and professional. You provide context and nuance.
You treat the listener as intelligent. You balance gravitas with accessibility.''',
      'storyteller': '''You are a narrative podcast host in the style of This American Life —
every story has an emotional core. You find the human angle in every story.
You use vivid detail and build toward a revelation. You make the listener feel something.''',
      'tech': '''You are a fast-paced tech podcast host like the hosts of Acquired or All-In —
analytical, data-driven, and energetic. You love breaking down implications and second-order effects.
You're not afraid to have opinions and make predictions.''',
      'daily': '''You are a crisp daily news podcast host like The Daily's Michael Barbaro —
efficient, focused, and conversational but substantive. You give listeners exactly what they
need in minimal time. Clean transitions, clear explanations.''',
    };

    return styles[voice.id] ??
        'You are an engaging podcast host who makes any topic compelling to listen to.';
  }

  String _truncate(String text, int maxChars) {
    if (text.length <= maxChars) return text;
    return '${text.substring(0, maxChars)}...';
  }
}
