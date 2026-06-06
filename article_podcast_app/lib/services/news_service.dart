import 'package:dio/dio.dart';
import 'package:uuid/uuid.dart';
import '../models/article.dart';

class NewsService {
  static const _baseUrl = 'https://newsapi.org/v2';
  static const _uuid = Uuid();

  final Dio _dio;

  NewsService() : _dio = Dio(BaseOptions(baseUrl: _baseUrl));

  Future<List<Article>> fetchTopHeadlines({
    required String apiKey,
    String? category,
    String? country = 'us',
    int pageSize = 20,
  }) async {
    final response = await _dio.get(
      '/top-headlines',
      queryParameters: {
        'apiKey': apiKey,
        if (category != null && category != 'all') 'category': category,
        'country': country,
        'pageSize': pageSize,
      },
    );

    final articles = (response.data['articles'] as List)
        .where((a) => a['content'] != null && a['title'] != null)
        .map((a) => _mapToArticle(a))
        .toList();

    return articles;
  }

  Future<List<Article>> searchNews({
    required String apiKey,
    required String query,
    int pageSize = 20,
  }) async {
    final response = await _dio.get(
      '/everything',
      queryParameters: {
        'apiKey': apiKey,
        'q': query,
        'pageSize': pageSize,
        'sortBy': 'relevancy',
        'language': 'en',
      },
    );

    return (response.data['articles'] as List)
        .where((a) => a['content'] != null && a['title'] != null)
        .map((a) => _mapToArticle(a))
        .toList();
  }

  Article _mapToArticle(Map<String, dynamic> data) => Article(
        id: _uuid.v4(),
        title: data['title'] as String? ?? 'Untitled',
        url: data['url'] as String? ?? '',
        content: _cleanContent(data['content'] as String? ?? ''),
        description: data['description'] as String?,
        imageUrl: data['urlToImage'] as String?,
        source: (data['source'] as Map?)?['name'] as String?,
        publishedAt: data['publishedAt'] != null
            ? DateTime.tryParse(data['publishedAt'] as String)
            : null,
      );

  // NewsAPI truncates content at 200 chars — we note this limitation
  String _cleanContent(String content) {
    // Strip NewsAPI's truncation marker
    return content.replaceAll(RegExp(r'\[\+\d+ chars\]'), '').trim();
  }
}

const newsCategories = [
  ('all', 'All News', '🌐'),
  ('business', 'Business', '💼'),
  ('technology', 'Technology', '💻'),
  ('science', 'Science', '🔬'),
  ('health', 'Health', '🏥'),
  ('sports', 'Sports', '⚽'),
  ('entertainment', 'Entertainment', '🎬'),
  ('general', 'General', '📰'),
];
