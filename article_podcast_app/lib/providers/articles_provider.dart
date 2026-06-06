import 'package:flutter_riverpod/flutter_riverpod.dart';
import '../models/article.dart';
import '../services/article_scraper_service.dart';
import '../services/news_service.dart';
import 'settings_provider.dart';

// --- Staging area: articles the user has added/selected ---

class ArticlesNotifier extends Notifier<List<Article>> {
  @override
  List<Article> build() => [];

  void add(Article article) {
    if (state.any((a) => a.url == article.url)) return;
    state = [...state, article];
  }

  void remove(String id) {
    state = state.where((a) => a.id != id).toList();
  }

  void toggleSelected(String id) {
    state = state.map((a) => a.id == id ? a.copyWith(isSelected: !a.isSelected) : a).toList();
  }

  void selectAll() {
    state = state.map((a) => a.copyWith(isSelected: true)).toList();
  }

  void clearAll() {
    state = [];
  }

  List<Article> get selectedArticles => state.where((a) => a.isSelected).toList();
}

final articlesProvider = NotifierProvider<ArticlesNotifier, List<Article>>(
  ArticlesNotifier.new,
);

// --- URL scraping ---

final urlScraperProvider = Provider((ref) => ArticleScraperService());

final scrapeUrlProvider = FutureProvider.family<Article, String>((ref, url) async {
  final scraper = ref.read(urlScraperProvider);
  return scraper.scrapeUrl(url);
});

// --- News browsing ---

final newsServiceProvider = Provider((ref) => NewsService());

final selectedNewsCategoryProvider = StateProvider<String>((ref) => 'all');
final newsSearchQueryProvider = StateProvider<String>((ref) => '');

final newsHeadlinesProvider = FutureProvider.autoDispose<List<Article>>((ref) async {
  final settings = ref.watch(settingsProvider);
  if (settings == null || settings.newsApiKey.isEmpty) return [];

  final newsService = ref.watch(newsServiceProvider);
  final category = ref.watch(selectedNewsCategoryProvider);
  final query = ref.watch(newsSearchQueryProvider);

  if (query.isNotEmpty) {
    return newsService.searchNews(apiKey: settings.newsApiKey, query: query);
  }

  return newsService.fetchTopHeadlines(
    apiKey: settings.newsApiKey,
    category: category == 'all' ? null : category,
  );
});
