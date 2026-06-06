import 'package:flutter/material.dart';
import 'package:flutter_riverpod/flutter_riverpod.dart';
import '../providers/articles_provider.dart';
import '../providers/settings_provider.dart';
import '../models/article.dart';
import '../services/news_service.dart';
import '../widgets/article_card.dart';
import 'podcast_config_screen.dart';
import 'settings_screen.dart' as settings_lib;

class AddArticlesScreen extends ConsumerStatefulWidget {
  const AddArticlesScreen({super.key});

  @override
  ConsumerState<AddArticlesScreen> createState() => _AddArticlesScreenState();
}

class _AddArticlesScreenState extends ConsumerState<AddArticlesScreen>
    with SingleTickerProviderStateMixin {
  late final TabController _tabController;
  final _urlController = TextEditingController();
  bool _loadingUrl = false;
  String? _urlError;

  @override
  void initState() {
    super.initState();
    _tabController = TabController(length: 2, vsync: this);
    // Clear selection from previous session
    WidgetsBinding.instance.addPostFrameCallback((_) {
      ref.read(articlesProvider.notifier).clearAll();
    });
  }

  @override
  void dispose() {
    _tabController.dispose();
    _urlController.dispose();
    super.dispose();
  }

  @override
  Widget build(BuildContext context) {
    final articles = ref.watch(articlesProvider);
    final selectedCount = articles.where((a) => a.isSelected).length;

    return Scaffold(
      backgroundColor: const Color(0xFF0F0F1A),
      appBar: AppBar(
        backgroundColor: Colors.transparent,
        elevation: 0,
        leading: IconButton(
          icon: const Icon(Icons.arrow_back, color: Colors.white),
          onPressed: () => Navigator.pop(context),
        ),
        title: const Text(
          'Add Articles',
          style: TextStyle(color: Colors.white, fontWeight: FontWeight.bold),
        ),
        bottom: TabBar(
          controller: _tabController,
          indicatorColor: const Color(0xFF6C63FF),
          labelColor: const Color(0xFF6C63FF),
          unselectedLabelColor: Colors.white54,
          tabs: const [
            Tab(icon: Icon(Icons.link), text: 'Paste URL'),
            Tab(icon: Icon(Icons.newspaper), text: 'Browse News'),
          ],
        ),
      ),
      body: TabBarView(
        controller: _tabController,
        children: [
          _UrlTab(
            controller: _urlController,
            loading: _loadingUrl,
            error: _urlError,
            onFetch: _fetchUrl,
            articles: articles,
          ),
          _NewsTab(),
        ],
      ),
      bottomNavigationBar: selectedCount > 0
          ? _BottomBar(
              count: selectedCount,
              onNext: () => Navigator.push(
                context,
                MaterialPageRoute(builder: (_) => const PodcastConfigScreen()),
              ),
            )
          : null,
    );
  }

  Future<void> _fetchUrl() async {
    final url = _urlController.text.trim();
    if (url.isEmpty) return;

    setState(() {
      _loadingUrl = true;
      _urlError = null;
    });

    try {
      final scraper = ref.read(urlScraperProvider);
      final article = await scraper.scrapeUrl(url);
      ref.read(articlesProvider.notifier).add(article.copyWith(isSelected: true));
      _urlController.clear();
    } catch (e) {
      setState(() => _urlError = e.toString());
    } finally {
      setState(() => _loadingUrl = false);
    }
  }
}

class _UrlTab extends ConsumerWidget {
  final TextEditingController controller;
  final bool loading;
  final String? error;
  final VoidCallback onFetch;
  final List<Article> articles;

  const _UrlTab({
    required this.controller,
    required this.loading,
    required this.error,
    required this.onFetch,
    required this.articles,
  });

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    return Column(
      children: [
        Padding(
          padding: const EdgeInsets.all(16),
          child: Row(
            children: [
              Expanded(
                child: TextField(
                  controller: controller,
                  style: const TextStyle(color: Colors.white),
                  decoration: InputDecoration(
                    hintText: 'Paste article URL...',
                    hintStyle: const TextStyle(color: Colors.white38),
                    prefixIcon: const Icon(Icons.link, color: Colors.white38),
                    filled: true,
                    fillColor: Colors.white10,
                    border: OutlineInputBorder(
                      borderRadius: BorderRadius.circular(12),
                      borderSide: BorderSide.none,
                    ),
                    errorText: error,
                  ),
                  onSubmitted: (_) => onFetch(),
                ),
              ),
              const SizedBox(width: 8),
              SizedBox(
                height: 56,
                child: ElevatedButton(
                  onPressed: loading ? null : onFetch,
                  style: ElevatedButton.styleFrom(
                    backgroundColor: const Color(0xFF6C63FF),
                    shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(12)),
                  ),
                  child: loading
                      ? const SizedBox(
                          width: 20,
                          height: 20,
                          child: CircularProgressIndicator(
                            color: Colors.white,
                            strokeWidth: 2,
                          ),
                        )
                      : const Icon(Icons.add, color: Colors.white),
                ),
              ),
            ],
          ),
        ),
        if (articles.isEmpty)
          const Expanded(
            child: Center(
              child: Text(
                'Paste an article URL above\nto add it to your podcast',
                textAlign: TextAlign.center,
                style: TextStyle(color: Colors.white38, fontSize: 15),
              ),
            ),
          )
        else
          Expanded(
            child: ListView.builder(
              padding: const EdgeInsets.symmetric(horizontal: 16),
              itemCount: articles.length,
              itemBuilder: (ctx, i) => ArticleCard(
                article: articles[i],
                onToggle: () =>
                    ref.read(articlesProvider.notifier).toggleSelected(articles[i].id),
                onRemove: () =>
                    ref.read(articlesProvider.notifier).remove(articles[i].id),
              ),
            ),
          ),
      ],
    );
  }
}

class _NewsTab extends ConsumerStatefulWidget {
  @override
  ConsumerState<_NewsTab> createState() => _NewsTabState();
}

class _NewsTabState extends ConsumerState<_NewsTab> {
  final _searchController = TextEditingController();

  @override
  Widget build(BuildContext context) {
    final settings = ref.watch(settingsProvider);
    final hasNewsKey = settings?.newsApiKey.isNotEmpty ?? false;

    if (!hasNewsKey) {
      return Center(
        child: Padding(
          padding: const EdgeInsets.all(32),
          child: Column(
            mainAxisAlignment: MainAxisAlignment.center,
            children: [
              const Icon(Icons.key, color: Colors.white38, size: 48),
              const SizedBox(height: 16),
              const Text(
                'Add a NewsAPI key in Settings\nto browse news articles',
                textAlign: TextAlign.center,
                style: TextStyle(color: Colors.white54, fontSize: 15),
              ),
              const SizedBox(height: 16),
              TextButton(
                onPressed: () => Navigator.push(
                  context,
                  MaterialPageRoute(builder: (_) => const settings_lib.SettingsScreen()),
                ),
                child: const Text('Open Settings'),
              ),
            ],
          ),
        ),
      );
    }

    final selectedCategory = ref.watch(selectedNewsCategoryProvider);
    final headlines = ref.watch(newsHeadlinesProvider);

    return Column(
      children: [
        Padding(
          padding: const EdgeInsets.fromLTRB(16, 8, 16, 0),
          child: TextField(
            controller: _searchController,
            style: const TextStyle(color: Colors.white),
            decoration: InputDecoration(
              hintText: 'Search news...',
              hintStyle: const TextStyle(color: Colors.white38),
              prefixIcon: const Icon(Icons.search, color: Colors.white38),
              suffixIcon: _searchController.text.isNotEmpty
                  ? IconButton(
                      icon: const Icon(Icons.clear, color: Colors.white38),
                      onPressed: () {
                        _searchController.clear();
                        ref.read(newsSearchQueryProvider.notifier).state = '';
                      },
                    )
                  : null,
              filled: true,
              fillColor: Colors.white10,
              border: OutlineInputBorder(
                borderRadius: BorderRadius.circular(12),
                borderSide: BorderSide.none,
              ),
            ),
            onSubmitted: (q) =>
                ref.read(newsSearchQueryProvider.notifier).state = q,
            onChanged: (q) {
              if (q.isEmpty) ref.read(newsSearchQueryProvider.notifier).state = '';
            },
          ),
        ),
        const SizedBox(height: 8),
        SizedBox(
          height: 40,
          child: ListView(
            scrollDirection: Axis.horizontal,
            padding: const EdgeInsets.symmetric(horizontal: 16),
            children: newsCategories
                .map((cat) => Padding(
                      padding: const EdgeInsets.only(right: 8),
                      child: ChoiceChip(
                        label: Text('${cat.$3} ${cat.$2}'),
                        selected: selectedCategory == cat.$1,
                        onSelected: (_) {
                          ref.read(selectedNewsCategoryProvider.notifier).state = cat.$1;
                          ref.read(newsSearchQueryProvider.notifier).state = '';
                          _searchController.clear();
                        },
                        selectedColor: const Color(0xFF6C63FF),
                        backgroundColor: Colors.white10,
                        labelStyle: TextStyle(
                          color: selectedCategory == cat.$1 ? Colors.white : Colors.white54,
                          fontSize: 12,
                        ),
                      ),
                    ))
                .toList(),
          ),
        ),
        const SizedBox(height: 8),
        Expanded(
          child: headlines.when(
            loading: () => const Center(
              child: CircularProgressIndicator(color: Color(0xFF6C63FF)),
            ),
            error: (e, _) => Center(
              child: Text(
                'Failed to load news:\n$e',
                textAlign: TextAlign.center,
                style: const TextStyle(color: Colors.redAccent),
              ),
            ),
            data: (articles) {
              final staged = ref.watch(articlesProvider);
              final stagedUrls = staged.map((a) => a.url).toSet();

              return ListView.builder(
                padding: const EdgeInsets.symmetric(horizontal: 16),
                itemCount: articles.length,
                itemBuilder: (ctx, i) {
                  final article = articles[i];
                  final isAdded = stagedUrls.contains(article.url);
                  return ArticleCard(
                    article: article,
                    onToggle: isAdded
                        ? () {
                            final existing = staged.firstWhere((a) => a.url == article.url);
                            ref.read(articlesProvider.notifier).toggleSelected(existing.id);
                          }
                        : () {
                            ref.read(articlesProvider.notifier).add(
                                  article.copyWith(isSelected: true),
                                );
                          },
                    isAdded: isAdded,
                  );
                },
              );
            },
          ),
        ),
      ],
    );
  }
}

class _BottomBar extends StatelessWidget {
  final int count;
  final VoidCallback onNext;

  const _BottomBar({required this.count, required this.onNext});

  @override
  Widget build(BuildContext context) {
    return Container(
      padding: const EdgeInsets.fromLTRB(16, 12, 16, 24),
      decoration: BoxDecoration(
        color: const Color(0xFF1A1A2E),
        boxShadow: [BoxShadow(color: Colors.black38, blurRadius: 8, offset: Offset(0, -2))],
      ),
      child: SizedBox(
        width: double.infinity,
        height: 52,
        child: ElevatedButton(
          onPressed: onNext,
          style: ElevatedButton.styleFrom(
            backgroundColor: const Color(0xFF6C63FF),
            shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(12)),
          ),
          child: Text(
            'Continue with $count article${count == 1 ? '' : 's'} →',
            style: const TextStyle(color: Colors.white, fontSize: 16, fontWeight: FontWeight.bold),
          ),
        ),
      ),
    );
  }
}

