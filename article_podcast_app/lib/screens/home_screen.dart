import 'package:flutter/material.dart';
import 'package:flutter_riverpod/flutter_riverpod.dart';
import '../providers/podcast_provider.dart';
import '../models/podcast.dart';
import 'add_articles_screen.dart';
import 'podcast_player_screen.dart';
import 'settings_screen.dart';
import '../widgets/podcast_card.dart';

class HomeScreen extends ConsumerWidget {
  const HomeScreen({super.key});

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    final podcasts = ref.watch(podcastListProvider);
    final generation = ref.watch(generationProvider);

    return Scaffold(
      backgroundColor: const Color(0xFF0F0F1A),
      appBar: AppBar(
        backgroundColor: Colors.transparent,
        elevation: 0,
        title: const Text(
          'ArticleCast',
          style: TextStyle(
            color: Colors.white,
            fontSize: 24,
            fontWeight: FontWeight.bold,
          ),
        ),
        actions: [
          IconButton(
            icon: const Icon(Icons.settings_outlined, color: Colors.white70),
            onPressed: () => Navigator.push(
              context,
              MaterialPageRoute(builder: (_) => const SettingsScreen()),
            ),
          ),
        ],
      ),
      body: Column(
        crossAxisAlignment: CrossAxisAlignment.start,
        children: [
          if (generation.isGenerating) _GenerationBanner(generation: generation),
          Expanded(
            child: podcasts.isEmpty
                ? _EmptyState(onCreateTap: () => _createPodcast(context))
                : ListView.builder(
                    padding: const EdgeInsets.all(16),
                    itemCount: podcasts.length,
                    itemBuilder: (ctx, i) => PodcastCard(
                      podcast: podcasts[i],
                      onTap: podcasts[i].isReady
                          ? () => Navigator.push(
                                context,
                                MaterialPageRoute(
                                  builder: (_) => PodcastPlayerScreen(podcast: podcasts[i]),
                                ),
                              )
                          : null,
                    ),
                  ),
          ),
        ],
      ),
      floatingActionButton: FloatingActionButton.extended(
        onPressed: generation.isGenerating ? null : () => _createPodcast(context),
        backgroundColor: const Color(0xFF6C63FF),
        icon: const Icon(Icons.add, color: Colors.white),
        label: const Text('New Podcast', style: TextStyle(color: Colors.white)),
      ),
    );
  }

  void _createPodcast(BuildContext context) {
    Navigator.push(
      context,
      MaterialPageRoute(builder: (_) => const AddArticlesScreen()),
    );
  }
}

class _GenerationBanner extends StatelessWidget {
  final GenerationState generation;

  const _GenerationBanner({required this.generation});

  @override
  Widget build(BuildContext context) {
    return Container(
      margin: const EdgeInsets.all(16),
      padding: const EdgeInsets.all(16),
      decoration: BoxDecoration(
        color: const Color(0xFF6C63FF).withOpacity(0.15),
        borderRadius: BorderRadius.circular(12),
        border: Border.all(color: const Color(0xFF6C63FF).withOpacity(0.3)),
      ),
      child: Column(
        crossAxisAlignment: CrossAxisAlignment.start,
        children: [
          Row(
            children: [
              const SizedBox(
                width: 16,
                height: 16,
                child: CircularProgressIndicator(
                  strokeWidth: 2,
                  color: Color(0xFF6C63FF),
                ),
              ),
              const SizedBox(width: 12),
              Text(
                generation.stepLabel,
                style: const TextStyle(color: Colors.white, fontSize: 14),
              ),
            ],
          ),
          const SizedBox(height: 8),
          LinearProgressIndicator(
            value: generation.progress,
            backgroundColor: Colors.white12,
            color: const Color(0xFF6C63FF),
            borderRadius: BorderRadius.circular(4),
          ),
        ],
      ),
    );
  }
}

class _EmptyState extends StatelessWidget {
  final VoidCallback onCreateTap;

  const _EmptyState({required this.onCreateTap});

  @override
  Widget build(BuildContext context) {
    return Center(
      child: Column(
        mainAxisAlignment: MainAxisAlignment.center,
        children: [
          const Text('🎙️', style: TextStyle(fontSize: 64)),
          const SizedBox(height: 16),
          const Text(
            'No podcasts yet',
            style: TextStyle(
              color: Colors.white,
              fontSize: 22,
              fontWeight: FontWeight.bold,
            ),
          ),
          const SizedBox(height: 8),
          const Text(
            'Add articles and turn them\ninto a podcast in minutes',
            textAlign: TextAlign.center,
            style: TextStyle(color: Colors.white54, fontSize: 15),
          ),
          const SizedBox(height: 32),
          ElevatedButton.icon(
            onPressed: onCreateTap,
            icon: const Icon(Icons.add),
            label: const Text('Create Your First Podcast'),
            style: ElevatedButton.styleFrom(
              backgroundColor: const Color(0xFF6C63FF),
              foregroundColor: Colors.white,
              padding: const EdgeInsets.symmetric(horizontal: 24, vertical: 14),
              shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(30)),
            ),
          ),
        ],
      ),
    );
  }
}
