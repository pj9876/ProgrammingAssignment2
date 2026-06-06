import 'package:flutter/material.dart';
import '../models/podcast.dart';
import 'package:intl/intl.dart';

class PodcastCard extends StatelessWidget {
  final Podcast podcast;
  final VoidCallback? onTap;

  const PodcastCard({super.key, required this.podcast, this.onTap});

  @override
  Widget build(BuildContext context) {
    return GestureDetector(
      onTap: onTap,
      child: Container(
        margin: const EdgeInsets.only(bottom: 12),
        padding: const EdgeInsets.all(16),
        decoration: BoxDecoration(
          color: Colors.white.withOpacity(0.05),
          borderRadius: BorderRadius.circular(16),
          border: podcast.isReady
              ? Border.all(color: Colors.white10)
              : Border.all(color: Colors.transparent),
        ),
        child: Row(
          children: [
            // Icon
            Container(
              width: 56,
              height: 56,
              decoration: BoxDecoration(
                borderRadius: BorderRadius.circular(12),
                gradient: LinearGradient(
                  begin: Alignment.topLeft,
                  end: Alignment.bottomRight,
                  colors: [
                    const Color(0xFF6C63FF),
                    const Color(0xFF6C63FF).withOpacity(0.4),
                  ],
                ),
              ),
              child: Center(
                child: Text(
                  podcast.voice.emoji,
                  style: const TextStyle(fontSize: 26),
                ),
              ),
            ),
            const SizedBox(width: 14),
            Expanded(
              child: Column(
                crossAxisAlignment: CrossAxisAlignment.start,
                children: [
                  Text(
                    podcast.title,
                    maxLines: 2,
                    overflow: TextOverflow.ellipsis,
                    style: TextStyle(
                      color: podcast.hasError ? Colors.white38 : Colors.white,
                      fontWeight: FontWeight.w600,
                      fontSize: 15,
                    ),
                  ),
                  const SizedBox(height: 4),
                  Row(
                    children: [
                      Text(
                        podcast.voice.name,
                        style: const TextStyle(color: Color(0xFF6C63FF), fontSize: 12),
                      ),
                      const Text(' · ', style: TextStyle(color: Colors.white24, fontSize: 12)),
                      Text(
                        '${podcast.targetMinutes} min',
                        style: const TextStyle(color: Colors.white38, fontSize: 12),
                      ),
                      const Text(' · ', style: TextStyle(color: Colors.white24, fontSize: 12)),
                      Text(
                        '${podcast.articles.length} articles',
                        style: const TextStyle(color: Colors.white38, fontSize: 12),
                      ),
                    ],
                  ),
                  const SizedBox(height: 4),
                  _StatusBadge(podcast: podcast),
                ],
              ),
            ),
            const SizedBox(width: 8),
            if (podcast.isReady)
              const Icon(Icons.play_circle_filled, color: Color(0xFF6C63FF), size: 32)
            else if (podcast.isGenerating)
              const SizedBox(
                width: 24,
                height: 24,
                child: CircularProgressIndicator(
                  strokeWidth: 2,
                  color: Color(0xFF6C63FF),
                ),
              )
            else if (podcast.hasError)
              const Icon(Icons.error_outline, color: Colors.redAccent, size: 28),
          ],
        ),
      ),
    );
  }
}

class _StatusBadge extends StatelessWidget {
  final Podcast podcast;

  const _StatusBadge({required this.podcast});

  @override
  Widget build(BuildContext context) {
    if (podcast.isReady) {
      return Text(
        DateFormat('MMM d, h:mm a').format(podcast.createdAt),
        style: const TextStyle(color: Colors.white38, fontSize: 11),
      );
    }
    if (podcast.isGenerating) {
      return const Text(
        'Generating...',
        style: TextStyle(color: Color(0xFF6C63FF), fontSize: 12),
      );
    }
    if (podcast.hasError) {
      return const Text(
        'Generation failed',
        style: TextStyle(color: Colors.redAccent, fontSize: 12),
      );
    }
    return const SizedBox.shrink();
  }
}
