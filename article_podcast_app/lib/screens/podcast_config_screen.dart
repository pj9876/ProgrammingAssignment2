import 'package:flutter/material.dart';
import 'package:flutter_riverpod/flutter_riverpod.dart';
import '../providers/articles_provider.dart';
import '../providers/podcast_provider.dart';
import '../providers/settings_provider.dart';
import '../models/podcast_voice.dart';
import '../widgets/article_card.dart';
import 'settings_screen.dart';

class PodcastConfigScreen extends ConsumerStatefulWidget {
  const PodcastConfigScreen({super.key});

  @override
  ConsumerState<PodcastConfigScreen> createState() => _PodcastConfigScreenState();
}

class _PodcastConfigScreenState extends ConsumerState<PodcastConfigScreen> {
  PodcastVoice _selectedVoice = PodcastVoice.presets[1]; // NPR by default
  int _targetMinutes = 12;

  @override
  Widget build(BuildContext context) {
    final articles = ref.watch(articlesProvider);
    final selected = articles.where((a) => a.isSelected).toList();
    final generation = ref.watch(generationProvider);
    final settings = ref.watch(settingsProvider);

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
          'Configure Podcast',
          style: TextStyle(color: Colors.white, fontWeight: FontWeight.bold),
        ),
      ),
      body: SingleChildScrollView(
        padding: const EdgeInsets.all(16),
        child: Column(
          crossAxisAlignment: CrossAxisAlignment.start,
          children: [
            _SectionLabel(
              icon: Icons.article_outlined,
              label: '${selected.length} Article${selected.length == 1 ? '' : 's'} selected',
            ),
            const SizedBox(height: 8),
            ...selected.map((a) => ArticleCard(article: a, compact: true)),
            const SizedBox(height: 24),

            // Voice selector
            const _SectionLabel(icon: Icons.record_voice_over_outlined, label: 'Choose your host'),
            const SizedBox(height: 12),
            _VoiceSelector(
              selected: _selectedVoice,
              onSelect: (v) => setState(() => _selectedVoice = v),
            ),
            const SizedBox(height: 24),

            // Length slider
            _SectionLabel(
              icon: Icons.timer_outlined,
              label: 'Podcast length: $_targetMinutes minutes',
            ),
            const SizedBox(height: 8),
            _LengthSlider(
              value: _targetMinutes,
              onChanged: (v) => setState(() => _targetMinutes = v),
            ),
            const SizedBox(height: 8),
            const Row(
              mainAxisAlignment: MainAxisAlignment.spaceBetween,
              children: [
                Text('5 min', style: TextStyle(color: Colors.white38, fontSize: 12)),
                Text('Quick read', style: TextStyle(color: Colors.white24, fontSize: 11)),
                Text('30 min', style: TextStyle(color: Colors.white38, fontSize: 12)),
              ],
            ),
            const SizedBox(height: 32),

            if (settings?.hasRequiredKeys == false)
              _ApiKeyWarning(
                onTap: () => Navigator.push(
                  context,
                  MaterialPageRoute(builder: (_) => const SettingsScreen()),
                ),
              ),

            if (generation.error != null)
              Container(
                padding: const EdgeInsets.all(12),
                decoration: BoxDecoration(
                  color: Colors.redAccent.withOpacity(0.15),
                  borderRadius: BorderRadius.circular(8),
                ),
                child: Text(
                  generation.error!,
                  style: const TextStyle(color: Colors.redAccent, fontSize: 13),
                ),
              ),

            const SizedBox(height: 16),
            SizedBox(
              width: double.infinity,
              height: 56,
              child: ElevatedButton(
                onPressed: (settings?.hasRequiredKeys == true && !generation.isGenerating)
                    ? () => _generate(context, selected)
                    : null,
                style: ElevatedButton.styleFrom(
                  backgroundColor: const Color(0xFF6C63FF),
                  disabledBackgroundColor: Colors.white12,
                  shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(14)),
                ),
                child: generation.isGenerating
                    ? Row(
                        mainAxisAlignment: MainAxisAlignment.center,
                        children: [
                          const SizedBox(
                            width: 20,
                            height: 20,
                            child: CircularProgressIndicator(color: Colors.white, strokeWidth: 2),
                          ),
                          const SizedBox(width: 12),
                          Text(
                            generation.stepLabel,
                            style: const TextStyle(color: Colors.white),
                          ),
                        ],
                      )
                    : const Text(
                        '🎙️  Generate Podcast',
                        style: TextStyle(
                          color: Colors.white,
                          fontSize: 17,
                          fontWeight: FontWeight.bold,
                        ),
                      ),
              ),
            ),
          ],
        ),
      ),
    );
  }

  Future<void> _generate(BuildContext context, articles) async {
    final podcast = await ref.read(generationProvider.notifier).generate(
          articles: articles,
          voice: _selectedVoice,
          targetMinutes: _targetMinutes,
        );

    if (!mounted) return;
    if (podcast != null && podcast.isReady) {
      Navigator.popUntil(context, (r) => r.isFirst);
    }
  }
}

class _SectionLabel extends StatelessWidget {
  final IconData icon;
  final String label;

  const _SectionLabel({required this.icon, required this.label});

  @override
  Widget build(BuildContext context) {
    return Row(
      children: [
        Icon(icon, color: const Color(0xFF6C63FF), size: 18),
        const SizedBox(width: 8),
        Text(
          label,
          style: const TextStyle(
            color: Colors.white,
            fontSize: 15,
            fontWeight: FontWeight.w600,
          ),
        ),
      ],
    );
  }
}

class _VoiceSelector extends StatelessWidget {
  final PodcastVoice selected;
  final ValueChanged<PodcastVoice> onSelect;

  const _VoiceSelector({required this.selected, required this.onSelect});

  @override
  Widget build(BuildContext context) {
    return Column(
      children: PodcastVoice.presets.map((voice) {
        final isSelected = voice.id == selected.id;
        return GestureDetector(
          onTap: () => onSelect(voice),
          child: AnimatedContainer(
            duration: const Duration(milliseconds: 200),
            margin: const EdgeInsets.only(bottom: 10),
            padding: const EdgeInsets.all(14),
            decoration: BoxDecoration(
              color: isSelected
                  ? const Color(0xFF6C63FF).withOpacity(0.2)
                  : Colors.white.withOpacity(0.05),
              borderRadius: BorderRadius.circular(12),
              border: Border.all(
                color: isSelected ? const Color(0xFF6C63FF) : Colors.transparent,
                width: 1.5,
              ),
            ),
            child: Row(
              children: [
                Text(voice.emoji, style: const TextStyle(fontSize: 28)),
                const SizedBox(width: 14),
                Expanded(
                  child: Column(
                    crossAxisAlignment: CrossAxisAlignment.start,
                    children: [
                      Text(
                        voice.name,
                        style: const TextStyle(
                          color: Colors.white,
                          fontWeight: FontWeight.w600,
                          fontSize: 15,
                        ),
                      ),
                      Text(
                        voice.style,
                        style: const TextStyle(color: Color(0xFF6C63FF), fontSize: 12),
                      ),
                      const SizedBox(height: 2),
                      Text(
                        voice.description,
                        style: const TextStyle(color: Colors.white54, fontSize: 12),
                      ),
                    ],
                  ),
                ),
                if (isSelected)
                  const Icon(Icons.check_circle, color: Color(0xFF6C63FF)),
              ],
            ),
          ),
        );
      }).toList(),
    );
  }
}

class _LengthSlider extends StatelessWidget {
  final int value;
  final ValueChanged<int> onChanged;

  const _LengthSlider({required this.value, required this.onChanged});

  @override
  Widget build(BuildContext context) {
    return SliderTheme(
      data: SliderTheme.of(context).copyWith(
        activeTrackColor: const Color(0xFF6C63FF),
        inactiveTrackColor: Colors.white12,
        thumbColor: const Color(0xFF6C63FF),
        overlayColor: const Color(0xFF6C63FF).withOpacity(0.2),
        valueIndicatorColor: const Color(0xFF6C63FF),
        showValueIndicator: ShowValueIndicator.always,
        valueIndicatorTextStyle: const TextStyle(color: Colors.white),
      ),
      child: Slider(
        value: value.toDouble(),
        min: 5,
        max: 30,
        divisions: 25,
        label: '$value min',
        onChanged: (v) => onChanged(v.round()),
      ),
    );
  }
}

class _ApiKeyWarning extends StatelessWidget {
  final VoidCallback onTap;

  const _ApiKeyWarning({required this.onTap});

  @override
  Widget build(BuildContext context) {
    return GestureDetector(
      onTap: onTap,
      child: Container(
        margin: const EdgeInsets.only(bottom: 16),
        padding: const EdgeInsets.all(12),
        decoration: BoxDecoration(
          color: Colors.orange.withOpacity(0.1),
          borderRadius: BorderRadius.circular(8),
          border: Border.all(color: Colors.orange.withOpacity(0.3)),
        ),
        child: const Row(
          children: [
            Icon(Icons.warning_amber_rounded, color: Colors.orange, size: 20),
            SizedBox(width: 8),
            Expanded(
              child: Text(
                'API keys required. Tap to open Settings.',
                style: TextStyle(color: Colors.orange, fontSize: 13),
              ),
            ),
            Icon(Icons.arrow_forward_ios, color: Colors.orange, size: 14),
          ],
        ),
      ),
    );
  }
}
