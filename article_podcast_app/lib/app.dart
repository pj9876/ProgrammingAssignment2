import 'package:flutter/material.dart';
import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'screens/home_screen.dart';
import 'screens/settings_screen.dart';
import 'providers/settings_provider.dart';

class ArticlePodcastApp extends ConsumerWidget {
  const ArticlePodcastApp({super.key});

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    final settingsAsync = ref.watch(settingsServiceProvider);

    return MaterialApp(
      title: 'ArticleCast',
      debugShowCheckedModeBanner: false,
      theme: ThemeData(
        brightness: Brightness.dark,
        scaffoldBackgroundColor: const Color(0xFF0F0F1A),
        colorScheme: ColorScheme.dark(
          primary: const Color(0xFF6C63FF),
          surface: const Color(0xFF1A1A2E),
        ),
        useMaterial3: true,
      ),
      home: settingsAsync.when(
        loading: () => const Scaffold(
          body: Center(child: CircularProgressIndicator(color: Color(0xFF6C63FF))),
        ),
        error: (e, _) => Scaffold(
          body: Center(child: Text('Error: $e', style: const TextStyle(color: Colors.redAccent))),
        ),
        data: (settings) => settings.hasRequiredKeys
            ? const HomeScreen()
            : const _OnboardingGate(),
      ),
    );
  }
}

class _OnboardingGate extends ConsumerWidget {
  const _OnboardingGate();

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    return Scaffold(
      backgroundColor: const Color(0xFF0F0F1A),
      body: SafeArea(
        child: Padding(
          padding: const EdgeInsets.all(32),
          child: Column(
            mainAxisAlignment: MainAxisAlignment.center,
            crossAxisAlignment: CrossAxisAlignment.start,
            children: [
              const Text('🎙️', style: TextStyle(fontSize: 72)),
              const SizedBox(height: 24),
              const Text(
                'ArticleCast',
                style: TextStyle(
                  color: Colors.white,
                  fontSize: 36,
                  fontWeight: FontWeight.bold,
                ),
              ),
              const SizedBox(height: 8),
              const Text(
                'Turn articles into podcasts\nwith AI-powered voices',
                style: TextStyle(color: Colors.white54, fontSize: 18, height: 1.4),
              ),
              const SizedBox(height: 40),
              _FeatureLine(icon: '📰', text: 'Paste URLs or browse live news'),
              const SizedBox(height: 12),
              _FeatureLine(icon: '🤖', text: 'AI writes a natural podcast script'),
              const SizedBox(height: 12),
              _FeatureLine(icon: '🎙️', text: 'Famous podcaster-style AI voices'),
              const SizedBox(height: 12),
              _FeatureLine(icon: '⏱️', text: 'Choose length: 5 to 30 minutes'),
              const SizedBox(height: 48),
              SizedBox(
                width: double.infinity,
                height: 56,
                child: ElevatedButton(
                  onPressed: () => Navigator.push(
                    context,
                    MaterialPageRoute(builder: (_) => const SettingsScreen()),
                  ),
                  style: ElevatedButton.styleFrom(
                    backgroundColor: const Color(0xFF6C63FF),
                    shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(14)),
                  ),
                  child: const Text(
                    'Get Started — Add API Keys',
                    style: TextStyle(color: Colors.white, fontSize: 17, fontWeight: FontWeight.bold),
                  ),
                ),
              ),
              const SizedBox(height: 12),
              const Center(
                child: Text(
                  'Free to use — you pay only your API usage',
                  style: TextStyle(color: Colors.white38, fontSize: 12),
                ),
              ),
            ],
          ),
        ),
      ),
    );
  }
}

class _FeatureLine extends StatelessWidget {
  final String icon;
  final String text;

  const _FeatureLine({required this.icon, required this.text});

  @override
  Widget build(BuildContext context) {
    return Row(
      children: [
        Text(icon, style: const TextStyle(fontSize: 22)),
        const SizedBox(width: 12),
        Text(text, style: const TextStyle(color: Colors.white70, fontSize: 15)),
      ],
    );
  }
}
