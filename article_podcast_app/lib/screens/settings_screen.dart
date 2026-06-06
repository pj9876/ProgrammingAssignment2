import 'package:flutter/material.dart';
import 'package:flutter_riverpod/flutter_riverpod.dart';
import '../providers/settings_provider.dart';
import '../services/settings_service.dart';

class SettingsScreen extends ConsumerStatefulWidget {
  const SettingsScreen({super.key});

  @override
  ConsumerState<SettingsScreen> createState() => _SettingsScreenState();
}

class _SettingsScreenState extends ConsumerState<SettingsScreen> {
  final _anthropicController = TextEditingController();
  final _elevenLabsController = TextEditingController();
  final _newsApiController = TextEditingController();
  bool _obscureKeys = true;
  bool _saving = false;
  String? _saved;

  @override
  void initState() {
    super.initState();
    WidgetsBinding.instance.addPostFrameCallback((_) => _loadKeys());
  }

  void _loadKeys() {
    final settings = ref.read(settingsProvider);
    if (settings != null) {
      _anthropicController.text = settings.anthropicKey;
      _elevenLabsController.text = settings.elevenLabsKey;
      _newsApiController.text = settings.newsApiKey;
    }
  }

  @override
  void dispose() {
    _anthropicController.dispose();
    _elevenLabsController.dispose();
    _newsApiController.dispose();
    super.dispose();
  }

  @override
  Widget build(BuildContext context) {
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
          'Settings',
          style: TextStyle(color: Colors.white, fontWeight: FontWeight.bold),
        ),
        actions: [
          IconButton(
            icon: Icon(
              _obscureKeys ? Icons.visibility_off : Icons.visibility,
              color: Colors.white54,
            ),
            onPressed: () => setState(() => _obscureKeys = !_obscureKeys),
          ),
        ],
      ),
      body: SingleChildScrollView(
        padding: const EdgeInsets.all(20),
        child: Column(
          crossAxisAlignment: CrossAxisAlignment.start,
          children: [
            const _InfoBanner(),
            const SizedBox(height: 24),
            const _SectionHeader(label: 'Required'),
            const SizedBox(height: 12),
            _ApiKeyField(
              controller: _anthropicController,
              label: 'Anthropic API Key',
              hint: 'sk-ant-...',
              icon: '🤖',
              obscure: _obscureKeys,
              helpUrl: 'console.anthropic.com',
            ),
            const SizedBox(height: 12),
            _ApiKeyField(
              controller: _elevenLabsController,
              label: 'ElevenLabs API Key',
              hint: 'Your ElevenLabs key',
              icon: '🎙️',
              obscure: _obscureKeys,
              helpUrl: 'elevenlabs.io',
            ),
            const SizedBox(height: 24),
            const _SectionHeader(label: 'Optional (for Browse News tab)'),
            const SizedBox(height: 12),
            _ApiKeyField(
              controller: _newsApiController,
              label: 'NewsAPI Key',
              hint: 'Your NewsAPI.org key',
              icon: '📰',
              obscure: _obscureKeys,
              helpUrl: 'newsapi.org',
            ),
            const SizedBox(height: 32),
            if (_saved != null)
              Padding(
                padding: const EdgeInsets.only(bottom: 12),
                child: Text(
                  _saved!,
                  style: TextStyle(
                    color: _saved!.startsWith('✓') ? Colors.greenAccent : Colors.redAccent,
                    fontSize: 14,
                  ),
                ),
              ),
            SizedBox(
              width: double.infinity,
              height: 52,
              child: ElevatedButton(
                onPressed: _saving ? null : _save,
                style: ElevatedButton.styleFrom(
                  backgroundColor: const Color(0xFF6C63FF),
                  shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(12)),
                ),
                child: _saving
                    ? const CircularProgressIndicator(color: Colors.white, strokeWidth: 2)
                    : const Text(
                        'Save Settings',
                        style: TextStyle(color: Colors.white, fontSize: 16, fontWeight: FontWeight.bold),
                      ),
              ),
            ),
          ],
        ),
      ),
    );
  }

  Future<void> _save() async {
    setState(() {
      _saving = true;
      _saved = null;
    });

    try {
      final settings = ref.read(settingsProvider);
      if (settings != null) {
        await settings.setAnthropicKey(_anthropicController.text.trim());
        await settings.setElevenLabsKey(_elevenLabsController.text.trim());
        await settings.setNewsApiKey(_newsApiController.text.trim());
        ref.invalidate(settingsServiceProvider);
        setState(() => _saved = '✓ Settings saved');
      }
    } catch (e) {
      setState(() => _saved = 'Error: $e');
    } finally {
      setState(() => _saving = false);
    }
  }
}

class _InfoBanner extends StatelessWidget {
  const _InfoBanner();

  @override
  Widget build(BuildContext context) {
    return Container(
      padding: const EdgeInsets.all(14),
      decoration: BoxDecoration(
        color: const Color(0xFF6C63FF).withOpacity(0.1),
        borderRadius: BorderRadius.circular(12),
        border: Border.all(color: const Color(0xFF6C63FF).withOpacity(0.2)),
      ),
      child: const Column(
        crossAxisAlignment: CrossAxisAlignment.start,
        children: [
          Text(
            'API Keys are stored securely on your device only.',
            style: TextStyle(color: Colors.white, fontSize: 13, fontWeight: FontWeight.w500),
          ),
          SizedBox(height: 4),
          Text(
            'You need Anthropic (for AI script writing) and ElevenLabs (for voice generation). NewsAPI is optional — it enables browsing news by category.',
            style: TextStyle(color: Colors.white54, fontSize: 12),
          ),
        ],
      ),
    );
  }
}

class _SectionHeader extends StatelessWidget {
  final String label;

  const _SectionHeader({required this.label});

  @override
  Widget build(BuildContext context) {
    return Text(
      label.toUpperCase(),
      style: const TextStyle(
        color: Colors.white38,
        fontSize: 11,
        fontWeight: FontWeight.w600,
        letterSpacing: 1.2,
      ),
    );
  }
}

class _ApiKeyField extends StatelessWidget {
  final TextEditingController controller;
  final String label;
  final String hint;
  final String icon;
  final bool obscure;
  final String helpUrl;

  const _ApiKeyField({
    required this.controller,
    required this.label,
    required this.hint,
    required this.icon,
    required this.obscure,
    required this.helpUrl,
  });

  @override
  Widget build(BuildContext context) {
    return Column(
      crossAxisAlignment: CrossAxisAlignment.start,
      children: [
        Row(
          children: [
            Text(icon, style: const TextStyle(fontSize: 16)),
            const SizedBox(width: 6),
            Text(
              label,
              style: const TextStyle(color: Colors.white70, fontSize: 13, fontWeight: FontWeight.w500),
            ),
            const Spacer(),
            Text(
              helpUrl,
              style: const TextStyle(color: Color(0xFF6C63FF), fontSize: 11),
            ),
          ],
        ),
        const SizedBox(height: 6),
        TextField(
          controller: controller,
          obscureText: obscure,
          style: const TextStyle(color: Colors.white, fontSize: 14, fontFamily: 'monospace'),
          decoration: InputDecoration(
            hintText: hint,
            hintStyle: const TextStyle(color: Colors.white24, fontSize: 13),
            filled: true,
            fillColor: Colors.white.withOpacity(0.06),
            border: OutlineInputBorder(
              borderRadius: BorderRadius.circular(10),
              borderSide: BorderSide.none,
            ),
            contentPadding: const EdgeInsets.symmetric(horizontal: 14, vertical: 14),
          ),
        ),
      ],
    );
  }
}
