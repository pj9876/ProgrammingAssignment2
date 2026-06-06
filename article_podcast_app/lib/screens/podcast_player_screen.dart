import 'dart:io';
import 'package:flutter/material.dart';
import 'package:just_audio/just_audio.dart';
import '../models/podcast.dart';

class PodcastPlayerScreen extends StatefulWidget {
  final Podcast podcast;

  const PodcastPlayerScreen({super.key, required this.podcast});

  @override
  State<PodcastPlayerScreen> createState() => _PodcastPlayerScreenState();
}

class _PodcastPlayerScreenState extends State<PodcastPlayerScreen> {
  late final AudioPlayer _player;
  bool _showScript = false;
  bool _isLoading = true;
  String? _error;

  @override
  void initState() {
    super.initState();
    _player = AudioPlayer();
    _initPlayer();
  }

  Future<void> _initPlayer() async {
    try {
      await _player.setFilePath(widget.podcast.audioPath!);
      setState(() => _isLoading = false);
    } catch (e) {
      setState(() {
        _isLoading = false;
        _error = e.toString();
      });
    }
  }

  @override
  void dispose() {
    _player.dispose();
    super.dispose();
  }

  @override
  Widget build(BuildContext context) {
    final podcast = widget.podcast;

    return Scaffold(
      backgroundColor: const Color(0xFF0F0F1A),
      appBar: AppBar(
        backgroundColor: Colors.transparent,
        elevation: 0,
        leading: IconButton(
          icon: const Icon(Icons.keyboard_arrow_down, color: Colors.white, size: 28),
          onPressed: () => Navigator.pop(context),
        ),
        actions: [
          IconButton(
            icon: Icon(
              _showScript ? Icons.headphones : Icons.article_outlined,
              color: Colors.white70,
            ),
            tooltip: _showScript ? 'Show player' : 'Show script',
            onPressed: () => setState(() => _showScript = !_showScript),
          ),
        ],
      ),
      body: _showScript
          ? _ScriptView(script: podcast.script ?? '')
          : _PlayerView(
              podcast: podcast,
              player: _player,
              isLoading: _isLoading,
              error: _error,
            ),
    );
  }
}

class _PlayerView extends StatelessWidget {
  final Podcast podcast;
  final AudioPlayer player;
  final bool isLoading;
  final String? error;

  const _PlayerView({
    required this.podcast,
    required this.player,
    required this.isLoading,
    required this.error,
  });

  @override
  Widget build(BuildContext context) {
    return Padding(
      padding: const EdgeInsets.symmetric(horizontal: 32),
      child: Column(
        children: [
          const Spacer(),
          // Cover art
          Container(
            width: 220,
            height: 220,
            decoration: BoxDecoration(
              borderRadius: BorderRadius.circular(20),
              gradient: LinearGradient(
                begin: Alignment.topLeft,
                end: Alignment.bottomRight,
                colors: [
                  const Color(0xFF6C63FF),
                  const Color(0xFF6C63FF).withOpacity(0.3),
                ],
              ),
              boxShadow: const [
                BoxShadow(color: Color(0x446C63FF), blurRadius: 40, offset: Offset(0, 20)),
              ],
            ),
            child: Center(
              child: Text(
                podcast.voice.emoji,
                style: const TextStyle(fontSize: 80),
              ),
            ),
          ),
          const SizedBox(height: 32),
          Text(
            podcast.title,
            textAlign: TextAlign.center,
            style: const TextStyle(
              color: Colors.white,
              fontSize: 20,
              fontWeight: FontWeight.bold,
            ),
          ),
          const SizedBox(height: 4),
          Text(
            '${podcast.voice.name} · ${podcast.targetMinutes} min',
            style: const TextStyle(color: Colors.white54, fontSize: 14),
          ),
          const SizedBox(height: 8),
          Text(
            '${podcast.articles.length} articles',
            style: const TextStyle(color: Colors.white38, fontSize: 12),
          ),
          const Spacer(),
          if (error != null)
            Text(error!, style: const TextStyle(color: Colors.redAccent))
          else if (isLoading)
            const CircularProgressIndicator(color: Color(0xFF6C63FF))
          else ...[
            _ProgressBar(player: player),
            const SizedBox(height: 24),
            _Controls(player: player),
          ],
          const SizedBox(height: 40),
        ],
      ),
    );
  }
}

class _ProgressBar extends StatefulWidget {
  final AudioPlayer player;

  const _ProgressBar({required this.player});

  @override
  State<_ProgressBar> createState() => _ProgressBarState();
}

class _ProgressBarState extends State<_ProgressBar> {
  @override
  Widget build(BuildContext context) {
    return StreamBuilder<Duration?>(
      stream: widget.player.positionStream,
      builder: (ctx, snapshot) {
        final position = snapshot.data ?? Duration.zero;
        final duration = widget.player.duration ?? Duration.zero;
        final progress = duration.inMilliseconds > 0
            ? position.inMilliseconds / duration.inMilliseconds
            : 0.0;

        return Column(
          children: [
            SliderTheme(
              data: SliderTheme.of(context).copyWith(
                activeTrackColor: const Color(0xFF6C63FF),
                inactiveTrackColor: Colors.white12,
                thumbColor: const Color(0xFF6C63FF),
                overlayColor: const Color(0xFF6C63FF).withOpacity(0.2),
                trackHeight: 3,
                thumbShape: const RoundSliderThumbShape(enabledThumbRadius: 6),
              ),
              child: Slider(
                value: progress.clamp(0.0, 1.0),
                onChanged: (v) {
                  final ms = (v * duration.inMilliseconds).round();
                  widget.player.seek(Duration(milliseconds: ms));
                },
              ),
            ),
            Padding(
              padding: const EdgeInsets.symmetric(horizontal: 8),
              child: Row(
                mainAxisAlignment: MainAxisAlignment.spaceBetween,
                children: [
                  Text(_fmt(position), style: const TextStyle(color: Colors.white54, fontSize: 12)),
                  Text(_fmt(duration), style: const TextStyle(color: Colors.white54, fontSize: 12)),
                ],
              ),
            ),
          ],
        );
      },
    );
  }

  String _fmt(Duration d) {
    final m = d.inMinutes.remainder(60).toString().padLeft(2, '0');
    final s = d.inSeconds.remainder(60).toString().padLeft(2, '0');
    return '$m:$s';
  }
}

class _Controls extends StatefulWidget {
  final AudioPlayer player;

  const _Controls({required this.player});

  @override
  State<_Controls> createState() => _ControlsState();
}

class _ControlsState extends State<_Controls> {
  @override
  Widget build(BuildContext context) {
    return StreamBuilder<PlayerState>(
      stream: widget.player.playerStateStream,
      builder: (ctx, snapshot) {
        final state = snapshot.data;
        final playing = state?.playing ?? false;
        final loading = state?.processingState == ProcessingState.loading ||
            state?.processingState == ProcessingState.buffering;

        return Row(
          mainAxisAlignment: MainAxisAlignment.center,
          children: [
            IconButton(
              iconSize: 36,
              color: Colors.white70,
              icon: const Icon(Icons.replay_10),
              onPressed: () => widget.player.seek(
                Duration(
                  seconds: (widget.player.position.inSeconds - 10).clamp(0, double.infinity).round(),
                ),
              ),
            ),
            const SizedBox(width: 16),
            GestureDetector(
              onTap: playing ? widget.player.pause : widget.player.play,
              child: Container(
                width: 72,
                height: 72,
                decoration: const BoxDecoration(
                  color: Color(0xFF6C63FF),
                  shape: BoxShape.circle,
                  boxShadow: [BoxShadow(color: Color(0x446C63FF), blurRadius: 20)],
                ),
                child: loading
                    ? const Padding(
                        padding: EdgeInsets.all(22),
                        child: CircularProgressIndicator(color: Colors.white, strokeWidth: 2),
                      )
                    : Icon(
                        playing ? Icons.pause : Icons.play_arrow,
                        color: Colors.white,
                        size: 36,
                      ),
              ),
            ),
            const SizedBox(width: 16),
            IconButton(
              iconSize: 36,
              color: Colors.white70,
              icon: const Icon(Icons.forward_30),
              onPressed: () => widget.player.seek(
                Duration(
                  seconds: (widget.player.position.inSeconds + 30)
                      .clamp(0, widget.player.duration?.inSeconds ?? 0),
                ),
              ),
            ),
          ],
        );
      },
    );
  }
}

class _ScriptView extends StatelessWidget {
  final String script;

  const _ScriptView({required this.script});

  @override
  Widget build(BuildContext context) {
    return Container(
      color: const Color(0xFF0F0F1A),
      child: SingleChildScrollView(
        padding: const EdgeInsets.all(24),
        child: Text(
          script,
          style: const TextStyle(
            color: Colors.white87,
            fontSize: 16,
            height: 1.8,
            fontFamily: 'Georgia',
          ),
        ),
      ),
    );
  }
}
