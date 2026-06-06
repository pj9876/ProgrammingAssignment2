class PodcastVoice {
  final String id;
  final String name;
  final String style;
  final String description;
  final String elevenLabsVoiceId;
  final String emoji;

  const PodcastVoice({
    required this.id,
    required this.name,
    required this.style,
    required this.description,
    required this.elevenLabsVoiceId,
    required this.emoji,
  });

  static const List<PodcastVoice> presets = [
    PodcastVoice(
      id: 'rogan',
      name: 'The Long-Former',
      style: 'Casual & Curious',
      description: 'Deep, conversational tone. Goes on tangents. Makes everything sound fascinating.',
      elevenLabsVoiceId: 'TxGEqnHWrfWFTfGW9XjX',
      emoji: '🎙️',
    ),
    PodcastVoice(
      id: 'npr',
      name: 'The NPR Host',
      style: 'Professional & Clear',
      description: 'Measured, authoritative delivery. Trusted voice of public radio.',
      elevenLabsVoiceId: '21m00Tcm4TlvDq8ikWAM',
      emoji: '📻',
    ),
    PodcastVoice(
      id: 'storyteller',
      name: 'The Storyteller',
      style: 'Narrative & Engaging',
      description: 'Weaves articles into a compelling story. Every detail feels intentional.',
      elevenLabsVoiceId: 'ErXwobaYiN019PkySvjV',
      emoji: '📖',
    ),
    PodcastVoice(
      id: 'tech',
      name: 'The Tech Insider',
      style: 'Energetic & Analytical',
      description: 'Fast-paced, data-driven. Perfect for tech and business news.',
      elevenLabsVoiceId: 'pNInz6obpgDQGcFmaJgB',
      emoji: '💻',
    ),
    PodcastVoice(
      id: 'daily',
      name: 'The Daily Brief',
      style: 'Crisp & Concise',
      description: 'Clean, efficient delivery. Gives you the facts, no fluff.',
      elevenLabsVoiceId: 'EXAVITQu4vr4xnSDxMaL',
      emoji: '⚡',
    ),
  ];
}
