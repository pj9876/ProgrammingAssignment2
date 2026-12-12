export interface Article {
  id: string
  title: string
  url: string
  content: string
  description?: string
  imageUrl?: string
  source?: string
  publishedAt?: string
  isSelected: boolean
}

export interface PodcastVoice {
  id: string
  name: string
  style: string
  description: string
  elevenLabsVoiceId: string
  emoji: string
}

export type PodcastStatus = 'pending' | 'generating' | 'ready' | 'error'

export interface Podcast {
  id: string
  title: string
  articles: Article[]
  voice: PodcastVoice
  targetMinutes: number
  script?: string
  audioUrl?: string   // transient blob URL, not persisted
  createdAt: string
  status: PodcastStatus
  errorMessage?: string
}

export interface Settings {
  anthropicKey: string
  elevenLabsKey: string
  newsApiKey: string
}

export interface GenerationState {
  isGenerating: boolean
  progress: number
  stepLabel: string
  error?: string
}

export type View = 'home' | 'add' | 'configure' | 'player' | 'settings'

export const PODCAST_VOICES: PodcastVoice[] = [
  {
    id: 'rogan',
    name: 'The Long-Former',
    style: 'Casual & Curious',
    description: 'Deep, conversational. Makes everything sound fascinating.',
    elevenLabsVoiceId: 'TxGEqnHWrfWFTfGW9XjX',
    emoji: '🎙️',
  },
  {
    id: 'npr',
    name: 'The NPR Host',
    style: 'Professional & Clear',
    description: 'Measured, authoritative. Trusted voice of public radio.',
    elevenLabsVoiceId: '21m00Tcm4TlvDq8ikWAM',
    emoji: '📻',
  },
  {
    id: 'storyteller',
    name: 'The Storyteller',
    style: 'Narrative & Engaging',
    description: 'Weaves articles into compelling stories with emotional depth.',
    elevenLabsVoiceId: 'ErXwobaYiN019PkySvjV',
    emoji: '📖',
  },
  {
    id: 'tech',
    name: 'The Tech Insider',
    style: 'Energetic & Analytical',
    description: 'Fast-paced, data-driven. Perfect for tech and business.',
    elevenLabsVoiceId: 'pNInz6obpgDQGcFmaJgB',
    emoji: '💻',
  },
  {
    id: 'daily',
    name: 'The Daily Brief',
    style: 'Crisp & Concise',
    description: 'Efficient, clean delivery. Facts without the fluff.',
    elevenLabsVoiceId: 'EXAVITQu4vr4xnSDxMaL',
    emoji: '⚡',
  },
]

export const NEWS_CATEGORIES = [
  { id: 'all', label: 'All', emoji: '🌐' },
  { id: 'technology', label: 'Technology', emoji: '💻' },
  { id: 'business', label: 'Business', emoji: '💼' },
  { id: 'science', label: 'Science', emoji: '🔬' },
  { id: 'health', label: 'Health', emoji: '🏥' },
  { id: 'entertainment', label: 'Entertainment', emoji: '🎬' },
  { id: 'sports', label: 'Sports', emoji: '⚽' },
]
