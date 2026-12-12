import type { Article, PodcastVoice, Settings } from '../types'
import { generateTitle, generateScript } from './aiService'
import { generateAudio } from './elevenLabsService'

export interface GenerationResult {
  title: string
  script: string
  audioUrl: string
}

export type StepCallback = (step: string, progress: number) => void

export async function generatePodcast(
  articles: Article[],
  voice: PodcastVoice,
  targetMinutes: number,
  settings: Settings,
  onStep: StepCallback
): Promise<GenerationResult> {
  onStep('Crafting episode title…', 0.05)
  const title = await generateTitle(articles, settings.anthropicKey)

  onStep('Writing your podcast script…', 0.1)
  const script = await generateScript(articles, voice, targetMinutes, settings.anthropicKey, (p) => {
    onStep('Writing your podcast script…', 0.1 + p * 0.3)
  })

  onStep('Generating AI voice audio…', 0.4)
  const audioUrl = await generateAudio(script, voice.elevenLabsVoiceId, settings.elevenLabsKey, (p) => {
    onStep('Generating AI voice audio…', 0.4 + p * 0.55)
  })

  onStep('Your podcast is ready!', 1.0)
  return { title, script, audioUrl }
}
