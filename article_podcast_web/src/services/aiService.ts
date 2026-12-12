import type { Article, PodcastVoice } from '../types'

const API_URL = 'https://api.anthropic.com/v1/messages'
const MODEL = 'claude-haiku-4-5-20251001'

async function callClaude(apiKey: string, system: string, user: string, maxTokens = 4096): Promise<string> {
  const res = await fetch(API_URL, {
    method: 'POST',
    headers: {
      'x-api-key': apiKey,
      'anthropic-version': '2023-06-01',
      'content-type': 'application/json',
      'anthropic-dangerous-direct-browser-access': 'true',
    },
    body: JSON.stringify({
      model: MODEL,
      max_tokens: maxTokens,
      system,
      messages: [{ role: 'user', content: user }],
    }),
  })

  if (!res.ok) {
    const err = await res.json().catch(() => ({})) as { error?: { message?: string } }
    throw new Error(err.error?.message ?? `Anthropic API error ${res.status}`)
  }

  const json = await res.json() as { content: { text: string }[] }
  return json.content[0].text
}

const VOICE_PROMPTS: Record<string, string> = {
  rogan: `You are a podcast host like Joe Rogan — deeply curious, conversational, enthusiastic.
You say things like "it's wild to me that..." and make complex topics feel like a great conversation.`,
  npr: `You are an NPR-style host — calm, authoritative, precise, treating the listener as intelligent.
Provide context and nuance with professional gravitas and accessibility.`,
  storyteller: `You are a narrative podcast host like This American Life — finding the human angle in every story,
using vivid detail, building toward a revelation. Make the listener feel something.`,
  tech: `You are a fast-paced tech podcast host like Acquired or All-In — analytical, data-driven,
unafraid to have strong opinions. Break down implications and second-order effects.`,
  daily: `You are a crisp daily news host like The Daily — efficient, focused, conversational
but substantive. Clean transitions, clear explanations, no wasted words.`,
}

export async function generateTitle(articles: Article[], apiKey: string): Promise<string> {
  const titles = articles.map(a => `- ${a.title}`).join('\n')
  const text = await callClaude(
    apiKey,
    'You are a podcast episode title writer.',
    `Create a short, catchy podcast episode title (max 8 words) for articles:\n${titles}\n\nRespond with ONLY the title.`,
    100
  )
  return text.trim().replace(/^["']|["']$/g, '')
}

export async function generateScript(
  articles: Article[],
  voice: PodcastVoice,
  targetMinutes: number,
  apiKey: string,
  onProgress?: (p: number) => void
): Promise<string> {
  onProgress?.(0.1)
  const wordCount = targetMinutes * 140
  const articleText = articles
    .map(a => `### ${a.title}\nSource: ${a.source ?? a.url}\n\n${a.content.slice(0, 3000)}`)
    .join('\n\n---\n\n')

  onProgress?.(0.3)

  const script = await callClaude(
    apiKey,
    VOICE_PROMPTS[voice.id] ?? 'You are an engaging podcast host.',
    `Write a ${targetMinutes}-minute podcast script (~${wordCount} words).

ARTICLES:
${articleText}

REQUIREMENTS:
- Natural spoken word — contractions, rhythm, personality
- Compelling intro that hooks the listener immediately
- Cover each article's most interesting angle, not just a summary
- Add commentary, connections between stories, your own perspective
- Memorable sign-off
- Target ~${wordCount} words
- No stage directions, no [PAUSE], no formatting markers — spoken text only`,
    8192
  )

  onProgress?.(1.0)
  return script
}
