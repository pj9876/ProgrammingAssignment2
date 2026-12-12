import { create } from 'zustand'
import { persist } from 'zustand/middleware'
import type { Article, Podcast, PodcastVoice, Settings, View, GenerationState } from './types'
import { PODCAST_VOICES } from './types'
import { generatePodcast } from './services/podcastGenerator'

interface AppStore {
  // Navigation
  view: View
  currentPodcastId: string | null
  navigate: (v: View, podcastId?: string) => void

  // Settings
  settings: Settings
  updateSettings: (s: Partial<Settings>) => void

  // Article staging
  stagedArticles: Article[]
  addArticle: (a: Article) => void
  removeArticle: (id: string) => void
  toggleArticle: (id: string) => void
  clearStaged: () => void
  selectedArticles: () => Article[]

  // Podcasts
  podcasts: Podcast[]
  updatePodcast: (id: string, patch: Partial<Podcast>) => void
  removePodcast: (id: string) => void

  // Generation
  generation: GenerationState
  generate: (articles: Article[], voice: PodcastVoice, minutes: number) => Promise<void>
  clearGenerationError: () => void
}

export const useStore = create<AppStore>()(
  persist(
    (set, get) => ({
      view: 'home',
      currentPodcastId: null,
      navigate: (view, podcastId) => set({ view, currentPodcastId: podcastId ?? get().currentPodcastId }),

      settings: { anthropicKey: '', elevenLabsKey: '', newsApiKey: '' },
      updateSettings: (s) => set((st) => ({ settings: { ...st.settings, ...s } })),

      stagedArticles: [],
      addArticle: (a) => set((st) => {
        if (st.stagedArticles.some(x => x.url === a.url)) return st
        return { stagedArticles: [...st.stagedArticles, a] }
      }),
      removeArticle: (id) => set((st) => ({ stagedArticles: st.stagedArticles.filter(a => a.id !== id) })),
      toggleArticle: (id) => set((st) => ({
        stagedArticles: st.stagedArticles.map(a => a.id === id ? { ...a, isSelected: !a.isSelected } : a),
      })),
      clearStaged: () => set({ stagedArticles: [] }),
      selectedArticles: () => get().stagedArticles.filter(a => a.isSelected),

      podcasts: [],
      updatePodcast: (id, patch) => set((st) => ({
        podcasts: st.podcasts.map(p => p.id === id ? { ...p, ...patch } : p),
      })),
      removePodcast: (id) => set((st) => ({ podcasts: st.podcasts.filter(p => p.id !== id) })),

      generation: { isGenerating: false, progress: 0, stepLabel: '' },
      clearGenerationError: () => set((st) => ({ generation: { ...st.generation, error: undefined } })),

      generate: async (articles, voice, minutes) => {
        const { settings } = get()
        const id = `pod-${Date.now()}`
        const now = new Date().toISOString()

        const placeholder: Podcast = {
          id,
          title: 'Generating…',
          articles,
          voice,
          targetMinutes: minutes,
          createdAt: now,
          status: 'generating',
        }

        set((st) => ({
          podcasts: [placeholder, ...st.podcasts],
          generation: { isGenerating: true, progress: 0, stepLabel: 'Starting…' },
        }))

        try {
          const result = await generatePodcast(articles, voice, minutes, settings, (step, progress) => {
            set((st) => ({
              generation: { isGenerating: true, progress, stepLabel: step },
              // Update title once generated
              podcasts: st.podcasts.map(p => p.id === id ? { ...p, title: p.title } : p),
            }))
          })

          set((st) => ({
            podcasts: st.podcasts.map(p => p.id === id ? {
              ...p,
              title: result.title,
              script: result.script,
              audioUrl: result.audioUrl,
              status: 'ready',
            } : p),
            generation: { isGenerating: false, progress: 1, stepLabel: 'Your podcast is ready!' },
            view: 'home',
          }))
        } catch (e) {
          const msg = e instanceof Error ? e.message : String(e)
          set((st) => ({
            podcasts: st.podcasts.map(p => p.id === id ? { ...p, status: 'error', errorMessage: msg } : p),
            generation: { isGenerating: false, progress: 0, stepLabel: '', error: msg },
          }))
        }
      },
    }),
    {
      name: 'articlecast-store',
      // Don't persist transient view state or audio URLs
      partialize: (st) => ({
        settings: st.settings,
        podcasts: st.podcasts.map(p => ({ ...p, audioUrl: undefined })),
      }),
    }
  )
)

// Convenience hook
export const useSettings = () => useStore(s => s.settings)
export const useHasRequiredKeys = () => {
  const s = useSettings()
  return s.anthropicKey.trim().length > 0 && s.elevenLabsKey.trim().length > 0
}
