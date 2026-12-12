import { useState } from 'react'
import { useStore, useHasRequiredKeys } from '../store'
import { PODCAST_VOICES } from '../types'
import type { PodcastVoice } from '../types'

export default function ConfigurePage() {
  const { selectedArticles, generate, navigate, generation } = useStore()
  const hasKeys = useHasRequiredKeys()
  const [voice, setVoice] = useState<PodcastVoice>(PODCAST_VOICES[1]) // NPR default
  const [minutes, setMinutes] = useState(12)
  const articles = selectedArticles()

  const handleGenerate = async () => {
    await generate(articles, voice, minutes)
  }

  return (
    <div className="page">
      <div className="page-header">
        <button className="btn-ghost" onClick={() => navigate('add')}>← Back</button>
        <h1 className="page-title">Configure Podcast</h1>
      </div>

      <div className="configure-scroll">
        {/* Selected articles */}
        <section className="config-section">
          <div className="section-label">📄 {articles.length} article{articles.length !== 1 ? 's' : ''} selected</div>
          {articles.map(a => (
            <div key={a.id} className="article-compact">
              <span className="meta-voice">◆</span>
              <span className="article-compact-title">{a.title}</span>
              {a.source && <span className="article-compact-source">{a.source}</span>}
            </div>
          ))}
        </section>

        {/* Voice selector */}
        <section className="config-section">
          <div className="section-label">🎙️ Choose your host</div>
          <div className="voice-grid">
            {PODCAST_VOICES.map(v => (
              <div
                key={v.id}
                className={`voice-card ${voice.id === v.id ? 'selected' : ''}`}
                onClick={() => setVoice(v)}
              >
                <div className="voice-emoji">{v.emoji}</div>
                <div className="voice-info">
                  <div className="voice-name">{v.name}</div>
                  <div className="voice-style">{v.style}</div>
                  <div className="voice-desc">{v.description}</div>
                </div>
                {voice.id === v.id && <div className="voice-check">✓</div>}
              </div>
            ))}
          </div>
        </section>

        {/* Length slider */}
        <section className="config-section">
          <div className="section-label">⏱️ Length: {minutes} minutes</div>
          <input
            type="range"
            className="length-slider"
            min={5}
            max={30}
            value={minutes}
            onChange={e => setMinutes(Number(e.target.value))}
          />
          <div className="slider-labels">
            <span>5 min (quick)</span>
            <span>30 min (deep dive)</span>
          </div>
        </section>

        {/* Warnings */}
        {!hasKeys && (
          <div className="warning-banner" onClick={() => navigate('settings')}>
            ⚠️ API keys required. Click to open Settings →
          </div>
        )}

        {generation.error && (
          <div className="error-banner">⚠️ {generation.error}</div>
        )}

        {/* Generate button */}
        <button
          className="btn-primary full-width generate-btn"
          onClick={handleGenerate}
          disabled={!hasKeys || generation.isGenerating || articles.length === 0}
        >
          {generation.isGenerating ? (
            <>
              <span className="spinner sm" />
              {generation.stepLabel}
            </>
          ) : (
            '🎙️ Generate Podcast'
          )}
        </button>

        {generation.isGenerating && (
          <div className="progress-bar" style={{ marginTop: '0.75rem' }}>
            <div className="progress-fill" style={{ width: `${generation.progress * 100}%` }} />
          </div>
        )}
      </div>
    </div>
  )
}
