import { useStore } from '../store'
import type { Podcast } from '../types'

export default function HomePage() {
  const { podcasts, navigate, generation, clearGenerationError, removePodcast } = useStore()

  return (
    <div className="page">
      <div className="page-header">
        <h1 className="page-title">My Podcasts</h1>
        <button className="btn-primary" onClick={() => { clearGenerationError(); navigate('add') }}>
          + New Podcast
        </button>
      </div>

      {generation.isGenerating && (
        <div className="generation-banner">
          <div className="generation-banner-text">
            <span className="spinner" />
            {generation.stepLabel}
          </div>
          <div className="progress-bar">
            <div className="progress-fill" style={{ width: `${generation.progress * 100}%` }} />
          </div>
        </div>
      )}

      {generation.error && (
        <div className="error-banner">
          <span>⚠️ {generation.error}</span>
          <button onClick={clearGenerationError}>✕</button>
        </div>
      )}

      {podcasts.length === 0 ? (
        <EmptyState onCreateTap={() => navigate('add')} />
      ) : (
        <div className="podcast-list">
          {podcasts.map(p => (
            <PodcastCard
              key={p.id}
              podcast={p}
              onPlay={() => navigate('player', p.id)}
              onDelete={() => removePodcast(p.id)}
            />
          ))}
        </div>
      )}
    </div>
  )
}

function EmptyState({ onCreateTap }: { onCreateTap: () => void }) {
  return (
    <div className="empty-state">
      <div className="empty-emoji">🎙️</div>
      <h2>No podcasts yet</h2>
      <p>Add articles and turn them into a podcast in minutes</p>
      <button className="btn-primary" onClick={onCreateTap}>Create Your First Podcast</button>
    </div>
  )
}

function PodcastCard({ podcast: p, onPlay, onDelete }: {
  podcast: Podcast
  onPlay: () => void
  onDelete: () => void
}) {
  const isReady = p.status === 'ready'
  const isGenerating = p.status === 'generating'
  const hasError = p.status === 'error'

  return (
    <div className={`podcast-card ${isReady ? 'clickable' : ''}`} onClick={isReady ? onPlay : undefined}>
      <div className="podcast-card-icon">{p.voice.emoji}</div>
      <div className="podcast-card-body">
        <div className="podcast-card-title" style={{ opacity: hasError ? 0.4 : 1 }}>{p.title}</div>
        <div className="podcast-card-meta">
          <span className="meta-voice">{p.voice.name}</span>
          <span className="meta-sep">·</span>
          <span>{p.targetMinutes} min</span>
          <span className="meta-sep">·</span>
          <span>{p.articles.length} articles</span>
        </div>
        {isGenerating && <span className="status-generating">Generating…</span>}
        {hasError && <span className="status-error">Failed — {p.errorMessage?.slice(0, 60)}</span>}
        {isReady && (
          <span className="status-ready">
            {new Date(p.createdAt).toLocaleDateString('en-US', { month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit' })}
          </span>
        )}
      </div>
      <div className="podcast-card-actions">
        {isReady && <button className="play-btn" onClick={onPlay}>▶</button>}
        {isGenerating && <span className="spinner" />}
        {hasError && <span style={{ color: 'var(--error)' }}>⚠</span>}
        <button
          className="delete-btn"
          onClick={(e) => { e.stopPropagation(); onDelete() }}
          title="Delete"
        >✕</button>
      </div>
    </div>
  )
}
