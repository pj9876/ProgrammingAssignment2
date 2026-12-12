import { useRef, useState, useEffect } from 'react'
import { useStore } from '../store'

export default function PlayerPage() {
  const { podcasts, currentPodcastId, navigate } = useStore()
  const podcast = podcasts.find(p => p.id === currentPodcastId)

  if (!podcast) {
    return (
      <div className="page">
        <button className="btn-ghost" onClick={() => navigate('home')}>← Back</button>
        <div className="empty-state"><p>Podcast not found.</p></div>
      </div>
    )
  }

  return (
    <div className="page">
      <div className="page-header">
        <button className="btn-ghost" onClick={() => navigate('home')}>← Back</button>
        <h1 className="page-title" style={{ fontSize: '1rem' }}>Now Playing</h1>
      </div>
      <div className="player-layout">
        <PlayerView podcast={podcast} />
      </div>
    </div>
  )
}

function PlayerView({ podcast }: { podcast: { title: string; voice: { emoji: string; name: string }; targetMinutes: number; articles: unknown[]; audioUrl?: string; script?: string } }) {
  const audioRef = useRef<HTMLAudioElement>(null)
  const [playing, setPlaying] = useState(false)
  const [currentTime, setCurrentTime] = useState(0)
  const [duration, setDuration] = useState(0)
  const [showScript, setShowScript] = useState(false)

  useEffect(() => {
    const audio = audioRef.current
    if (!audio || !podcast.audioUrl) return
    audio.src = podcast.audioUrl
    const onTime = () => setCurrentTime(audio.currentTime)
    const onDuration = () => setDuration(audio.duration)
    const onEnded = () => setPlaying(false)
    audio.addEventListener('timeupdate', onTime)
    audio.addEventListener('durationchange', onDuration)
    audio.addEventListener('ended', onEnded)
    return () => {
      audio.removeEventListener('timeupdate', onTime)
      audio.removeEventListener('durationchange', onDuration)
      audio.removeEventListener('ended', onEnded)
    }
  }, [podcast.audioUrl])

  const togglePlay = () => {
    if (!audioRef.current) return
    if (playing) { audioRef.current.pause(); setPlaying(false) }
    else { audioRef.current.play(); setPlaying(true) }
  }

  const seek = (delta: number) => {
    if (!audioRef.current) return
    audioRef.current.currentTime = Math.max(0, Math.min(duration, currentTime + delta))
  }

  const fmt = (s: number) => {
    const m = Math.floor(s / 60).toString().padStart(2, '0')
    const sec = Math.floor(s % 60).toString().padStart(2, '0')
    return `${m}:${sec}`
  }

  if (!podcast.audioUrl) {
    return (
      <div className="empty-state">
        <div className="empty-emoji">⚠️</div>
        <p>Audio not available. The podcast may need to be regenerated.</p>
      </div>
    )
  }

  return (
    <>
      <audio ref={audioRef} />

      {showScript ? (
        <div className="script-view">
          <div className="script-toolbar">
            <button className="btn-ghost" onClick={() => setShowScript(false)}>← Back to Player</button>
          </div>
          <div className="script-body">{podcast.script ?? 'No script available.'}</div>
        </div>
      ) : (
        <div className="player-view">
          {/* Cover */}
          <div className="player-cover">
            <span className="player-cover-emoji">{podcast.voice.emoji}</span>
          </div>

          <h2 className="player-title">{podcast.title}</h2>
          <div className="player-meta">
            {podcast.voice.name} · {podcast.targetMinutes} min · {(podcast.articles as unknown[]).length} articles
          </div>

          {/* Progress */}
          <div className="player-progress-wrap">
            <input
              type="range"
              className="length-slider"
              min={0}
              max={duration || 1}
              step={0.5}
              value={currentTime}
              onChange={e => {
                const t = Number(e.target.value)
                setCurrentTime(t)
                if (audioRef.current) audioRef.current.currentTime = t
              }}
            />
            <div className="slider-labels">
              <span>{fmt(currentTime)}</span>
              <span>{fmt(duration)}</span>
            </div>
          </div>

          {/* Controls */}
          <div className="player-controls">
            <button className="ctrl-btn" onClick={() => seek(-10)} title="−10s">⏮ 10s</button>
            <button className="play-btn-large" onClick={togglePlay}>
              {playing ? '⏸' : '▶'}
            </button>
            <button className="ctrl-btn" onClick={() => seek(30)} title="+30s">30s ⏭</button>
          </div>

          <button className="btn-ghost" onClick={() => setShowScript(true)} style={{ marginTop: '1.5rem' }}>
            📄 Read Script
          </button>
        </div>
      )}
    </>
  )
}
