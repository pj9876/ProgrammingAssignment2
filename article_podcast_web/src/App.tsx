import { useStore, useHasRequiredKeys } from './store'
import HomePage from './pages/HomePage'
import AddArticlesPage from './pages/AddArticlesPage'
import ConfigurePage from './pages/ConfigurePage'
import PlayerPage from './pages/PlayerPage'
import SettingsPage from './pages/SettingsPage'

export default function App() {
  const { view, navigate } = useStore()
  const hasKeys = useHasRequiredKeys()

  // First-run onboarding
  if (!hasKeys && view === 'home') {
    return <Onboarding onStart={() => navigate('settings')} />
  }

  return (
    <div className="app-shell">
      {/* Top nav */}
      <nav className="app-nav">
        <span className="app-brand" onClick={() => navigate('home')}>🎙️ ArticleCast</span>
        <button className="btn-ghost icon-btn" onClick={() => navigate('settings')} title="Settings">⚙</button>
      </nav>

      {/* Page content */}
      <main className="app-main">
        {view === 'home' && <HomePage />}
        {view === 'add' && <AddArticlesPage />}
        {view === 'configure' && <ConfigurePage />}
        {view === 'player' && <PlayerPage />}
        {view === 'settings' && <SettingsPage />}
      </main>
    </div>
  )
}

function Onboarding({ onStart }: { onStart: () => void }) {
  return (
    <div className="onboarding">
      <div className="onboarding-content">
        <div className="onboarding-emoji">🎙️</div>
        <h1>ArticleCast</h1>
        <p className="onboarding-subtitle">Turn articles into podcasts with AI-powered voices</p>

        <div className="feature-list">
          <div className="feature-item"><span>📰</span> Paste URLs or browse live news</div>
          <div className="feature-item"><span>🤖</span> AI writes a natural podcast script</div>
          <div className="feature-item"><span>🎙️</span> Famous podcaster-style AI voices</div>
          <div className="feature-item"><span>⏱️</span> Choose length: 5 to 30 minutes</div>
        </div>

        <button className="btn-primary" style={{ width: '100%', maxWidth: '320px', marginTop: '2rem' }} onClick={onStart}>
          Get Started — Add API Keys
        </button>
        <p className="onboarding-note">Free to use — you pay only your API usage costs</p>
      </div>
    </div>
  )
}
