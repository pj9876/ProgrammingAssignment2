import { useState } from 'react'
import { useStore, useSettings } from '../store'

export default function SettingsPage() {
  const { navigate, updateSettings } = useStore()
  const settings = useSettings()
  const [form, setForm] = useState({ ...settings })
  const [masked, setMasked] = useState(true)
  const [saved, setSaved] = useState(false)

  const save = () => {
    updateSettings(form)
    setSaved(true)
    setTimeout(() => setSaved(false), 2500)
  }

  const field = (key: keyof typeof form, label: string, hint: string, link: string) => (
    <div className="settings-field">
      <div className="settings-field-header">
        <label>{label}</label>
        <a className="settings-link" href={`https://${link}`} target="_blank" rel="noreferrer">{link} ↗</a>
      </div>
      <input
        className="text-input mono"
        type={masked ? 'password' : 'text'}
        placeholder={hint}
        value={form[key]}
        onChange={e => setForm(f => ({ ...f, [key]: e.target.value }))}
      />
    </div>
  )

  return (
    <div className="page">
      <div className="page-header">
        <button className="btn-ghost" onClick={() => navigate('home')}>← Back</button>
        <h1 className="page-title">Settings</h1>
        <button className="btn-ghost icon-btn" onClick={() => setMasked(!masked)} title="Toggle visibility">
          {masked ? '👁' : '🙈'}
        </button>
      </div>

      <div className="settings-scroll">
        <div className="info-banner">
          API keys are stored only in your browser (localStorage). They are never sent to any server except the APIs they belong to.
        </div>

        <div className="settings-section-label">REQUIRED</div>
        {field('anthropicKey', '🤖 Anthropic API Key', 'sk-ant-…', 'console.anthropic.com')}
        {field('elevenLabsKey', '🎙️ ElevenLabs API Key', 'Your ElevenLabs key', 'elevenlabs.io')}

        <div className="settings-section-label" style={{ marginTop: '1.5rem' }}>OPTIONAL (Browse News tab)</div>
        {field('newsApiKey', '📰 NewsAPI Key', 'Your NewsAPI.org key', 'newsapi.org')}

        {saved && <div className="success-banner">✓ Settings saved</div>}

        <button className="btn-primary full-width" onClick={save} style={{ marginTop: '1.5rem' }}>
          Save Settings
        </button>
      </div>
    </div>
  )
}
