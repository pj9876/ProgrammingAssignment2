import { useState, useEffect } from 'react'
import { useStore, useSettings } from '../store'
import { scrapeUrl, fetchNews } from '../services/articleService'
import type { Article } from '../types'
import { NEWS_CATEGORIES } from '../types'

type Tab = 'url' | 'news'

export default function AddArticlesPage() {
  const { stagedArticles, addArticle, removeArticle, toggleArticle, clearStaged, selectedArticles, navigate } = useStore()
  const [tab, setTab] = useState<Tab>('url')
  const selected = selectedArticles()

  // Clear staging on first mount
  useEffect(() => { clearStaged() }, [])

  return (
    <div className="page">
      <div className="page-header">
        <button className="btn-ghost" onClick={() => navigate('home')}>← Back</button>
        <h1 className="page-title">Add Articles</h1>
      </div>

      <div className="tab-bar">
        <button className={`tab ${tab === 'url' ? 'active' : ''}`} onClick={() => setTab('url')}>
          🔗 Paste URL
        </button>
        <button className={`tab ${tab === 'news' ? 'active' : ''}`} onClick={() => setTab('news')}>
          📰 Browse News
        </button>
      </div>

      <div style={{ flex: 1, overflow: 'auto' }}>
        {tab === 'url' && (
          <UrlTab articles={stagedArticles} onAdd={addArticle} onToggle={toggleArticle} onRemove={removeArticle} />
        )}
        {tab === 'news' && (
          <NewsTab staged={stagedArticles} onAdd={addArticle} onToggle={toggleArticle} />
        )}
      </div>

      {selected.length > 0 && (
        <div className="bottom-bar">
          <button className="btn-primary full-width" onClick={() => navigate('configure')}>
            Continue with {selected.length} article{selected.length !== 1 ? 's' : ''} →
          </button>
        </div>
      )}
    </div>
  )
}

function UrlTab({ articles, onAdd, onToggle, onRemove }: {
  articles: Article[]
  onAdd: (a: Article) => void
  onToggle: (id: string) => void
  onRemove: (id: string) => void
}) {
  const [url, setUrl] = useState('')
  const [loading, setLoading] = useState(false)
  const [error, setError] = useState('')

  const fetch = async () => {
    if (!url.trim()) return
    setLoading(true)
    setError('')
    try {
      const article = await scrapeUrl(url.trim())
      onAdd({ ...article, isSelected: true })
      setUrl('')
    } catch (e) {
      setError(e instanceof Error ? e.message : 'Failed to fetch article')
    } finally {
      setLoading(false)
    }
  }

  return (
    <div style={{ padding: '0 1rem' }}>
      <div className="url-input-row">
        <input
          className="text-input"
          type="url"
          placeholder="Paste article URL…"
          value={url}
          onChange={e => setUrl(e.target.value)}
          onKeyDown={e => e.key === 'Enter' && fetch()}
        />
        <button className="btn-primary" onClick={fetch} disabled={loading}>
          {loading ? <span className="spinner sm" /> : 'Add'}
        </button>
      </div>
      {error && <p className="error-text">{error}</p>}

      {articles.length === 0 ? (
        <p className="hint-text">Paste an article URL above to add it to your podcast.</p>
      ) : (
        articles.map(a => (
          <ArticleCard key={a.id} article={a} onToggle={() => onToggle(a.id)} onRemove={() => onRemove(a.id)} />
        ))
      )}
    </div>
  )
}

function NewsTab({ staged, onAdd, onToggle }: {
  staged: Article[]
  onAdd: (a: Article) => void
  onToggle: (id: string) => void
}) {
  const settings = useSettings()
  const [category, setCategory] = useState('all')
  const [query, setQuery] = useState('')
  const [articles, setArticles] = useState<Article[]>([])
  const [loading, setLoading] = useState(false)
  const [error, setError] = useState('')

  useEffect(() => {
    if (!settings.newsApiKey) return
    setLoading(true)
    setError('')
    fetchNews({ apiKey: settings.newsApiKey, category, query: query || undefined })
      .then(setArticles)
      .catch(e => setError(e instanceof Error ? e.message : 'Failed to load news'))
      .finally(() => setLoading(false))
  }, [category, settings.newsApiKey])

  if (!settings.newsApiKey) {
    return (
      <div className="empty-state" style={{ marginTop: '2rem' }}>
        <div className="empty-emoji">🔑</div>
        <p>Add a NewsAPI key in Settings to browse news</p>
      </div>
    )
  }

  const stagedUrls = new Set(staged.map(a => a.url))

  const doSearch = () => {
    if (!query.trim()) return
    setLoading(true)
    setError('')
    fetchNews({ apiKey: settings.newsApiKey, query })
      .then(setArticles)
      .catch(e => setError(e instanceof Error ? e.message : 'Failed to search'))
      .finally(() => setLoading(false))
  }

  return (
    <div style={{ padding: '0 1rem' }}>
      <div className="url-input-row">
        <input
          className="text-input"
          placeholder="Search news…"
          value={query}
          onChange={e => setQuery(e.target.value)}
          onKeyDown={e => e.key === 'Enter' && doSearch()}
        />
        <button className="btn-primary" onClick={doSearch} disabled={loading}>Search</button>
      </div>

      <div className="category-chips">
        {NEWS_CATEGORIES.map(c => (
          <button
            key={c.id}
            className={`chip ${category === c.id ? 'active' : ''}`}
            onClick={() => { setCategory(c.id); setQuery('') }}
          >
            {c.emoji} {c.label}
          </button>
        ))}
      </div>

      {error && <p className="error-text">{error}</p>}
      {loading && <div className="loading-row"><span className="spinner" /> Loading…</div>}

      {articles.map(a => {
        const isAdded = stagedUrls.has(a.url)
        const existing = staged.find(s => s.url === a.url)
        return (
          <ArticleCard
            key={a.id}
            article={isAdded ? existing! : a}
            isAdded={isAdded}
            onToggle={() => isAdded && existing ? onToggle(existing.id) : onAdd({ ...a, isSelected: true })}
          />
        )
      })}
    </div>
  )
}

function ArticleCard({ article, onToggle, onRemove, isAdded }: {
  article: Article
  onToggle: () => void
  onRemove?: () => void
  isAdded?: boolean
}) {
  const checked = isAdded ?? article.isSelected
  return (
    <div className={`article-card ${checked ? 'selected' : ''}`} onClick={onToggle}>
      <div className={`article-checkbox ${checked ? 'checked' : ''}`}>
        {checked && '✓'}
      </div>
      <div className="article-body">
        <div className="article-title">{article.title}</div>
        {article.description && <div className="article-desc">{article.description.slice(0, 120)}</div>}
        <div className="article-meta">
          {article.source && <span className="meta-voice">{article.source}</span>}
          {article.source && <span className="meta-sep">·</span>}
          <span>{Math.ceil(article.content.split(' ').length / 200)} min read</span>
        </div>
      </div>
      {onRemove && (
        <button className="btn-ghost icon-btn" onClick={e => { e.stopPropagation(); onRemove() }}>✕</button>
      )}
    </div>
  )
}
