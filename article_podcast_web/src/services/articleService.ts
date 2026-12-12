import type { Article } from '../types'

let idCounter = 0
function newId() { return `art-${Date.now()}-${idCounter++}` }

// Article scraping via allorigins.win CORS proxy
export async function scrapeUrl(url: string): Promise<Article> {
  const proxyUrl = `https://api.allorigins.win/get?url=${encodeURIComponent(url)}`
  const res = await fetch(proxyUrl)
  if (!res.ok) throw new Error(`Failed to fetch article (${res.status})`)

  const json = await res.json() as { contents: string; status: { http_code: number } }
  if (json.status.http_code !== 200) {
    throw new Error(`Article returned HTTP ${json.status.http_code}`)
  }

  const doc = new DOMParser().parseFromString(json.contents, 'text/html')
  const title = extractTitle(doc)
  const content = extractContent(doc)
  const description = extractMeta(doc, 'description')
  const imageUrl = doc.querySelector('meta[property="og:image"]')?.getAttribute('content') ?? undefined

  if (content.trim().length < 100) {
    throw new Error('Could not extract enough text from this URL. The site may block scrapers.')
  }

  return {
    id: newId(),
    title,
    url,
    content,
    description: description ?? undefined,
    imageUrl: imageUrl ?? undefined,
    source: new URL(url).hostname.replace('www.', ''),
    publishedAt: new Date().toISOString(),
    isSelected: false,
  }
}

function extractTitle(doc: Document): string {
  return (
    doc.querySelector('meta[property="og:title"]')?.getAttribute('content') ||
    doc.querySelector('article h1')?.textContent ||
    doc.querySelector('h1')?.textContent ||
    doc.querySelector('title')?.textContent ||
    'Untitled'
  ).trim()
}

function extractContent(doc: Document): string {
  for (const sel of ['script', 'style', 'nav', 'header', 'footer', 'aside', 'iframe', 'noscript']) {
    doc.querySelectorAll(sel).forEach(el => el.remove())
  }

  const selectors = ['article', '[role="main"]', '.post-content', '.article-body',
    '.entry-content', '.article-content', '.story-body', 'main']

  for (const sel of selectors) {
    const el = doc.querySelector(sel)
    if (el) {
      const text = cleanText(el.textContent ?? '')
      if (text.length > 200) return text
    }
  }

  // Fallback: grab paragraphs
  return cleanText(
    Array.from(doc.querySelectorAll('p'))
      .map(p => p.textContent?.trim() ?? '')
      .filter(t => t.length > 50)
      .join('\n\n')
  )
}

function cleanText(text: string): string {
  return text.replace(/\s+/g, ' ').replace(/\n{3,}/g, '\n\n').trim()
}

function extractMeta(doc: Document, name: string): string | null {
  return (
    doc.querySelector(`meta[name="${name}"]`)?.getAttribute('content') ||
    doc.querySelector(`meta[property="og:${name}"]`)?.getAttribute('content') ||
    null
  )
}

// NewsAPI via Vite proxy (/api/news → https://newsapi.org/v2)
export async function fetchNews(opts: {
  apiKey: string
  category?: string
  query?: string
  pageSize?: number
}): Promise<Article[]> {
  const { apiKey, category, query, pageSize = 20 } = opts
  const params = new URLSearchParams({ apiKey, pageSize: String(pageSize) })

  let path: string
  if (query) {
    path = '/everything'
    params.set('q', query)
    params.set('language', 'en')
    params.set('sortBy', 'relevancy')
  } else {
    path = '/top-headlines'
    params.set('country', 'us')
    if (category && category !== 'all') params.set('category', category)
  }

  const res = await fetch(`/api/news${path}?${params}`)
  const json = await res.json() as { articles: Record<string, unknown>[] }

  return (json.articles ?? [])
    .filter((a) => a.content && a.title)
    .map((a) => ({
      id: newId(),
      title: (a.title as string) ?? 'Untitled',
      url: (a.url as string) ?? '',
      content: ((a.content as string) ?? '').replace(/\[\+\d+ chars\]/, '').trim(),
      description: (a.description as string | undefined),
      imageUrl: (a.urlToImage as string | undefined),
      source: (a.source as { name?: string })?.name,
      publishedAt: (a.publishedAt as string | undefined),
      isSelected: false,
    }))
}
