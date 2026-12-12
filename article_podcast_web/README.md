# ArticleCast Web App

Turn articles into AI-powered podcasts, right in your browser.

## Quick start

```bash
cd article_podcast_web
npm install
npm run dev
```

Then open **http://localhost:5173** in your browser.

## Setup

On first launch you'll see the onboarding screen — click **Get Started** and add your API keys:

| Key | Where to get it | Required? |
|-----|----------------|-----------|
| Anthropic API Key | [console.anthropic.com](https://console.anthropic.com) | ✅ Yes |
| ElevenLabs API Key | [elevenlabs.io](https://elevenlabs.io) | ✅ Yes |
| NewsAPI Key | [newsapi.org](https://newsapi.org) | Optional (for Browse News tab) |

Keys are stored **only in your browser** (localStorage). They're never sent anywhere except the APIs they belong to.

## How it works

1. **Add Articles** — paste any article URL (auto-scraped) or browse live news by category
2. **Pick a voice** — choose from 5 podcaster-style personas
3. **Set length** — 5–30 minutes (default 12)
4. **Generate** — Claude writes the script, ElevenLabs speaks it
5. **Listen** — full audio player with skip controls and script viewer

## Notes

- Article scraping uses [allorigins.win](https://api.allorigins.win) as a CORS proxy. Some sites that actively block scrapers may not work.
- Audio is generated as a Blob URL — it won't survive a page refresh. The script is saved and displayed even without audio.
- The NewsAPI free tier only returns article previews (200 chars). The AI script uses these plus any context from the title.
