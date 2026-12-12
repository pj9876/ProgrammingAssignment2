const BASE_URL = 'https://api.elevenlabs.io/v1'

function chunkText(text: string, maxChars = 4500): string[] {
  if (text.length <= maxChars) return [text]
  const chunks: string[] = []
  let remaining = text

  while (remaining.length > 0) {
    if (remaining.length <= maxChars) {
      chunks.push(remaining)
      break
    }
    // Find sentence boundary near the limit
    let splitAt = maxChars
    for (let i = maxChars; i > maxChars - 500 && i > 0; i--) {
      if ('.!?'.includes(remaining[i])) { splitAt = i + 1; break }
    }
    chunks.push(remaining.slice(0, splitAt).trim())
    remaining = remaining.slice(splitAt).trim()
  }

  return chunks
}

export async function generateAudio(
  text: string,
  voiceId: string,
  apiKey: string,
  onProgress?: (p: number) => void
): Promise<string> {
  const chunks = chunkText(text)
  const audioBuffers: ArrayBuffer[] = []

  for (let i = 0; i < chunks.length; i++) {
    onProgress?.((i / chunks.length) * 0.9)

    const res = await fetch(`${BASE_URL}/text-to-speech/${voiceId}`, {
      method: 'POST',
      headers: {
        'xi-api-key': apiKey,
        'Content-Type': 'application/json',
      },
      body: JSON.stringify({
        text: chunks[i],
        model_id: 'eleven_turbo_v2_5',
        voice_settings: {
          stability: 0.5,
          similarity_boost: 0.75,
          style: 0.3,
          use_speaker_boost: true,
        },
      }),
    })

    if (!res.ok) {
      const err = await res.json().catch(() => ({})) as { detail?: { message?: string } | string }
      const msg = typeof err.detail === 'string' ? err.detail : err.detail?.message
      throw new Error(msg ?? `ElevenLabs error ${res.status}`)
    }

    audioBuffers.push(await res.arrayBuffer())
  }

  onProgress?.(1.0)

  // Concatenate all MP3 chunks into one Blob URL
  const blob = new Blob(audioBuffers, { type: 'audio/mpeg' })
  return URL.createObjectURL(blob)
}
