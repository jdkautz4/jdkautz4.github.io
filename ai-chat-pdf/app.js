const $ = id => document.getElementById(id);
const config = window.AI_CHAT_PDF_CONFIG || {};
const backendUrl = String(config.backendUrl || '').replace(/\/$/, '');

const providerPatterns = [
  ['ChatGPT', /https:\/\/(?:chatgpt\.com|chat\.openai\.com)\/share\//i],
  ['Claude', /https:\/\/claude\.ai\/share\//i],
  ['Gemini', /https:\/\/(?:gemini\.google\.com\/share\/|share\.gemini\.google\/|g\.co\/gemini\/share\/)/i],
  ['Copilot', /https:\/\/copilot\.microsoft\.com\/shares\//i],
  ['Perplexity', /https:\/\/(?:www\.)?perplexity\.ai\/search\//i]
];

function providerFor(value) {
  return providerPatterns.find(([, re]) => re.test(value || ''))?.[0] || '';
}

function setStatus(kind, message, detail = '') {
  const status = $('status');
  status.className = `status ${kind}`;
  status.textContent = message;
  $('details').hidden = !detail;
  $('details').textContent = detail;
}

function backendConfigured() {
  return /^https:\/\//i.test(backendUrl) && !backendUrl.includes('YOUR-RENDER-SERVICE');
}

function downloadBlob(blob, filename) {
  const url = URL.createObjectURL(blob);
  const a = document.createElement('a');
  a.href = url; a.download = filename || 'AI Chat Transcript.pdf';
  document.body.append(a); a.click(); a.remove();
  setTimeout(() => URL.revokeObjectURL(url), 3000);
}

function filenameFromDisposition(header) {
  if (!header) return '';
  const utf = header.match(/filename\*=UTF-8''([^;]+)/i);
  if (utf) { try { return decodeURIComponent(utf[1]); } catch {} }
  const basic = header.match(/filename="?([^";]+)"?/i);
  return basic?.[1] || '';
}

async function fetchWithTimeout(url, options, timeoutMs) {
  const controller = new AbortController();
  const timer = setTimeout(() => controller.abort(), timeoutMs);
  try { return await fetch(url, { ...options, signal: controller.signal }); }
  finally { clearTimeout(timer); }
}

async function wakeBackend() {
  const deadline = Date.now() + 90000;
  let lastError = null;
  while (Date.now() < deadline) {
    try {
      const response = await fetchWithTimeout(`${backendUrl}/health`, { method: 'GET', cache: 'no-store' }, 12000);
      if (response.ok) return response;
      lastError = new Error(`Health check returned ${response.status}.`);
    } catch (error) {
      lastError = error;
    }
    await new Promise(resolve => setTimeout(resolve, 4000));
  }
  throw lastError || new Error('The converter did not wake up in time.');
}

$('shareUrl').addEventListener('input', () => {
  const provider = providerFor($('shareUrl').value.trim());
  $('providerHint').textContent = provider
    ? `Detected: ${provider}`
    : 'Supported: ChatGPT · Claude · Gemini · Copilot · Perplexity';
});

$('converterForm').addEventListener('submit', async event => {
  event.preventDefault();
  const button = $('convertButton');
  const url = $('shareUrl').value.trim();
  const provider = providerFor(url);

  if (!backendConfigured()) {
    setStatus('error', 'This converter has not been connected to its backend yet.', 'Site owner: edit frontend/config.js and set the deployed Render service URL.');
    return;
  }
  if (!provider) {
    setStatus('error', 'That does not look like a supported public share link.');
    return;
  }

  button.disabled = true;
  const started = Date.now();
  try {
    setStatus('working', 'Starting the converter…', 'The free service may take about a minute to wake after being idle.');
    try {
      await wakeBackend();
    } catch (error) {
      throw new Error('The free converter did not wake up in time. Please try again.');
    }

    setStatus('working', `Scanning the ${provider} conversation…`, 'Long conversations can take one or two minutes because the converter deliberately loads the full shared chat before creating the PDF.');
    const response = await fetchWithTimeout(`${backendUrl}/api/convert`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({
        url,
        student: $('student').value.trim(),
        assignment: $('assignment').value.trim()
      })
    }, 240000);

    if (!response.ok) {
      let message = `Conversion failed (${response.status}).`;
      try { message = (await response.json()).error || message; } catch {}
      throw new Error(message);
    }

    const blob = await response.blob();
    const filename = filenameFromDisposition(response.headers.get('Content-Disposition')) || `${provider} Conversation.pdf`;
    const count = response.headers.get('X-Chat-Message-Count');
    downloadBlob(blob, filename);
    const seconds = Math.round((Date.now() - started) / 1000);
    setStatus('success', 'PDF created and downloaded.', `${provider}${count ? ` · ${count} messages` : ''} · ${seconds} seconds`);
  } catch (error) {
    const message = error?.name === 'AbortError'
      ? 'The conversion took too long and was stopped. Try again, or verify that the share link opens publicly.'
      : (error?.message || 'Conversion failed.');
    setStatus('error', message);
  } finally {
    button.disabled = false;
  }
});

if (!backendConfigured()) {
  setStatus('neutral', 'Setup incomplete: backend URL has not been configured.', 'Site owner: deploy the backend to Render, then update frontend/config.js.');
}
