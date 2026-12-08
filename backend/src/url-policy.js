const PROVIDERS = [
  {
    name: 'ChatGPT',
    hosts: new Set(['chatgpt.com', 'chat.openai.com']),
    validPath: path => /^\/share\/[A-Za-z0-9_-]+\/?$/.test(path)
  },
  {
    name: 'Claude',
    hosts: new Set(['claude.ai']),
    validPath: path => /^\/share\/[A-Za-z0-9-]+\/?$/.test(path)
  },
  {
    name: 'Gemini',
    hosts: new Set(['gemini.google.com', 'share.gemini.google']),
    validPath: path => /^\/share\/[A-Za-z0-9_-]+\/?$/.test(path) || /^\/[A-Za-z0-9_-]+\/?$/.test(path)
  },
  {
    name: 'Gemini',
    hosts: new Set(['g.co']),
    validPath: path => /^\/gemini\/share\/[A-Za-z0-9_-]+\/?$/.test(path)
  },
  {
    name: 'Copilot',
    hosts: new Set(['copilot.microsoft.com']),
    validPath: path => /^\/shares\/(?:pages\/)?[A-Za-z0-9_-]+\/?$/.test(path)
  },
  {
    name: 'Perplexity',
    hosts: new Set(['perplexity.ai', 'www.perplexity.ai']),
    validPath: path => /^\/search\/.+/.test(path)
  }
];

const FINAL_HOSTS = new Set([
  'chatgpt.com', 'chat.openai.com', 'claude.ai', 'gemini.google.com',
  'share.gemini.google', 'copilot.microsoft.com', 'perplexity.ai', 'www.perplexity.ai'
]);

export function parseSupportedUrl(value) {
  let url;
  try { url = new URL(String(value || '').trim()); }
  catch { throw new Error('Enter a valid public share URL.'); }

  if (url.protocol !== 'https:') throw new Error('The share link must use HTTPS.');
  if (url.username || url.password) throw new Error('Links containing embedded credentials are not allowed.');
  if (url.port && url.port !== '443') throw new Error('Custom URL ports are not allowed.');

  const host = url.hostname.toLowerCase();
  const match = PROVIDERS.find(p => p.hosts.has(host) && p.validPath(url.pathname));
  if (!match) {
    throw new Error('Unsupported link. Use a public ChatGPT, Claude, Gemini, Microsoft Copilot, or Perplexity share link.');
  }
  url.hash = '';
  return { url: url.href, provider: match.name };
}

export function isAllowedFinalUrl(value) {
  try {
    const u = new URL(value);
    return u.protocol === 'https:' && FINAL_HOSTS.has(u.hostname.toLowerCase());
  } catch {
    return false;
  }
}
