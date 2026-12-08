import express from 'express';
import { convertShareLink, shutdownBrowser } from './converter.js';
import { outputFilename } from './pdf.js';
import { parseSupportedUrl } from './url-policy.js';

const app = express();
const port = Number(process.env.PORT || 10000);
const maxQueue = Math.max(1, Number(process.env.MAX_QUEUE || 8));
const allowedOrigins = String(process.env.ALLOWED_ORIGINS || 'http://localhost:8000,http://127.0.0.1:8000')
  .split(',').map(s => s.trim()).filter(Boolean);

app.disable('x-powered-by');
app.set('trust proxy', 1);
app.use(express.json({ limit: '20kb' }));

function cors(req, res, next) {
  const origin = req.headers.origin;
  if (!origin) return next();
  if (!allowedOrigins.includes(origin)) {
    return res.status(403).json({ error: 'This website is not authorized to use the converter.' });
  }
  res.setHeader('Access-Control-Allow-Origin', origin);
  res.setHeader('Vary', 'Origin');
  res.setHeader('Access-Control-Allow-Methods', 'GET,POST,OPTIONS');
  res.setHeader('Access-Control-Allow-Headers', 'Content-Type');
  res.setHeader('Access-Control-Expose-Headers', 'Content-Disposition,X-Chat-Provider,X-Chat-Message-Count');
  if (req.method === 'OPTIONS') return res.status(204).end();
  next();
}
app.use(cors);

let tail = Promise.resolve();
let queued = 0;
function runSerial(task) {
  if (queued >= maxQueue) {
    const error = new Error('The free converter is busy. Try again in a few minutes.');
    error.status = 429;
    throw error;
  }
  queued += 1;
  const run = tail.catch(() => {}).then(task);
  tail = run.finally(() => { queued -= 1; });
  return run;
}

app.get('/', (_req, res) => {
  res.json({
    service: 'AI Chat PDF Converter',
    version: '0.1.0',
    status: 'ok',
    providers: ['ChatGPT', 'Claude', 'Gemini', 'Copilot', 'Perplexity'],
    privacy: 'No database. Transcripts are processed in memory and discarded after the PDF response.'
  });
});

app.get('/health', (_req, res) => {
  res.setHeader('Cache-Control', 'no-store');
  res.json({ ok: true, queued, version: '0.1.0' });
});

app.post('/api/convert', async (req, res) => {
  try {
    const { url, student = '', assignment = '' } = req.body || {};
    const parsed = parseSupportedUrl(url);
    if (String(student).length > 120 || String(assignment).length > 160) {
      return res.status(400).json({ error: 'Student name or assignment name is too long.' });
    }

    const result = await runSerial(() => convertShareLink({
      shareUrl: parsed.url,
      student: String(student).trim(),
      assignment: String(assignment).trim()
    }));

    const filename = outputFilename({ student, assignment, transcript: result.transcript });
    res.status(200);
    res.setHeader('Content-Type', 'application/pdf');
    res.setHeader('Cache-Control', 'no-store, private');
    res.setHeader('Content-Disposition', `attachment; filename*=UTF-8''${encodeURIComponent(filename)}`);
    res.setHeader('X-Chat-Provider', result.transcript.provider || parsed.provider);
    res.setHeader('X-Chat-Message-Count', String(result.transcript.messages.length));
    res.end(result.pdf);
  } catch (error) {
    const status = Number(error?.status) || (/unsupported|valid public share|HTTPS|credentials|ports/i.test(error?.message || '') ? 400 : 422);
    const message = error?.message || 'Conversion failed.';
    console.error(`[convert] ${new Date().toISOString()} status=${status} message=${message}`);
    if (!res.headersSent) res.status(status).json({ error: message });
  }
});

app.use((_req, res) => res.status(404).json({ error: 'Not found.' }));

const server = app.listen(port, '0.0.0.0', () => {
  console.log(`AI Chat PDF backend listening on 0.0.0.0:${port}`);
  console.log(`Allowed origins: ${allowedOrigins.join(', ')}`);
});
server.keepAliveTimeout = 65000;
server.headersTimeout = 66000;

async function shutdown(signal) {
  console.log(`${signal}: shutting down`);
  server.close(async () => {
    await shutdownBrowser();
    process.exit(0);
  });
  setTimeout(() => process.exit(1), 10000).unref();
}
process.on('SIGTERM', () => shutdown('SIGTERM'));
process.on('SIGINT', () => shutdown('SIGINT'));
