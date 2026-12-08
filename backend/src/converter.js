import fs from 'node:fs/promises';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { chromium } from 'playwright';
import { buildPdfHtml } from './pdf.js';
import { isAllowedFinalUrl } from './url-policy.js';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const extractorPath = path.join(__dirname, 'provider-extractor.js');
const extractorSource = await fs.readFile(extractorPath, 'utf8');

let browserPromise = null;
let completedJobs = 0;
const restartEvery = Math.max(1, Number(process.env.BROWSER_RESTART_EVERY || 8));

function timeoutPromise(ms, message) {
  return new Promise((_, reject) => setTimeout(() => reject(new Error(message)), ms));
}

async function launchBrowser() {
  return chromium.launch({
    headless: true,
    args: [
      '--disable-dev-shm-usage',
      '--disable-gpu',
      '--no-sandbox',
      '--disable-setuid-sandbox',
      '--disable-background-networking',
      '--disable-component-update',
      '--disable-default-apps',
      '--disable-extensions'
    ]
  });
}

async function getBrowser() {
  if (!browserPromise) {
    browserPromise = launchBrowser().catch(error => {
      browserPromise = null;
      throw error;
    });
  }
  const browser = await browserPromise;
  if (!browser.isConnected()) {
    browserPromise = launchBrowser();
    return browserPromise;
  }
  return browser;
}

async function recycleBrowserIfNeeded() {
  completedJobs += 1;
  if (completedJobs % restartEvery !== 0 || !browserPromise) return;
  try { (await browserPromise).close(); } catch {}
  browserPromise = null;
}

async function extractTranscript(context, shareUrl) {
  const page = await context.newPage();
  await page.addInitScript({ content: extractorSource });
  page.setDefaultTimeout(20000);
  page.setDefaultNavigationTimeout(50000);

  await page.route('**/*', async route => {
    const type = route.request().resourceType();
    if (type === 'image' || type === 'media') return route.abort();
    return route.continue();
  });

  try {
    await page.goto(shareUrl, { waitUntil: 'domcontentloaded', timeout: 50000 });
    await page.waitForTimeout(900);

    const finalUrl = page.url();
    if (!isAllowedFinalUrl(finalUrl)) {
      throw new Error('The share link redirected to an unsupported or sign-in-only page. Make sure the conversation is publicly shared.');
    }

    const capture = await Promise.race([
      page.evaluate(() => globalThis.classroomChatCapture()),
      timeoutPromise(165000, 'The conversation scan timed out before the full public chat could be captured.')
    ]);

    if (!capture?.ok) throw new Error(capture?.error || 'The conversation could not be captured.');
    if (!capture?.transcript?.messages?.length) throw new Error('No conversation messages were found.');
    return capture.transcript;
  } finally {
    await page.close().catch(() => {});
  }
}

async function renderPdf(context, payload) {
  const page = await context.newPage();
  try {
    const html = buildPdfHtml(payload);
    await page.setContent(html, { waitUntil: 'load', timeout: 30000 });
    await Promise.race([
      page.evaluate(() => document.fonts?.ready || Promise.resolve()),
      new Promise(resolve => setTimeout(resolve, 1200))
    ]);
    await page.waitForTimeout(150);
    return await page.pdf({
      format: 'Letter',
      printBackground: true,
      preferCSSPageSize: true,
      displayHeaderFooter: false
    });
  } finally {
    await page.close().catch(() => {});
  }
}

export async function convertShareLink({ shareUrl, student, assignment }) {
  const browser = await getBrowser();
  const context = await browser.newContext({
    viewport: { width: 1280, height: 1400 },
    locale: 'en-US',
    serviceWorkers: 'block',
    javaScriptEnabled: true
  });

  try {
    const transcript = await extractTranscript(context, shareUrl);
    const pdf = await renderPdf(context, { student, assignment, transcript });
    return { transcript, pdf };
  } finally {
    await context.close().catch(() => {});
    await recycleBrowserIfNeeded();
  }
}

export async function shutdownBrowser() {
  if (!browserPromise) return;
  try { (await browserPromise).close(); } catch {}
  browserPromise = null;
}
