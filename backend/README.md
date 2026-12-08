# Backend

Node + Playwright service for AI Chat → PDF.

## Local test

```bash
npm install
ALLOWED_ORIGINS=http://localhost:8000 npm start
```

The service listens on `PORT` (default `10000`).

Endpoints:
- `GET /health`
- `POST /api/convert`

The converter accepts only known public-share URL patterns for ChatGPT, Claude, Gemini, Microsoft Copilot, and Perplexity. It does not provide a general-purpose URL fetch endpoint.
