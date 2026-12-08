# Deploy the AI ChatLog to PDF Converter

The static converter page is in `ai-chat-pdf/`. The Node.js/Playwright backend is in `backend/`. Existing website files are unchanged.

1. In Render, create a new Blueprint connected to `jdkautz4/jdkautz4.github.io`. Select the branch containing these files until they are merged into main.
2. Use the root `render.yaml`. It specifies the free plan, the `backend` build directory, and `ALLOWED_ORIGINS=https://jdkautz4.github.io`. Review Render availability and pricing before creating the service.
3. Wait for deployment and check `https://YOUR-SERVICE.onrender.com/health` for `ok: true`.
4. Set `backendUrl` in `ai-chat-pdf/config.js` to the actual HTTPS service URL, with no trailing slash.
5. Merge the integration into the branch published by GitHub Pages. The expected page URL is `https://jdkautz4.github.io/ai-chat-pdf/`.
6. Test public shares for each supported provider and one long conversation before distributing the link. Check invalid links, code blocks, and a cold backend start too.

Current verification: all packaged JavaScript files pass `node --check`. Live provider extraction, Docker build, PDF output, and Render deployment have not yet been tested. The backend URL remains a placeholder until the service is created.

Public share URLs can expose conversations to anyone who has the link. Only submit conversations intended for sharing.
