// Classroom Chat Batch PDF extractor v0.4.0.
// Full-transcript capture is performed by actively hydrating and sweeping the
// provider's real scroll container. This is intentionally DOM-based: modern AI
// chat UIs virtualize long conversations, so a single DOM snapshot is incomplete.
(() => {
  const providers = {
    'chatgpt.com': {name:'ChatGPT', kind:'chatgpt'},
    'chat.openai.com': {name:'ChatGPT', kind:'chatgpt'},
    'claude.ai': {name:'Claude', kind:'claude'},
    'gemini.google.com': {name:'Gemini', kind:'gemini'},
    'share.gemini.google': {name:'Gemini', kind:'gemini'},
    'copilot.microsoft.com': {name:'Copilot', kind:'copilot'},
    'www.perplexity.ai': {name:'Perplexity', kind:'perplexity'},
    'perplexity.ai': {name:'Perplexity', kind:'perplexity'}
  };

  const delay = ms => new Promise(resolve => setTimeout(resolve, ms));

  function escapeHtml(value) {
    return String(value ?? '')
      .replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;')
      .replace(/"/g,'&quot;').replace(/'/g,'&#39;');
  }

  function inlineMarkup(value) {
    let s = escapeHtml(value);
    s = s.replace(/`([^`\n]+)`/g,'<code>$1</code>');
    s = s.replace(/\*\*([^*\n][\s\S]*?[^*\n]|[^*\n])\*\*/g,'<strong>$1</strong>');
    s = s.replace(/__([^_\n][\s\S]*?[^_\n]|[^_\n])__/g,'<strong>$1</strong>');
    s = s.replace(/\[([^\]\n]+)\]\((https?:\/\/[^\s)]+)\)/g,(_m,label,url)=>`<a href="${escapeHtml(url)}">${label}</a>`);
    return s;
  }

  function textToHtml(text) {
    text = String(text ?? '').replace(/\r\n?/g,'\n').trim();
    if (!text) return '';
    const lines = text.split('\n');
    const out = [];
    let i = 0;
    const flushParagraph = buffer => {
      if (!buffer.length) return;
      out.push(`<p>${buffer.map(inlineMarkup).join('<br>')}</p>`);
      buffer.length = 0;
    };
    const paragraph = [];
    while (i < lines.length) {
      const line = lines[i];
      if (/^\s*```/.test(line)) {
        flushParagraph(paragraph);
        const language = line.trim().slice(3).trim();
        const code = [];
        i++;
        while (i < lines.length && !/^\s*```/.test(lines[i])) { code.push(lines[i]); i++; }
        if (i < lines.length) i++;
        out.push(`<pre><code${language ? ` data-language="${escapeHtml(language)}"` : ''}>${escapeHtml(code.join('\n'))}</code></pre>`);
        continue;
      }
      if (!line.trim()) { flushParagraph(paragraph); i++; continue; }
      const heading = line.match(/^\s*(#{1,6})\s+(.+)$/);
      if (heading) {
        flushParagraph(paragraph);
        const level = Math.min(6,heading[1].length);
        out.push(`<h${level}>${inlineMarkup(heading[2].trim())}</h${level}>`);
        i++; continue;
      }
      if (/^\s*>\s?/.test(line)) {
        flushParagraph(paragraph);
        const quoted = [];
        while (i < lines.length && /^\s*>\s?/.test(lines[i])) { quoted.push(lines[i].replace(/^\s*>\s?/,'')); i++; }
        out.push(`<blockquote><p>${quoted.map(inlineMarkup).join('<br>')}</p></blockquote>`);
        continue;
      }
      if (/^\s*[-*+]\s+/.test(line)) {
        flushParagraph(paragraph);
        const items = [];
        while (i < lines.length && /^\s*[-*+]\s+/.test(lines[i])) { items.push(lines[i].replace(/^\s*[-*+]\s+/,'')); i++; }
        out.push(`<ul>${items.map(x=>`<li>${inlineMarkup(x)}</li>`).join('')}</ul>`);
        continue;
      }
      if (/^\s*\d+[.)]\s+/.test(line)) {
        flushParagraph(paragraph);
        const items = [];
        while (i < lines.length && /^\s*\d+[.)]\s+/.test(lines[i])) { items.push(lines[i].replace(/^\s*\d+[.)]\s+/,'')); i++; }
        out.push(`<ol>${items.map(x=>`<li>${inlineMarkup(x)}</li>`).join('')}</ol>`);
        continue;
      }
      if (/^\s*(?:---+|___+|\*\*\*+)\s*$/.test(line)) {
        flushParagraph(paragraph); out.push('<hr>'); i++; continue;
      }
      paragraph.push(line); i++;
    }
    flushParagraph(paragraph);
    return out.join('');
  }

  function cleanText(value) {
    return String(value ?? '')
      .replace(/\u00a0/g,' ')
      .replace(/[ \t]+\n/g,'\n')
      .replace(/\n{3,}/g,'\n\n')
      .trim();
  }

  function normalized(value) {
    return cleanText(value).replace(/\s+/g,' ').trim();
  }

  // Gemini currently exposes the prompt both in a visual text node and in an
  // accessibility/wrapper node on some share pages. Collapse an exact repeated
  // block inside a *single* message without globally removing legitimate repeats.
  function collapseRepeatedBlock(text) {
    text = cleanText(text);
    if (!text) return '';
    const lines = text.split('\n').map(s=>s.trim()).filter(Boolean);
    if (lines.length >= 2 && lines.length % 2 === 0) {
      const half = lines.length / 2;
      const a = lines.slice(0,half).join('\n');
      const b = lines.slice(half).join('\n');
      if (normalized(a) === normalized(b)) return a;
    }
    const n = normalized(text);
    if (n.length >= 8) {
      for (let split=1; split<text.length; split++) {
        if (!/\s/.test(text[split-1]||'') && !/\s/.test(text[split]||'')) continue;
        const a=cleanText(text.slice(0,split)), b=cleanText(text.slice(split));
        if (a && normalized(a)===normalized(b)) return a;
      }
    }
    return text;
  }

  function cleanNodeText(node) {
    if (!node) return '';
    return collapseRepeatedBlock(node.innerText || node.textContent || '');
  }

  function deepQueryAll(root, selector) {
    const found=[]; const seen=new Set();
    function visit(scope) {
      let nodes=[];
      try { nodes=[...scope.querySelectorAll(selector)]; } catch { nodes=[]; }
      for (const node of nodes) if (!seen.has(node)) { seen.add(node); found.push(node); }
      let elements=[];
      try { elements=[...scope.querySelectorAll('*')]; } catch { elements=[]; }
      for (const el of elements) if (el.shadowRoot) visit(el.shadowRoot);
    }
    visit(root); return found;
  }

  function deepFirst(root, selectors) {
    for (const selector of String(selectors).split(',').map(s=>s.trim()).filter(Boolean)) {
      const hit=deepQueryAll(root,selector)[0]; if (hit) return hit;
    }
    return null;
  }

  function composedParent(node) {
    if (!node) return null;
    if (node.parentElement) return node.parentElement;
    const root=node.getRootNode?.();
    return root?.host || null;
  }

  function outermost(nodes, _roleSelector) {
    const set=new Set(nodes);
    return nodes.filter(node=>{
      let p=composedParent(node);
      while (p) {
        if (set.has(p)) return false;
        p=composedParent(p);
      }
      return true;
    });
  }

  function documentOrder(a,b) {
    if (a===b) return 0;
    try {
      const pos=a.compareDocumentPosition(b);
      if (pos & Node.DOCUMENT_POSITION_FOLLOWING) return -1;
      if (pos & Node.DOCUMENT_POSITION_PRECEDING) return 1;
    } catch {}
    return 0;
  }

  function isScrollable(el) {
    if (!(el instanceof Element)) return false;
    let style;
    try { style=getComputedStyle(el); } catch { return false; }
    return /(auto|scroll|overlay)/.test(style.overflowY || '') && el.scrollHeight > el.clientHeight + 80;
  }

  function isDocumentScroller(scroller) {
    return !scroller || scroller===document.scrollingElement || scroller===document.documentElement || scroller===document.body;
  }

  function scrollState(scroller) {
    if (isDocumentScroller(scroller)) {
      const root=document.scrollingElement || document.documentElement;
      return {
        top:root.scrollTop || window.scrollY || 0,
        height:Math.max(root.scrollHeight,document.body?.scrollHeight||0),
        client:Math.max(window.innerHeight||0,root.clientHeight||0,500),
        set(value){ window.scrollTo(0,Math.max(0,value)); }
      };
    }
    return {
      top:scroller.scrollTop,
      height:scroller.scrollHeight,
      client:Math.max(scroller.clientHeight,300),
      set(value){ scroller.scrollTop=Math.max(0,value); }
    };
  }

  function messagePosition(node, scroller) {
    if (!node?.getBoundingClientRect) return Number.POSITIVE_INFINITY;
    const rect=node.getBoundingClientRect();
    if (isDocumentScroller(scroller)) {
      const s=scrollState(scroller);
      return Math.max(0,rect.top+s.top);
    }
    const sr=scroller.getBoundingClientRect();
    return Math.max(0,rect.top-sr.top+scroller.scrollTop);
  }

  function findScroller(messageNodes) {
    for (const node of messageNodes) {
      let el=composedParent(node);
      while (el && el!==document.body && el!==document.documentElement) {
        if (isScrollable(el)) return el;
        el=composedParent(el);
      }
    }
    const candidates=[];
    for (const el of deepQueryAll(document,'*')) if (isScrollable(el)) candidates.push(el);
    candidates.sort((a,b)=>(b.scrollHeight-b.clientHeight)-(a.scrollHeight-a.clientHeight));
    return candidates[0] || document.scrollingElement || document.documentElement;
  }

  async function settle(scroller,{checks=3,interval=180,max=12}={}) {
    let stable=0, last='';
    for (let i=0;i<max;i++) {
      await delay(interval);
      const s=scrollState(scroller);
      const snap=`${Math.round(s.top)}:${s.height}:${s.client}`;
      if (snap===last) stable++; else stable=0;
      last=snap;
      if (stable>=checks) break;
    }
  }

  function chatgptTurnNumber(node) {
    const testid=node?.getAttribute?.('data-testid')||'';
    const match=testid.match(/conversation-turn-(\d+)/);
    return match ? Number(match[1]) : null;
  }

  function chatgptShells() {
    // Current ChatGPT keeps persistent turn shells in the DOM even when the
    // expensive message body inside a shell is temporarily unmounted.
    const selectors=[
      'section[data-testid^="conversation-turn-"][data-turn]',
      'section[data-turn][data-testid^="conversation-turn-"]',
      '[data-testid^="conversation-turn-"][data-turn]',
      'article[data-testid^="conversation-turn-"]'
    ];
    for (const selector of selectors) {
      const nodes=[...document.querySelectorAll(selector)].filter(node=>{
        const role=(node.getAttribute('data-turn')||node.querySelector?.('[data-message-author-role]')?.getAttribute('data-message-author-role')||'').toLowerCase();
        return role==='user'||role==='assistant';
      });
      if (nodes.length) {
        return nodes.sort((a,b)=>{
          const an=chatgptTurnNumber(a), bn=chatgptTurnNumber(b);
          if (Number.isFinite(an)&&Number.isFinite(bn)&&an!==bn) return an-bn;
          return documentOrder(a,b);
        });
      }
    }
    return [];
  }

  function chatgptNodes() {
    const shells=chatgptShells();
    if (shells.length) return shells;
    const nodes=[...document.querySelectorAll('[data-message-author-role="user"],[data-message-author-role="assistant"]')];
    return outermost(nodes,'[data-message-author-role="user"],[data-message-author-role="assistant"]').sort(documentOrder);
  }

  function chatgptRole(node) {
    return (node?.getAttribute?.('data-turn') ||
      node?.getAttribute?.('data-message-author-role') ||
      node?.querySelector?.('[data-message-author-role]')?.getAttribute('data-message-author-role') ||
      '').toLowerCase();
  }

  function chatgptContentRoot(node,role) {
    const roleNode=node?.matches?.(`[data-message-author-role="${role}"]`)
      ? node
      : node?.querySelector?.(`[data-message-author-role="${role}"]`) || node;
    const selectors=role==='assistant'
      ? ['[data-message-content]','.markdown','.prose','[class*="markdown"]']
      : ['[data-message-content]','.whitespace-pre-wrap','[class*="whitespace-pre-wrap"]'];
    for (const selector of selectors) {
      const hit=roleNode?.matches?.(selector) ? roleNode : roleNode?.querySelector?.(selector);
      if (hit) return hit;
    }
    return roleNode;
  }

  function cleanContentNode(root) {
    if (!root) return '';
    const clone=root.cloneNode(true);
    try {
      clone.querySelectorAll(
        'button,nav,textarea,[role="button"],[contenteditable="true"],' +
        '[data-testid*="copy"],[data-testid*="feedback"],[data-testid*="branch"],svg,' +
        '.sr-only,.visually-hidden,.cdk-visually-hidden'
      ).forEach(n=>n.remove());
    } catch {}
    return collapseRepeatedBlock(clone.innerText || clone.textContent || '');
  }

  function stableAttr(node, attrs) {
    for (const attr of attrs) {
      const value=node?.getAttribute?.(attr); if (value) return `${attr}:${value}`;
    }
    return '';
  }

  function closestComposed(node, selector) {
    let p=node;
    while (p) {
      if (p.matches?.(selector)) return p;
      p=composedParent(p);
    }
    return null;
  }

  function chatgptRead() {
    const out=[];
    for (const node of chatgptNodes()) {
      const role=chatgptRole(node);
      if (!['user','assistant'].includes(role)) continue;
      const root=chatgptContentRoot(node,role);
      const text=cleanContentNode(root); if (!text) continue;
      const turn=closestComposed(node,'[data-turn-id],[data-testid^="conversation-turn-"]') || node;
      const stable=stableAttr(turn,['data-turn-id','data-testid','data-message-id','data-message-uuid','id']) ||
        stableAttr(node,['data-message-id','data-message-uuid','id']);
      const orderHint=chatgptTurnNumber(turn);
      out.push({role,text,node:turn,stableId:stable?`chatgpt:${stable}:${role}`:'',orderHint});
    }
    return out;
  }


  function chatgptShareIdFromLocation() {
    const parts=location.pathname.split('/').filter(Boolean);
    const idx=parts.indexOf('share');
    return idx>=0 ? (parts[idx+1]||'') : '';
  }

  function chatgptApiPartText(value) {
    if (typeof value==='string') return value;
    if (Array.isArray(value)) return value.map(chatgptApiPartText).filter(Boolean).join('\n');
    if (!value || typeof value!=='object') return '';
    const type=String(value.content_type||value.type||'').toLowerCase();
    if (/image|audio|video|asset_pointer|file/.test(type)) return '';
    if (typeof value.text==='string') return value.text;
    if (typeof value.content==='string') return value.content;
    if (Array.isArray(value.parts)) return value.parts.map(chatgptApiPartText).filter(Boolean).join('\n');
    return '';
  }

  function chatgptApiVisibleText(message) {
    if (!message || !['user','assistant'].includes(message.author?.role)) return '';
    if (message.metadata?.is_visually_hidden_from_conversation || message.metadata?.is_redacted) return '';
    if (message.recipient && message.recipient!=='all') return '';
    const type=String(message.content?.content_type||'').toLowerCase();
    if (['model_editable_context','thoughts','reasoning','reasoning_recap','computer_initialize_state','computer_output'].includes(type)) return '';
    // Unknown content types are allowed only when they actually expose readable text.
    let text='';
    const parts=message.content?.parts;
    if (Array.isArray(parts)) text=parts.map(chatgptApiPartText).filter(Boolean).join('\n');
    if (!text) text=chatgptApiPartText(message.content);
    return cleanText(text);
  }

  function chatgptApiNodesFromMapping(data) {
    const mapping=data?.mapping;
    const current=data?.current_node;
    if (!mapping || typeof mapping!=='object' || !current || !mapping[current]) return [];
    const reversed=[]; const seen=new Set(); let id=current;
    for (let guard=0; id && guard<20000; guard++) {
      if (seen.has(id)) break;
      seen.add(id);
      const node=mapping[id]; if (!node) break;
      reversed.push(node);
      id=node.parent || null;
    }
    return reversed.reverse();
  }

  function chatgptApiNodesFromLinear(data) {
    return Array.isArray(data?.linear_conversation) ? data.linear_conversation : [];
  }

  function chatgptApiMessagesFromNodes(nodes) {
    const raw=[];
    for (const node of nodes) {
      const message=node?.message; if (!message) continue;
      const role=message.author?.role;
      const text=chatgptApiVisibleText(message);
      if (!text || !['user','assistant'].includes(role)) continue;
      raw.push({role,text,messageId:message.id||node?.id||'',turnExchangeId:message.metadata?.turn_exchange_id||''});
    }
    const out=[];
    for (const item of raw) {
      const prev=out[out.length-1];
      // ChatGPT often emits a visible commentary/preamble and a visible final answer
      // as separate assistant messages inside one conversational turn. Tool/system
      // records between them are filtered above, so adjacent assistant chunks belong
      // together in the transcript.
      if (item.role==='assistant' && prev?.role==='assistant') {
        if (normalized(prev.text)!==normalized(item.text)) prev.text=`${prev.text}\n\n${item.text}`.trim();
        continue;
      }
      if (item.role==='user' && prev?.role==='user' && normalized(prev.text)===normalized(item.text)) continue;
      out.push({role:item.role,text:item.text});
    }
    return out;
  }

  function chatgptApiCandidateScore(messages) {
    const users=messages.filter(m=>m.role==='user').length;
    const assistants=messages.filter(m=>m.role==='assistant').length;
    const chars=messages.reduce((n,m)=>n+normalized(m.text).length,0);
    // Prioritize number of complete conversational turns, then total content.
    return Math.min(users,assistants)*1e9 + users*1e7 + assistants*1e6 + messages.length*1e4 + chars;
  }

  function chatgptEpochToIso(value) {
    const n=Number(value);
    if (!Number.isFinite(n) || n<=0) return null;
    const ms=n>1e12?n:n*1000;
    const d=new Date(ms);
    return Number.isNaN(d.getTime())?null:d.toISOString();
  }

  async function captureChatgptShareData(a) {
    const id=chatgptShareIdFromLocation();
    if (!id || !/^[A-Za-z0-9_-]{8,}$/.test(id)) return null;
    const controller=new AbortController();
    const timer=setTimeout(()=>controller.abort(),25000);
    try {
      const response=await fetch(`https://chatgpt.com/backend-api/share/${encodeURIComponent(id)}`,{
        method:'GET',cache:'no-store',credentials:'omit',signal:controller.signal,
        headers:{Accept:'application/json'}
      });
      if (!response.ok) throw new Error(`ChatGPT public share data returned HTTP ${response.status}.`);
      const data=await response.json();
      const mapped=chatgptApiMessagesFromNodes(chatgptApiNodesFromMapping(data));
      const linear=chatgptApiMessagesFromNodes(chatgptApiNodesFromLinear(data));
      // mapping + current_node is the authoritative selected branch.
      // linear_conversation is retained only as a compatibility fallback.
      const mappedUsers=mapped.filter(m=>m.role==='user').length;
      const mappedAssistants=mapped.filter(m=>m.role==='assistant').length;
      const linearUsers=linear.filter(m=>m.role==='user').length;
      const linearAssistants=linear.filter(m=>m.role==='assistant').length;
      let best=null;
      if (mappedUsers && mappedAssistants) best={name:'mapping-current-branch',messages:mapped};
      else if (linearUsers && linearAssistants) best={name:'linear-conversation',messages:linear};
      if (!best) throw new Error('ChatGPT public share data did not contain readable conversation messages.');
      const users=best.messages.filter(m=>m.role==='user').length;
      const assistants=best.messages.filter(m=>m.role==='assistant').length;
      if (!users || !assistants) throw new Error(`ChatGPT public share data contained ${users} student prompts and ${assistants} AI responses.`);
      return {
        title:data.title || a.title(),
        messages:best.messages,
        captureMethod:`chatgpt-share-data-${best.name}`,
        snapshotUpdatedAt:chatgptEpochToIso(data.update_time || data.create_time),
        diagnostic:{mappingNodes:Object.keys(data.mapping||{}).length,linearNodes:Array.isArray(data.linear_conversation)?data.linear_conversation.length:0}
      };
    } finally { clearTimeout(timer); }
  }

  function claudeTurnNodes() {
    // Claude's current turn wrapper is more reliable than independently
    // collecting the user and assistant descendants. Using the wrapper keeps
    // each role attached to its real position in the conversation.
    let turns=[...document.querySelectorAll('div[data-test-render-count]')]
      .filter(turn=>turn.querySelector('[data-testid="user-message"]') || turn.querySelector('.font-claude-response,[data-is-streaming],.standard-markdown'));
    if (turns.length) return turns.sort(documentOrder);

    // Shared-chat fallback: find the flat list container that holds alternating
    // user/assistant sibling divs and return those direct children.
    const roles=[...document.querySelectorAll('[data-testid="user-message"],.font-claude-response')];
    if (!roles.length) return [];
    let container=roles[0].parentElement;
    while (container && !roles.every(node=>container.contains(node))) container=container.parentElement;
    if (!container) return [];
    return [...container.children].filter(child=>child.querySelector?.('[data-testid="user-message"],.font-claude-response')).sort(documentOrder);
  }

  function claudeAssistantText(turn) {
    const blocks=[...turn.querySelectorAll('.standard-markdown')];
    if (blocks.length) {
      const texts=[];
      for (const block of blocks) {
        const text=cleanContentNode(block);
        if (text && !texts.some(t=>normalized(t)===normalized(text))) texts.push(text);
      }
      if (texts.length) return texts.join('\n\n');
    }
    const root=turn.querySelector('.font-claude-response,[data-is-streaming]') || turn;
    return cleanContentNode(root).replace(/^Claude responded:?\s*/i,'').trim();
  }

  function claudeRead() {
    const out=[];
    for (const turn of claudeTurnNodes()) {
      const user=turn.querySelector?.('[data-testid="user-message"]');
      const assistant=turn.querySelector?.('.font-claude-response,[data-is-streaming],.standard-markdown');
      let role='', text='';
      if (user) { role='user'; text=cleanContentNode(user).replace(/^You said:?\s*/i,'').trim(); }
      else if (assistant) { role='assistant'; text=claudeAssistantText(turn); }
      if (!role || !text) continue;

      // Do not use data-test-render-count as an identity: it is a render marker,
      // not a guaranteed conversation index. Prefer real ids when present and
      // otherwise let the scroll harvester use content + absolute position.
      const stable=stableAttr(turn,['data-message-id','data-message-uuid','id']);
      out.push({role,text,node:turn,stableId:stable?`claude:${stable}:${role}`:'',orderHint:null});
    }
    return out;
  }

  function geminiAssistantText(turn) {
    // Prefer the actual markdown/model body; response-container can include UI labels.
    const blocks=deepQueryAll(turn,'.markdown.markdown-main-panel, .model-response-text');
    if (blocks.length) {
      const texts=[];
      for (const block of blocks) {
        const text=cleanContentNode(block);
        if (text && !texts.some(t=>normalized(t)===normalized(text))) texts.push(text);
      }
      if (texts.length) return texts.join('\n\n');
    }
    const root=deepFirst(turn,'message-content,model-response,response-container');
    return cleanContentNode(root||turn).replace(/^(?:Gemini|Google Gemini) (?:said|responded):?\s*/i,'').trim();
  }

  function geminiUserText(turn) {
    // .query-text is intentionally first: selecting the wider user-query wrapper can
    // include the same prompt twice (visual text + accessibility copy).
    const root=deepFirst(turn,'.query-text,user-query-content,.query-content,user-query');
    return collapseRepeatedBlock(cleanContentNode(root||turn).replace(/^You said:?\s*/i,'').trim());
  }

  function geminiRead() {
    const turns=deepQueryAll(document,'share-turn-viewer').sort(documentOrder);
    const out=[];
    if (turns.length) {
      turns.forEach((turn,localIndex)=>{
        const stable=stableAttr(turn,['data-turn-id','data-index','data-id','id']);
        const u=geminiUserText(turn);
        const a=geminiAssistantText(turn);
        if (u) out.push({role:'user',text:u,node:turn,stableId:stable?`gemini:${stable}:user`:'',orderHint:null,subOrder:0,localIndex});
        if (a) out.push({role:'assistant',text:a,node:turn,stableId:stable?`gemini:${stable}:assistant`:'',orderHint:null,subOrder:1,localIndex});
      });
      return out;
    }
    let users=deepQueryAll(document,'user-query');
    let assistants=deepQueryAll(document,'message-content,model-response,response-container');
    users=outermost(users,'user-query'); assistants=outermost(assistants,'message-content,model-response,response-container');
    return [...users.map(node=>({node,role:'user'})),...assistants.map(node=>({node,role:'assistant'}))]
      .sort((a,b)=>documentOrder(a.node,b.node))
      .map(({node,role})=>({role,text:role==='user'?geminiUserText(node):geminiAssistantText(node),node,stableId:'',orderHint:null}))
      .filter(m=>m.text);
  }


  // ---------------------------------------------------------------------------
  // Microsoft Copilot public shares
  // Current public share pages expose a structured conversation endpoint at
  // /c/api/conversations/shares/<share-id>. Prefer that over DOM scraping so
  // long Copilot chats retain exact ordering and citations.
  // ---------------------------------------------------------------------------
  function copilotShareIdFromLocation() {
    const parts=location.pathname.split('/').filter(Boolean);
    const sharesIndex=parts.indexOf('shares');
    if (sharesIndex<0) return '';
    if (parts[sharesIndex+1]==='pages') return parts[sharesIndex+2]||'';
    return parts[sharesIndex+1]||'';
  }

  function copilotRole(author) {
    const a=String(author||'').toLowerCase();
    if (['human','user'].includes(a)) return 'user';
    if (['ai','assistant','copilot'].includes(a)) return 'assistant';
    return '';
  }

  function copilotContentText(entry) {
    if (typeof entry==='string') return {kind:'text',text:entry};
    if (!entry || typeof entry!=='object') return null;
    const type=String(entry.type||'').toLowerCase();
    if (type==='citation') {
      const title=cleanText(entry.title||''); const url=cleanText(entry.url||'');
      if (url) return {kind:'citation',title:title||url,url};
      return null;
    }
    if (typeof entry.text==='string' && entry.text.trim()) return {kind:'text',text:entry.text};
    if (typeof entry.content==='string' && entry.content.trim()) return {kind:'text',text:entry.content};
    if (Array.isArray(entry.parts)) {
      const text=entry.parts.map(x=>typeof x==='string'?x:(x?.text||'')).filter(Boolean).join('\n');
      if (text.trim()) return {kind:'text',text};
    }
    return null;
  }

  function copilotMessagesFromPayload(data) {
    const raw=Array.isArray(data?.messages)?data.messages:[];
    const out=[];
    for (const msg of raw) {
      const role=copilotRole(msg?.author); if (!role) continue;
      const parts=[]; const citations=[];
      const content=Array.isArray(msg?.content)?msg.content:[msg?.content].filter(Boolean);
      for (const entry of content) {
        const n=copilotContentText(entry); if (!n) continue;
        if (n.kind==='citation') citations.push(n); else parts.push(n.text);
      }
      let text=cleanText(parts.join('\n\n'));
      if (role==='assistant' && citations.length) {
        const dedup=[]; const seen=new Set();
        for (const c of citations) {
          const key=`${c.title}\u0000${c.url}`; if (seen.has(key)) continue;
          seen.add(key); dedup.push(c);
        }
        if (dedup.length) text=`${text}${text?'\n\n':''}Sources:\n${dedup.map(c=>`- [${c.title}](${c.url})`).join('\n')}`;
      }
      if (!text) continue;
      const prev=out[out.length-1];
      if (role==='assistant' && prev?.role==='assistant') prev.text=`${prev.text}\n\n${text}`.trim();
      else if (!(role==='user' && prev?.role==='user' && normalized(prev.text)===normalized(text))) out.push({role,text});
    }
    return out;
  }

  async function captureCopilotShareData(a) {
    const id=copilotShareIdFromLocation();
    if (!id) return null;
    const controller=new AbortController();
    const timer=setTimeout(()=>controller.abort(),25000);
    try {
      const response=await fetch(`${location.origin}/c/api/conversations/shares/${encodeURIComponent(id)}`,{
        method:'GET',cache:'no-store',credentials:'include',signal:controller.signal,
        headers:{Accept:'application/json'}
      });
      if (!response.ok) throw new Error(`Copilot public share data returned HTTP ${response.status}.`);
      const data=await response.json();
      const messages=copilotMessagesFromPayload(data);
      const users=messages.filter(m=>m.role==='user').length;
      const assistants=messages.filter(m=>m.role==='assistant').length;
      if (!users || !assistants) throw new Error(`Copilot public share data contained ${users} student prompts and ${assistants} Copilot responses.`);
      return {
        title:cleanText(data?.conversationTitle||data?.title||'') || a.title(),
        messages,
        captureMethod:'copilot-share-data',
        snapshotUpdatedAt:null
      };
    } finally { clearTimeout(timer); }
  }

  // DOM fallback for Copilot in case Microsoft temporarily changes or gates the
  // share endpoint. This is intentionally conservative: partial transcripts are
  // rejected later by the common role-count validation.
  function copilotRead() {
    const items=[];
    const userSelectors='[data-testid*="user-message" i],[data-content="user-message"], [class*="user-message" i]';
    const assistantSelectors='[data-testid*="assistant-message" i],[data-content="assistant-message"], [class*="assistant-message" i]';
    for (const node of [...document.querySelectorAll(userSelectors)]) {
      const text=cleanContentNode(node); if (text) items.push({role:'user',text,node,stableId:stableAttr(node,['data-message-id','data-testid','id']),orderHint:null});
    }
    for (const node of [...document.querySelectorAll(assistantSelectors)]) {
      const text=cleanContentNode(node); if (text) items.push({role:'assistant',text,node,stableId:stableAttr(node,['data-message-id','data-testid','id']),orderHint:null});
    }
    return outermost(items.map(x=>x.node),userSelectors+','+assistantSelectors).length
      ? items.sort((a,b)=>documentOrder(a.node,b.node)) : items;
  }

  // ---------------------------------------------------------------------------
  // Perplexity public threads
  // Perplexity lazily renders thread content. Current exporters use the thread
  // container, Copy Query controls, and response prose blocks while scrolling.
  // ---------------------------------------------------------------------------
  function perplexityThreadRoot() {
    return document.querySelector('.max-w-threadContentWidth,[class*="threadContentWidth"]') || document.querySelector('main') || document.body;
  }

  function perplexityUserRootFromButton(button) {
    let node=button;
    for (let depth=0; node && node!==document.body && depth<10; depth++,node=node.parentElement) {
      if (node.querySelector?.('.whitespace-pre-line.text-pretty.break-words,span[data-lexical-text="true"],span.select-text')) return node;
    }
    return button.parentElement||button;
  }

  function perplexityAssistantRootFromButton(button) {
    let node=button;
    for (let depth=0; node && node!==document.body && depth<10; depth++,node=node.parentElement) {
      if (node.querySelector?.('.prose.text-pretty.dark\\:prose-invert,[class*="prose"][class*="prose-invert"],[data-testid="answer"],[data-testid="assistant"]')) return node;
    }
    return button.parentElement||button;
  }

  function perplexityUserText(root) {
    if (!root) return '';
    const direct=root.matches?.('.whitespace-pre-line.text-pretty.break-words')?root:root.querySelector?.('.whitespace-pre-line.text-pretty.break-words');
    if (direct) return cleanContentNode(direct);
    const lexical=[...root.querySelectorAll?.('span[data-lexical-text="true"],span.select-text')||[]];
    if (lexical.length) return cleanText(lexical.map(n=>cleanNodeText(n)).filter(Boolean).join(' '));
    return cleanContentNode(root);
  }

  function perplexityAssistantText(root) {
    if (!root) return '';
    const blocks=[...root.querySelectorAll?.('.prose.text-pretty.dark\\:prose-invert,[class*="prose"][class*="prose-invert"],[data-testid="answer"],[data-testid="assistant"]')||[]];
    const leaf=blocks.filter(b=>!blocks.some(other=>other!==b && b.contains(other)));
    const selected=leaf.length?leaf:blocks;
    if (selected.length) {
      const texts=[];
      for (const block of selected) {
        const text=cleanContentNode(block);
        if (text && !texts.some(t=>normalized(t)===normalized(text))) texts.push(text);
      }
      if (texts.length) return texts.join('\n\n');
    }
    return cleanContentNode(root);
  }

  function perplexityRead() {
    const root=perplexityThreadRoot();
    const out=[]; const seenNodes=new Set();
    const qButtons=[...root.querySelectorAll('button[data-testid="copy-query-button"],button[aria-label="Copy Query" i]')];
    for (const button of qButtons) {
      const node=perplexityUserRootFromButton(button); if (!node || seenNodes.has(node)) continue;
      seenNodes.add(node); const text=perplexityUserText(node); if (!text) continue;
      out.push({role:'user',text,node,stableId:stableAttr(node,['data-message-id','data-testid','id']),orderHint:null});
    }
    const rButtons=[...root.querySelectorAll('button[aria-label="Copy" i]')].filter(btn=>!btn.closest('pre,code')&&!btn.matches('[data-testid="copy-query-button"]'));
    for (const button of rButtons) {
      const node=perplexityAssistantRootFromButton(button); if (!node || seenNodes.has(node)) continue;
      const text=perplexityAssistantText(node); if (!text) continue;
      // Avoid treating a query container with a generic Copy control as AI output.
      if (node.querySelector?.('button[data-testid="copy-query-button"],button[aria-label="Copy Query" i]')) continue;
      seenNodes.add(node);
      out.push({role:'assistant',text,node,stableId:stableAttr(node,['data-message-id','data-testid','id']),orderHint:null});
    }
    // Fallback for public pages where hover/copy controls are not mounted yet.
    if (!out.some(m=>m.role==='user')) {
      const qs=[...root.querySelectorAll('.whitespace-pre-line.text-pretty.break-words')];
      for (const node of qs) { const text=cleanContentNode(node); if(text) out.push({role:'user',text,node,stableId:'',orderHint:null}); }
    }
    if (!out.some(m=>m.role==='assistant')) {
      const prose=[...root.querySelectorAll('.prose.text-pretty.dark\\:prose-invert,[class*="prose"][class*="prose-invert"]')]
        .filter(node=>!node.querySelector('.prose'));
      for (const node of prose) { const text=cleanContentNode(node); if(text) out.push({role:'assistant',text,node,stableId:'',orderHint:null}); }
    }
    return out.sort((a,b)=>documentOrder(a.node,b.node));
  }

  function adapter(kind) {
    if (kind==='chatgpt') return {read:chatgptRead,title:()=>{
      const h1=document.querySelector('h1');
      const t=cleanNodeText(h1)||document.title||'ChatGPT conversation';
      return t.replace(/\s*[|–-]\s*ChatGPT\s*$/i,'').trim();
    }};
    if (kind==='claude') return {read:claudeRead,title:()=>{
      const h=document.querySelector('[data-testid="page-header"]');
      return (cleanNodeText(h).split('\n')[0]||document.title||'Claude conversation').trim();
    }};
    if (kind==='gemini') return {read:geminiRead,title:()=>{
      const bodyLines=cleanNodeText(document.body).split('\n').map(s=>s.trim()).filter(Boolean);
      const generic=/^(Gemini|Google Gemini)$/i;
      return bodyLines.find(line=>line.length>2&&line.length<180&&!generic.test(line)&&!/^You said/i.test(line)) || document.title || 'Gemini conversation';
    }};
    if (kind==='copilot') return {read:copilotRead,title:()=>{
      const h=document.querySelector('h1,[data-testid*=\"title\" i]');
      const t=cleanNodeText(h)||document.title||'Shared Copilot Conversation';
      return t.replace(/\s*[|–-]\s*Microsoft Copilot\s*$/i,'').replace(/^Microsoft Copilot\s*[|–-]?\s*/i,'').trim()||'Shared Copilot Conversation';
    }};
    if (kind==='perplexity') return {read:perplexityRead,title:()=>{
      const root=perplexityThreadRoot();
      const h=root.querySelector('h1');
      const t=cleanNodeText(h)||document.title||'Perplexity conversation';
      return t.replace(/\s*[|–-]\s*Perplexity\s*$/i,'').trim();
    }};
    throw new Error('This website is not supported.');
  }

  function fingerprint(text) {
    const s=normalized(text);
    let h=2166136261;
    for (let i=0;i<s.length;i++) { h^=s.charCodeAt(i); h=Math.imul(h,16777619); }
    return (h>>>0).toString(36);
  }

  function nearScrollerViewport(node,scroller,multiplier=1.25) {
    if (!node?.getBoundingClientRect) return true;
    const rect=node.getBoundingClientRect();
    const state=scrollState(scroller);
    const margin=Math.max(180,state.client*multiplier);
    if (isDocumentScroller(scroller)) return rect.bottom>=-margin && rect.top<=state.client+margin;
    const sr=scroller.getBoundingClientRect();
    return rect.bottom>=sr.top-margin && rect.top<=sr.bottom+margin;
  }

  function harvest(store, read, scroller, {phase='other', nearbyOnly=true}={}) {
    const messages=read();
    if (!Number.isFinite(store.__downSeq)) store.__downSeq=0;
    for (const m of messages) {
      if (!m?.text || !['user','assistant'].includes(m.role)) continue;
      if (nearbyOnly && !nearScrollerViewport(m.node,scroller)) continue;
      const position=messagePosition(m.node,scroller) + (m.subOrder||0)*0.01;
      const sig=`${m.role}\u0000${normalized(m.text)}`;
      let key=m.stableId || '';
      if (!key) {
        // Virtualizers can change placeholder heights while we scan, so the same
        // turn may move by hundreds of pixels between sightings. Reuse an existing
        // same-content entry when it remains reasonably close; otherwise keep a
        // distinct occurrence so legitimate repeated prompts are not globally lost.
        let nearest=null, distance=Infinity;
        const tolerance=Math.max(900,scrollState(scroller).client*1.5);
        for (const prior of store.values()) {
          if (prior.signature!==sig) continue;
          const d=Math.abs((prior.position??position)-position);
          if (d<distance && d<=tolerance) { nearest=prior; distance=d; }
        }
        key=nearest?.key || `anon:${m.role}:${fingerprint(m.text)}:${Math.round(position/500)}:${store.size}`;
      }
      const prior=store.get(key);
      const downOrder=phase==='down' ? (Number.isFinite(prior?.downOrder) ? prior.downOrder : store.__downSeq++) : prior?.downOrder;
      if (!prior || normalized(m.text).length>=normalized(prior.text).length || (phase==='down'&&!Number.isFinite(prior.downOrder))) {
        store.set(key,{role:m.role,text:collapseRepeatedBlock(m.text),position,orderHint:m.orderHint,signature:sig,key,downOrder});
      }
    }
    return messages.length;
  }

  async function waitForMessages(read,timeout=18000) {
    const start=Date.now();
    while (Date.now()-start<timeout) {
      const list=read(); if (list.some(m=>m.text)) return list;
      await delay(250);
    }
    return [];
  }

  async function hydrateHistory(store, scroller, read, deadline) {
    let s=scrollState(scroller);
    // Start from the newest end and move toward the oldest history. Crucially,
    // harvest DURING this pass. Some virtualizers mount the oldest turns only
    // briefly and unmount them again once a later sweep begins.
    s.set(Math.max(0,s.height-s.client));
    await settle(scroller,{checks:2,interval:160,max:8});
    harvest(store,read,scroller,{phase:'hydrate'});
    let stableTop=0, previous='';
    for (let step=0; step<1200 && Date.now()<deadline; step++) {
      s=scrollState(scroller);
      harvest(store,read,scroller,{phase:'hydrate'});
      const amount=Math.max(180,Math.min(520,s.client*0.48));
      s.set(Math.max(0,s.top-amount));
      await delay(150);
      await settle(scroller,{checks:1,interval:90,max:4});
      harvest(store,read,scroller,{phase:'hydrate'});
      const after=scrollState(scroller);
      const atTop=after.top<=5;
      const snap=`${Math.round(after.top)}:${after.height}:${store.size}`;
      if (atTop && snap===previous) stableTop++; else if (atTop) stableTop=1; else stableTop=0;
      previous=snap;
      if (atTop) {
        // Nudge lazy-load/intersection sentinels at the history boundary and
        // capture both sides of the nudge before anything can be virtualized out.
        after.set(16); await delay(110); harvest(store,read,scroller,{phase:'hydrate'});
        scrollState(scroller).set(0); await delay(240); harvest(store,read,scroller,{phase:'hydrate'});
      }
      if (atTop && stableTop>=5) break;
    }
    scrollState(scroller).set(0);
    await settle(scroller,{checks:2,interval:150,max:10});
    harvest(store,read,scroller,{phase:'hydrate'});
  }

  async function captureDown(store,scroller,read,deadline) {
    scrollState(scroller).set(0);
    await settle(scroller,{checks:2,interval:140,max:8});
    harvest(store,read,scroller,{phase:'down'});
    let stableBottom=0, last='';
    for (let step=0; step<2200 && Date.now()<deadline; step++) {
      harvest(store,read,scroller,{phase:'down'});
      let s=scrollState(scroller);
      const maxTop=Math.max(0,s.height-s.client);
      const atBottom=s.top>=maxTop-5;
      const snap=`${Math.round(s.top)}:${s.height}:${store.size}`;
      if (atBottom && snap===last) stableBottom++; else if (atBottom) stableBottom=1; else stableBottom=0;
      last=snap;
      if (atBottom && stableBottom>=5) break;
      const amount=Math.max(150,Math.min(360,s.client*0.38));
      s.set(Math.min(maxTop,s.top+amount));
      await delay(155);
      await settle(scroller,{checks:1,interval:80,max:3});
    }
    // A virtualized list can report a transient "bottom" before its final batch
    // has mounted. Force the true current bottom and capture it twice.
    let end=scrollState(scroller);
    end.set(Math.max(0,end.height-end.client));
    await delay(260); harvest(store,read,scroller,{phase:'down'});
    await settle(scroller,{checks:2,interval:120,max:8});
    end=scrollState(scroller); end.set(Math.max(0,end.height-end.client));
    await delay(220); harvest(store,read,scroller,{phase:'down'});
  }

  async function captureUpVerification(store,scroller,read,deadline) {
    let s=scrollState(scroller);
    s.set(Math.max(0,s.height-s.client));
    await delay(200);
    harvest(store,read,scroller,{phase:'verify'});
    for (let step=0; step<1400 && Date.now()<deadline; step++) {
      harvest(store,read,scroller,{phase:'verify'});
      s=scrollState(scroller);
      if (s.top<=5) break;
      const amount=Math.max(180,Math.min(420,s.client*0.46));
      s.set(Math.max(0,s.top-amount));
      await delay(145);
    }
    scrollState(scroller).set(0);
    await delay(240);
    harvest(store,read,scroller,{phase:'verify'});
  }

  function finalize(store) {
    let raw=[...store.values()].sort((a,b)=>{
      if (Number.isFinite(a.orderHint)&&Number.isFinite(b.orderHint)&&a.orderHint!==b.orderHint) return a.orderHint-b.orderHint;
      // The first time a turn is seen during the deliberate top-to-bottom sweep
      // is more trustworthy than absolute pixel offsets on a virtualized list.
      if (Number.isFinite(a.downOrder)&&Number.isFinite(b.downOrder)&&a.downOrder!==b.downOrder) return a.downOrder-b.downOrder;
      // A turn seen only during the upward hydration pass may be genuinely older
      // than everything seen in the downward sweep. In that mixed case, keep its
      // absolute document position instead of shoving it to the end.
      if (a.position!==b.position) return a.position-b.position;
      if (Number.isFinite(a.downOrder)!==Number.isFinite(b.downOrder)) return Number.isFinite(a.downOrder)?-1:1;
      return a.role==='user'?-1:1;
    });
    // Remove exact adjacent DOM/accessibility clones only. Do not globally dedupe
    // text, because a student can legitimately repeat a short message later.
    raw=raw.filter((m,i)=>{
      if (!i) return true;
      const p=raw[i-1];
      return !(m.role===p.role && normalized(m.text)===normalized(p.text));
    });
    const out=[];
    for (const m of raw) {
      const prev=out[out.length-1];
      // Some providers expose one displayed AI turn as several adjacent markdown
      // chunks. Keep them together as one response for the transcript.
      if (m.role==='assistant'&&prev?.role==='assistant') prev.text=`${prev.text}\n\n${m.text}`.trim();
      else out.push({role:m.role,text:m.text});
    }
    return out;
  }

  function chatgptCapturedTurn(store, turnNo, role) {
    for (const value of store.values()) {
      if (value.orderHint===turnNo && (!role || value.role===role) && value.text) return true;
    }
    return false;
  }

  async function captureChatgptTurns(a) {
    const initial=await waitForMessages(a.read,18000);
    if (!initial.length) throw new Error('No conversation messages were found after waiting for the public share page to render.');
    let shells=chatgptShells();
    if (!shells.length) return null;
    const scroller=findScroller(shells.length?shells:initial.map(m=>m.node).filter(Boolean));
    const original=scrollState(scroller).top;
    const store=new Map();
    const deadline=Date.now()+120000;
    try {
      // ChatGPT exposes persistent conversation-turn shells. Do not waste time on
      // a pixel-by-pixel hydration pass: address each shell directly and make the
      // virtualizer mount that turn's body by bringing the shell into view.
      scrollState(scroller).set(0);
      await delay(420); harvest(store,a.read,scroller,{phase:'down'});
      let end=scrollState(scroller); end.set(Math.max(0,end.height-end.client));
      await delay(420); harvest(store,a.read,scroller,{phase:'down'});

      for (let pass=0; pass<3 && Date.now()<deadline; pass++) {
        shells=chatgptShells();
        if (!shells.length) break;
        const expected=shells
          .map(sh=>({turnNo:chatgptTurnNumber(sh),role:chatgptRole(sh),shell:sh}))
          .filter(x=>['user','assistant'].includes(x.role));
        const missing=expected.filter(x=>!Number.isFinite(x.turnNo)||!chatgptCapturedTurn(store,x.turnNo,x.role));
        const sequence=pass===0?expected:(pass===1?[...missing].reverse():missing);
        if (pass>0 && !sequence.length) break;
        for (const item of sequence) {
          if (Date.now()>=deadline) break;
          // Re-resolve the shell when possible in case React recycled the Element.
          let shell=item.shell;
          if (Number.isFinite(item.turnNo)) {
            const resolved=document.querySelector(`[data-testid="conversation-turn-${item.turnNo}"][data-turn]`) ||
              document.querySelector(`[data-testid="conversation-turn-${item.turnNo}"]`);
            if (resolved) shell=resolved;
          }
          try { shell.scrollIntoView({block:'center',inline:'nearest'}); } catch {}
          await delay(95);
          for (let retry=0; retry<5 && Date.now()<deadline; retry++) {
            harvest(store,a.read,scroller,{phase:'down'});
            if (!Number.isFinite(item.turnNo) || chatgptCapturedTurn(store,item.turnNo,item.role)) break;
            await delay(85+retry*25);
          }
        }
        // Force both boundaries between passes. This can reveal newly-created turn
        // shells when the share page lazily extends its virtual list.
        scrollState(scroller).set(0); await delay(220); harvest(store,a.read,scroller,{phase:'down'});
        end=scrollState(scroller); end.set(Math.max(0,end.height-end.client));
        await delay(260); harvest(store,a.read,scroller,{phase:'down'});

        const all=chatgptShells().filter(sh=>Number.isFinite(chatgptTurnNumber(sh))&&['user','assistant'].includes(chatgptRole(sh)));
        if (all.length && all.every(sh=>chatgptCapturedTurn(store,chatgptTurnNumber(sh),chatgptRole(sh)))) break;
      }

      // Only if a shell still refuses to yield text do one compact overlapping
      // sweep. This is a fallback, not the primary extraction path.
      let all=chatgptShells().filter(sh=>Number.isFinite(chatgptTurnNumber(sh))&&['user','assistant'].includes(chatgptRole(sh)));
      let incomplete=all.some(sh=>!chatgptCapturedTurn(store,chatgptTurnNumber(sh),chatgptRole(sh)));
      if (incomplete && Date.now()<deadline) {
        await captureDown(store,scroller,a.read,deadline);
        await captureUpVerification(store,scroller,a.read,deadline);
      }
      all=chatgptShells().filter(sh=>Number.isFinite(chatgptTurnNumber(sh))&&['user','assistant'].includes(chatgptRole(sh)));
      const missing=all.filter(sh=>!chatgptCapturedTurn(store,chatgptTurnNumber(sh),chatgptRole(sh)));
      if (missing.length) {
        throw new Error(`ChatGPT exposed ${all.length} conversation turns, but ${missing.length} turn${missing.length===1?'':'s'} did not finish loading during the full-chat scan. No partial transcript was exported.`);
      }
      return {title:a.title(),messages:finalize(store),captureMethod:'chatgpt-turn-shell-hydration'};
    } finally {
      try { scrollState(scroller).set(original); } catch {}
    }
  }

  async function scanProvider(kind) {
    const a=adapter(kind);
    if (kind==='copilot') {
      try {
        const apiResult=await captureCopilotShareData(a);
        if (apiResult?.messages?.length) return apiResult;
      } catch (error) {
        console.warn('Copilot share-data capture failed; falling back to DOM scrolling:',error);
      }
    }
    if (kind==='chatgpt') {
      // The public share JSON is substantially more complete than ChatGPT's
      // virtualized DOM. Use the exact selected conversation branch first; only
      // fall back to visual turn-shell hydration if that endpoint is unavailable.
      try {
        const apiResult=await captureChatgptShareData(a);
        if (apiResult?.messages?.length) return apiResult;
      } catch (error) {
        console.warn('ChatGPT share-data capture failed; falling back to DOM hydration:',error);
      }
      const shellResult=await captureChatgptTurns(a);
      if (shellResult?.messages?.length) return shellResult;
    }
    const first=await waitForMessages(a.read,18000);
    if (!first.length) throw new Error('No conversation messages were found after waiting for the public share page to render.');
    const scroller=findScroller(first.map(m=>m.node).filter(Boolean));
    const original=scrollState(scroller).top;
    const deadline=Date.now()+150000;
    const store=new Map();
    try {
      await hydrateHistory(store,scroller,a.read,deadline);
      await captureDown(store,scroller,a.read,deadline);
      await captureUpVerification(store,scroller,a.read,deadline);
      const messages=finalize(store);
      return {title:a.title(),messages,captureMethod:'active-scroll-harvest-v2'};
    } finally {
      try { scrollState(scroller).set(original); } catch {}
    }
  }

  function cleanShareUrl() {
    const u=new URL(location.href); u.hash=''; u.search=''; return u.href;
  }

  globalThis.__classroomChatParserTest = {
    chatgptApiVisibleText,chatgptApiNodesFromMapping,chatgptApiNodesFromLinear,
    chatgptApiMessagesFromNodes,chatgptApiCandidateScore,chatgptEpochToIso
  };

  globalThis.classroomChatCapture = async function () {
    const provider=providers[location.hostname];
    if (!provider) return {ok:false,error:'This website is not supported.'};
    if (globalThis.classroomCaptureBusy) return {ok:false,error:'A capture is already running. Wait a moment before trying again.'};
    globalThis.classroomCaptureBusy=true;
    try {
      const extracted=await scanProvider(provider.kind);
      const messages=(extracted.messages||[]).filter(m=>['user','assistant'].includes(m.role)&&String(m.text||'').trim());
      const userCount=messages.filter(m=>m.role==='user').length;
      const assistantCount=messages.filter(m=>m.role==='assistant').length;
      if (!userCount || !assistantCount) throw new Error(`${provider.name} shared chat contained ${userCount} student prompt${userCount===1?'':'s'} and ${assistantCount} AI response${assistantCount===1?'':'s'}. No partial transcript was exported.`);
      const clean=messages.map(({role,text})=>({role,html:textToHtml(text)}));
      if (JSON.stringify(clean).length>6_000_000) throw new Error('This transcript exceeds the local capture size limit.');
      return {ok:true,transcript:{
        title:extracted.title || `${provider.name} conversation`,
        provider:provider.name,url:cleanShareUrl(),capturedAt:new Date().toISOString(),messages:clean,
        captureMethod:extracted.captureMethod || 'active-scroll-harvest',snapshotUpdatedAt:extracted.snapshotUpdatedAt||null
      }};
    } catch (error) {
      return {ok:false,error:error?.message||String(error)};
    } finally { globalThis.classroomCaptureBusy=false; }
  };

  globalThis.__classroomChatParserTest={
    textToHtml,collapseRepeatedBlock,chatgptRead,claudeRead,geminiRead,copilotRead,perplexityRead,copilotMessagesFromPayload,findScroller,finalize,fingerprint,scanProvider,
    chatgptApiVisibleText,chatgptApiNodesFromMapping,chatgptApiNodesFromLinear,
    chatgptApiMessagesFromNodes,chatgptApiCandidateScore,chatgptEpochToIso
  };
})();
