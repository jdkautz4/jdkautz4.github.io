function escapeHtml(value) {
  return String(value ?? '')
    .replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;').replace(/'/g, '&#39;');
}

function safeInlineHtml(html) {
  // provider-extractor.js generates this HTML from escaped plain text. This final
  // pass removes any element/attribute outside the renderer's tiny allowlist.
  const allowed = new Set(['P','BR','STRONG','B','EM','I','U','S','DEL','CODE','PRE','BLOCKQUOTE','UL','OL','LI','H1','H2','H3','H4','H5','H6','TABLE','THEAD','TBODY','TFOOT','TR','TH','TD','HR','SUP','SUB','A']);
  const template = String(html || '');
  // The HTML is parsed and rebuilt in the browser before printing; no scripts from
  // a provider page are ever inserted into the PDF renderer.
  return { template, allowed: [...allowed] };
}

export function safeFilename(value) {
  return String(value || '')
    .replace(/[\\/:*?"<>|\x00-\x1f]+/g, ' ')
    .replace(/\s+/g, ' ')
    .trim()
    .slice(0, 120);
}

export function outputFilename({ student, assignment, transcript }) {
  const pieces = [safeFilename(student), safeFilename(assignment), safeFilename(transcript?.provider)]
    .filter(Boolean);
  return `${pieces.join(' - ') || 'AI Chat Transcript'}.pdf`;
}

export function buildPdfHtml({ student, assignment, transcript }) {
  const provider = escapeHtml(transcript.provider || 'AI');
  const title = escapeHtml(transcript.title || `${transcript.provider || 'AI'} conversation`);
  const captured = transcript.capturedAt ? new Date(transcript.capturedAt) : new Date();
  let metadata = `${provider} · ${transcript.messages.length} messages · Captured ${escapeHtml(captured.toLocaleString('en-US'))}`;
  if (transcript.snapshotUpdatedAt) {
    const d = new Date(transcript.snapshotUpdatedAt);
    if (!Number.isNaN(d.getTime())) metadata += ` · Shared snapshot ${escapeHtml(d.toLocaleString('en-US'))}`;
  }

  const allowedTags = new Set(safeInlineHtml('').allowed);
  const messagesJson = JSON.stringify(transcript.messages.map(m => ({
    role: m.role === 'user' ? 'user' : 'assistant',
    html: String(m.html || '')
  }))).replace(/</g, '\\u003c');
  const allowedJson = JSON.stringify([...allowedTags]);

  return `<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<style>
:root{color-scheme:light;font:9.7pt/1.38 system-ui,-apple-system,"Segoe UI",sans-serif;color:#172b48;background:white}*{box-sizing:border-box}html,body{margin:0;padding:0;background:#fff}.paper{width:auto;max-width:none;margin:0;padding:0;overflow-wrap:anywhere}.paper>h1{font-size:18pt;line-height:1.16;margin:0 0 5pt;letter-spacing:-.02em}.paper>p{margin:2pt 0;line-height:1.3}.paper a{color:inherit;text-decoration:none;overflow-wrap:anywhere;word-break:break-word}.paper #source,.export-note,#metadata{font-size:8.4pt;line-height:1.3}.export-note{border-top:1px solid #d9e0eb;margin:6pt 0 0;padding-top:6pt;color:#647087}#messages{display:block;margin-top:7pt}.message{display:block;border-top:1px solid #dce3ed;break-inside:auto;margin:9pt 0 0;padding:5pt 0 0;line-height:1.38;overflow:visible}.message>h2:first-child{font:700 8.5pt/1.15 system-ui,-apple-system,"Segoe UI",sans-serif;letter-spacing:.07em;text-transform:uppercase;color:#2455cf;margin:0 0 4pt;break-after:avoid-page}.message p{color:#1a273b;margin:0 0 5pt;line-height:1.38}.message p:last-child{margin-bottom:0}.message ul,.message ol{margin:3pt 0 6pt;padding-left:18pt}.message li{margin:1pt 0;line-height:1.35;color:#1a273b}.message li>p{margin:0 0 2pt}.message h1,.message h2,.message h3,.message h4,.message h5,.message h6{line-height:1.2;margin:7pt 0 3pt}.message h1{font-size:15pt}.message h2{font-size:13pt}.message h3{font-size:11.5pt}.message h4,.message h5,.message h6{font-size:10.5pt}.message pre{white-space:pre-wrap;overflow:visible;overflow-wrap:anywhere;word-break:break-word;max-width:100%;background:#f2f4f8;border:1px solid #dce2eb;margin:5pt 0 7pt;padding:7pt;font-size:8pt;line-height:1.3;break-inside:auto}.message code{font-family:Consolas,monospace;white-space:pre-wrap;overflow-wrap:anywhere;word-break:break-word}.message table{border-collapse:collapse;width:100%;max-width:100%;table-layout:fixed;margin:5pt 0 7pt;font-size:8.5pt;line-height:1.25;break-inside:auto}.message thead{display:table-header-group}.message tfoot{display:table-footer-group}.message tr{break-inside:avoid-page;page-break-inside:avoid}.message td,.message th{border:1px solid #bcc8d8;padding:4pt;overflow-wrap:anywhere;word-break:break-word}.message blockquote{border-left:3px solid #b9c9e8;margin:5pt 0;padding-left:9pt;break-inside:auto}.message hr{margin:7pt 0}@page{size:Letter;margin:14mm 15mm 16mm;@bottom-right{content:"Page " counter(page);font:8.5pt system-ui,-apple-system,"Segoe UI",sans-serif;color:#66758a}}
</style></head><body><main class="paper">
<h1>${title}</h1>
<p><strong>${escapeHtml(student || '')}</strong></p>
<p>${escapeHtml(assignment || '')}</p>
<p id="metadata">${metadata}</p>
<p><a id="source" href="${escapeHtml(transcript.url || '')}">${escapeHtml(transcript.url || '')}</a></p>
<p class="export-note">Transcript captured from the provider's public share link. Images, attachments, hidden content, reasoning records, and alternate branches may not be included. This export does not authenticate the original conversation.</p>
<div id="messages"></div>
<script>
const allowed=new Set(${allowedJson});
const transcriptMessages=${messagesJson};
function appendContent(parent,html){
  const parsed=new DOMParser().parseFromString(html,'text/html');
  function copy(n,p){
    if(n.nodeType===Node.TEXT_NODE){p.append(document.createTextNode(n.textContent));return;}
    if(n.nodeType!==Node.ELEMENT_NODE||!allowed.has(n.tagName))return;
    const e=document.createElement(n.tagName.toLowerCase());
    if(n.tagName==='A'){
      try{const u=new URL(n.getAttribute('href'));if(['https:','http:'].includes(u.protocol))e.href=u.href;}catch{}
    }
    if(['TD','TH'].includes(n.tagName))for(const attr of ['colspan','rowspan']){const v=Number(n.getAttribute(attr));if(v>0&&v<=20)e.setAttribute(attr,String(v));}
    for(const child of n.childNodes)copy(child,e);p.append(e);
  }
  for(const node of parsed.body.childNodes)copy(node,parent);
}
const target=document.getElementById('messages');
transcriptMessages.forEach((message,index)=>{
  const section=document.createElement('section');section.className='message';
  const h=document.createElement('h2');h.textContent=(index+1)+' / '+(message.role==='user'?'Student':${JSON.stringify(transcript.provider || 'AI')});section.append(h);
  appendContent(section,message.html);target.append(section);
});
</script></main></body></html>`;
}
