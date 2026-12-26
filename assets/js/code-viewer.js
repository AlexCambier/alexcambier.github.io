// ── Code Viewer ──
// Python highlighting in a single pass, so comments and strings are never coloured twice
window.hiPython=function(code){
  var re=/("""[\s\S]*?"""|'''[\s\S]*?'''|#.*)|("(?:[^"\\\n]|\\.)*"|'(?:[^'\\\n]|\\.)*')|\b(import|from|as|def|class|return|if|elif|else|for|in|while|try|except|with|raise|pass|break|continue|and|or|not|is|lambda|yield|True|False|None)\b|\b([A-Za-z_]\w*)(?=\()|\b(\d+\.?\d*(?:e-?\d+)?)|([&<>])/g;
  var esc={'&':'&amp;','<':'&lt;','>':'&gt;'},clean=function(t){return t.replace(/[&<>]/g,function(c){return esc[c];});};
  return code.replace(re,function(m,c,str,k,f,n){var t=c?'c':str?'s':k?'k':f?'f':n?'n':'';return t?'<span class="py-'+t+'">'+clean(m)+'</span>':clean(m);});
};
(()=>{const root=document.getElementById('statsCodeViewer');if(!root)return;const PL=10;const files=JSON.parse(root.dataset.files||'[]');const tabs=root.querySelector('.code-tabs');const cE=document.getElementById('statsCodeArea');const vb=cE.closest('.viewer-box');const cB=document.getElementById('statsCopyBtn');const tB2=document.getElementById('statsToggleBtn');const dB=document.getElementById('statsDownloadBtn');let raw2='',col2=true;
const hiR=(code)=>{return code.replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;')
.replace(/(#.*$)/gm,'<span class="py-c">$1</span>')
.replace(/\b(library|require|function|if|else|for|while|repeat|in|next|break|return|TRUE|FALSE|NULL|NA|Inf|NaN)\b/g,'<span class="py-k">$1</span>')
.replace(/\b(c|list|data\.frame|matrix|factor|length|nrow|ncol|names|head|tail|summary|str|print|cat|paste|mean|median|sd|var|sum|min|max|abs|sqrt|log|exp|round|which|any|all|table|unique|sort|order|lapply|sapply|tapply|apply|ifelse|read\.csv|write\.csv|subset|merge|t\.test|chisq\.test|cor\.test|lm|glm|aov|anova|predict|plot|hist|barplot|boxplot|ggplot|aes|geom_\w+|theme|labs|scale_\w+|facet_\w+)\b(?=\s*\()/g,'<span class="py-f">$1</span>')
.replace(/(["'])(?:(?!\1|\\).|\\.)*?\1/g,m=>{if(m.indexOf('py-')>=0)return m;return '<span class="py-s">'+m+'</span>';})
.replace(/\b(\d+\.?\d*)\b/g,'<span class="py-n">$1</span>')
.replace(/(<-|->|%>%|%in%|\|>)/g,'<span class="py-k">$1</span>');};
const render2=()=>{const l=raw2.split('\n');const m=l.length>PL;let srcLines;if(col2&&m){srcLines=l.slice(0,PL);srcLines.push('','... (click "Show all" to view the rest of the code) ...');}else{srcLines=l;}const highlighted=hiR(srcLines.join('\n'));const hLines=highlighted.split('\n');cE.innerHTML=hLines.map((ln,i)=>'<span class="code-line" data-ln="'+(i+1)+'">'+ln+'</span>').join('\n');vb.dataset.collapsed=col2&&m?'true':'false';cE.style.maxHeight=col2&&m?'220px':'600px';tB2.hidden=!m;tB2.textContent=col2?'Show all':'Show less';};
const load2=async(src)=>{cE.textContent='# Loading file...';raw2='';dB.removeAttribute('href');try{const r=await fetch(src,{cache:'no-store'});if(!r.ok)throw 0;raw2=await r.text();dB.href=src;render2();}catch{cE.textContent='# Error: Cannot load file at: '+src;vb.dataset.collapsed='false';tB2.hidden=true;}};
tabs.innerHTML=files.map((f,i)=>`<button class="code-tab" type="button" data-i="${i}" aria-selected="${i===0}">${f.label}</button>`).join('');
const sA2=i=>tabs.querySelectorAll('.code-tab').forEach((b,k)=>b.setAttribute('aria-selected',k===i));
tabs.addEventListener('click',e=>{const b=e.target.closest('.code-tab');if(!b)return;const i=+b.dataset.i;sA2(i);col2=true;load2(files[i].src);});
if(files[0])load2(files[0].src);
cB.addEventListener('click',async()=>{try{await navigator.clipboard.writeText(raw2||'');const o=cB.textContent;cB.textContent='Copied!';setTimeout(()=>cB.textContent=o,2000);}catch(e){console.error(e);}});
tB2.addEventListener('click',()=>{col2=!col2;render2();});
})();
