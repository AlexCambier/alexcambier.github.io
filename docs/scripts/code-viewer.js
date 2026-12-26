// ── Code Viewer ──
// Python highlighting in a single pass, so comments and strings are never coloured twice
window.hiPython=function(code){
  var re=/("""[\s\S]*?"""|'''[\s\S]*?'''|#.*)|("(?:[^"\\\n]|\\.)*"|'(?:[^'\\\n]|\\.)*')|\b(import|from|as|def|class|return|if|elif|else|for|in|while|try|except|with|raise|pass|break|continue|and|or|not|is|lambda|yield|True|False|None)\b|\b([A-Za-z_]\w*)(?=\()|\b(\d+\.?\d*(?:e-?\d+)?)|([&<>])/g;
  var esc={'&':'&amp;','<':'&lt;','>':'&gt;'},clean=function(t){return t.replace(/[&<>]/g,function(c){return esc[c];});};
  return code.replace(re,function(m,c,str,k,f,n){var t=c?'c':str?'s':k?'k':f?'f':n?'n':'';return t?'<span class="py-'+t+'">'+clean(m)+'</span>':clean(m);});
};
