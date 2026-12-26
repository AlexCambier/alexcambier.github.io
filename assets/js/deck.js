// ── Slide decks and reports ──
// <div class="deck" data-dir data-ext data-pdf data-title data-names='[...]'>: one slide at a time.
// With data-chapters='[[page,"name"],...]' and data-pages it is a report: pages scroll one under the other.
(function(){
  var ICON={p:'<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M15 5l-7 7 7 7"/></svg>',n:'<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5l7 7-7 7"/></svg>'};
  var calm=window.matchMedia('(prefers-reduced-motion:reduce)').matches;
  function rep(n,f){var s='';for(var i=1;i<=n;i++)s+=f(i);return s;}
  document.querySelectorAll('.deck').forEach(function(d){
    var o=d.dataset,chap=o.chapters?JSON.parse(o.chapters):null,names=o.names?JSON.parse(o.names):[],N=chap?+o.pages:names.length,at=0,busy=0,opener=null;
    function url(i){return o.dir+'/'+i+'.'+o.ext;}
    function alt(i){return o.title+(chap?', page '+i:', slide '+i+': '+names[i-1]);}
    d.innerHTML=(o.note?'<p class="deck-note">'+o.note+'</p>':'')+
      (chap?'<div class="deck-chap" role="group" aria-label="Chapters">'+chap.map(function(c){return '<button type="button" data-to="'+c[0]+'">'+c[1]+'</button>';}).join('')+'</div>':'')+
      (chap?'<div class="deck-stage deck-pages" tabindex="0" role="region" aria-label="'+o.title+'"></div>'
           :'<div class="deck-stage"><img alt="" width="1600" height="900" decoding="async"><button class="deck-go p" type="button" aria-label="Previous slide">'+ICON.p+'</button><button class="deck-go n" type="button" aria-label="Next slide">'+ICON.n+'</button></div>')+
      '<div class="deck-bar"><p class="deck-title" aria-live="polite"></p><div class="deck-act"><button class="btn btn-sm" type="button" data-full>Full screen</button><a class="btn btn-sm deck-file" href="'+o.pdf+'" target="_blank" rel="noopener noreferrer">Open PDF</a><a class="btn btn-sm deck-file" href="'+o.pdf+'" download="'+o.title+'.pdf">Download</a></div></div>'+
      (chap?'':'<div class="deck-strip"></div>');
    var stage=d.querySelector('.deck-stage'),title=d.querySelector('.deck-title'),strip=d.querySelector('.deck-strip'),img=chap?null:stage.querySelector('img'),full=d.querySelector('[data-full]'),row=d.querySelector('.deck-chap');
    function centre(list,b){if(b)list.scrollTo({left:b.offsetLeft-list.offsetLeft-(list.clientWidth-b.offsetWidth)/2,behavior:calm?'auto':'smooth'});}
    function label(i){
      at=i;var name=chap?chap.filter(function(c){return c[0]<=i;}).map(function(c){return c[1];}).pop()||'Cover':names[i-1];
      title.innerHTML='<b>'+i+' / '+N+'</b>'+name;
    }
    function mark(list,b){var was=list.querySelector('[aria-current]');if(was===b)return;if(was)was.removeAttribute('aria-current');if(b){b.setAttribute('aria-current','true');centre(list,b);}}
    function go(i){
      if(i<1||i>N)return;
      if(chap){var p=stage.children[i-1];busy=Date.now();stage.scrollTo({top:p.offsetTop-12,behavior:'auto'});sync();return;}
      if(i===at)return;
      label(i);img.classList.remove('in');img.onload=function(){img.classList.add('in');};
      img.src=url(i);img.alt=alt(i);
      d.querySelector('.p').disabled=i===1;d.querySelector('.n').disabled=i===N;
      mark(strip,strip.children[i-1]);
      if(i<N)(new Image()).src=url(i+1);
    }
    function sync(){
      var line=stage.scrollTop+stage.clientHeight/3,i=1;
      for(var k=0;k<N;k++)if(stage.children[k].offsetTop<=line)i=k+1;
      if(i!==at){label(i);mark(row,row.querySelectorAll('button')[chap.filter(function(c){return c[0]<=i;}).length-1]||null);}
    }
    function setFull(on){
      if(d.classList.contains('full')===on)return;
      var keep=at;d.classList.toggle('full',on);full.textContent=on?'Exit full screen':'Full screen';
      if(chap){at=0;go(keep);stage.scrollLeft=(stage.scrollWidth-stage.clientWidth)/2;}
      if(on)full.focus({preventScroll:true});
    }
    // Images load only when the window with the deck is opened
    d.start=function(){
      if(at)return;
      if(chap){stage.innerHTML=rep(N,function(i){return '<img loading="lazy" decoding="async" width="1240" height="1754" src="'+url(i)+'" alt="'+alt(i)+'">';});stage.addEventListener('scroll',sync,{passive:true});sync();}
      else{strip.innerHTML=rep(N,function(i){return '<button type="button" data-to="'+i+'" aria-label="Slide '+i+': '+names[i-1]+'"><img loading="lazy" decoding="async" width="240" height="135" alt="" src="'+o.dir+'/thumbnails/'+i+'.jpg"></button>';});go(1);}
    };
    d.go=function(i){d.start();go(i);};
    d.leave=function(){setFull(false);};
    d.addEventListener('click',function(e){
      var b=e.target.closest('button');
      if(!b){if(e.target===img){if(d.classList.contains('full'))go(at+1);else setFull(true);}return;}
      if(b===full)setFull(!d.classList.contains('full'));
      else if(b.dataset.to)go(+b.dataset.to);
      else if(b.classList.contains('p'))go(at-1);
      else if(b.classList.contains('n'))go(at+1);
    });
    var x=null,y=0;
    if(!chap){
      stage.addEventListener('touchstart',function(e){x=e.touches.length===1?e.touches[0].clientX:null;y=e.touches[0].clientY;},{passive:true});
      stage.addEventListener('touchend',function(e){if(x===null)return;var dx=e.changedTouches[0].clientX-x,dy=e.changedTouches[0].clientY-y;x=null;if(Math.abs(dx)>40&&Math.abs(dx)>Math.abs(dy)*1.5)go(at+(dx<0?1:-1));},{passive:true});
    }
    document.addEventListener('keydown',function(e){
      var m=d.closest('.modal-overlay'),on=d.classList.contains('full');
      if(!m||!m.classList.contains('active')||e.altKey||e.ctrlKey||e.metaKey)return;
      if(e.key==='Escape'&&on){e.stopImmediatePropagation();setFull(false);return;}
      var t=e.target.tagName;
      if(e.key!=='ArrowRight'&&e.key!=='ArrowLeft')return;
      if(!on&&!d.contains(e.target)&&(o.keys==='focus'||t==='PRE'||t==='INPUT'))return;
      e.preventDefault();go(at+(e.key==='ArrowRight'?1:-1));
    },true);
  });
})();
