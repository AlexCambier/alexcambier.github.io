// ── App demo (Mobile Technologies) ──
// Each feature in the list starts the video at its own moment (data-at, in seconds)
(function(){
  var root=document.getElementById('appDemo');if(!root)return;
  var modal=root.closest('.modal-overlay'),video=root.querySelector('video'),text=root.querySelector('.app-act [data-play]');
  var items=Array.prototype.slice.call(root.querySelectorAll('[data-at]')),at=items.map(function(b){return +b.dataset.at;}),frame=0;
  var calm=window.matchMedia('(prefers-reduced-motion: reduce)');
  function play(){var p=video.play();if(p)p.catch(function(){});}
  function seek(t){
    if(video.readyState>0)video.currentTime=t;
    else{video.addEventListener('loadedmetadata',function(){video.currentTime=t;},{once:true});video.load();}
  }
  function mark(){
    var t=video.currentTime,now=0;at.forEach(function(s,i){if(t>=s-.05)now=i;});
    items.forEach(function(b,i){
      if(i===now)b.setAttribute('aria-current','true');else b.removeAttribute('aria-current');
      var end=at[i+1]||video.duration||at[i]+1;
      b.lastElementChild.style.transform='scaleX('+(i===now?Math.min(1,Math.max(0,(t-at[i])/(end-at[i]))):0)+')';
    });
  }
  function tick(){mark();frame=requestAnimationFrame(tick);}
  function state(){
    var on=!video.paused&&!video.ended;
    root.classList.toggle('playing',on);text.textContent=on?'Pause':'Play';
    cancelAnimationFrame(frame);if(on)tick();else mark();
  }
  ['play','pause','ended','seeked'].forEach(function(n){video.addEventListener(n,state);});
  video.addEventListener('ended',function(){seek(at[0]);play();});
  root.addEventListener('click',function(e){
    var b=e.target.closest('button');if(!b)return;
    if(b.dataset.at){seek(+b.dataset.at);play();root.scrollTo({top:0,behavior:calm.matches?'auto':'smooth'});}
    else if(b.hasAttribute('data-play')){if(video.paused)play();else video.pause();}
    else full(!root.classList.contains('full'));
  });
  // Full screen fills the page with the phone; Esc leaves it before closing the window
  function full(on){
    if(root.classList.contains('full')===on)return;
    root.classList.toggle('full',on);
    root.querySelector(on?'.app-exit':'.app-act [data-full]').focus({preventScroll:true});
  }
  document.addEventListener('keydown',function(e){if(e.key==='Escape'&&root.classList.contains('full')){e.stopImmediatePropagation();full(false);}},true);
  // Start when the window opens; closing it already pauses every video
  var open=false;
  new MutationObserver(function(){
    var now=modal.classList.contains('active');if(now===open)return;open=now;
    if(open){seek(at[0]);if(!calm.matches)play();}else root.classList.remove('full');
  }).observe(modal,{attributes:true,attributeFilter:['class']});
  items[0].setAttribute('aria-current','true');
})();
