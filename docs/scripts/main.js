// ── Nav state and scroll progress ──
(function(){
  var nav=document.getElementById('nav'),prog=document.getElementById('progress'),t=0;
  function upd(){var y=window.scrollY,h=document.documentElement.scrollHeight-window.innerHeight;nav.classList.toggle('scrolled',y>8);prog.style.transform='scaleX('+(h>0?y/h:0)+')';t=0;}
  window.addEventListener('scroll',function(){if(!t)t=requestAnimationFrame(upd);},{passive:true});upd();
})();

// ── Scroll reveal ──
(function(){
  var els=document.querySelectorAll('.reveal');
  if(!('IntersectionObserver' in window)){els.forEach(function(e){e.classList.add('in');});return;}
  var io=new IntersectionObserver(function(es){es.forEach(function(e){if(e.isIntersecting){e.target.classList.add('in');io.unobserve(e.target);}});},{threshold:.08,rootMargin:'0px 0px -40px 0px'});
  els.forEach(function(e){io.observe(e);});
})();

// ── Current section in the nav ──
(function(){
  if(!('IntersectionObserver' in window))return;
  var links={};document.querySelectorAll('.nav-links a').forEach(function(a){links[a.getAttribute('href').slice(1)]=a;});
  var io=new IntersectionObserver(function(es){es.forEach(function(e){if(e.isIntersecting){for(var k in links)links[k].classList.toggle('on',k===e.target.id);}});},{rootMargin:'-45% 0px -50% 0px'});
  document.querySelectorAll('main section[id]').forEach(function(s){io.observe(s);});
})();

// ── Modals ──
var _lastFocus=null;
function openModal(id){
  var m=document.getElementById(id);if(!m)return;
  _lastFocus=document.activeElement;
  m.querySelectorAll('.deck').forEach(function(d){d.start();});
  m.classList.add('active');m.setAttribute('aria-hidden','false');document.body.style.overflow='hidden';
  var cb=m.querySelector('.modal-close');if(cb)setTimeout(function(){cb.focus({preventScroll:true});},120);
}
function closeModal(ev,id){
  if(ev)ev.stopPropagation();
  var m=document.getElementById(id);if(!m)return;
  m.querySelectorAll('.deck').forEach(function(d){d.leave();});
  m.classList.remove('active');m.setAttribute('aria-hidden','true');document.body.style.overflow='';
  m.querySelectorAll('video').forEach(function(v){v.pause();});
  if(_lastFocus&&_lastFocus.focus)_lastFocus.focus({preventScroll:true});
}
document.addEventListener('keydown',function(e){if(e.key==='Escape'){var a=document.querySelector('.modal-overlay.active');if(a)closeModal(null,a.id);}});
document.addEventListener('click',function(e){var t=e.target.closest('[data-modal]');if(t){e.preventDefault();openModal(t.dataset.modal);}});
