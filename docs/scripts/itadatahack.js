// ── ITADATAhack case study ──
(function(){
  var out=document.getElementById('csSteps');if(!out)return;
  var modal=document.getElementById('itadatahack-modal'),box=modal.querySelector('.modal-body'),nav=document.getElementById('csNav'),jump=document.getElementById('csJump');
  var tabs=document.getElementById('csTasks').children,other=document.getElementById('csOther'),task=0,seen=null,ticking=false,playing=0;
  var calm=window.matchMedia('(prefers-reduced-motion:reduce)').matches||!('IntersectionObserver' in window);
  var ARROW='<svg viewBox="0 0 20 12" aria-hidden="true" style="--i:N"><path d="M1 6h17M13 1l5 5-5 5"/></svg>';
  function bar(name,v,label,hi){return '<div class="cs-bar'+(hi?' hi':'')+(label?'':' nov')+'"><span>'+name+'</span><u><i style="width:'+v+'%"></i></u>'+(label?'<b>'+label+'</b>':'')+'</div>';}
  function table(head,rows){return '<table><thead><tr>'+head.map(function(h){return '<th scope="col">'+h+'</th>';}).join('')+'</tr></thead><tbody>'+rows.map(function(r){return '<tr>'+r.map(function(c,i){return '<td>'+(i===0?'<b>'+c+'</b>':c)+'</td>';}).join('')+'</tr>';}).join('')+'</tbody></table>';}
  function cols(h){return '<div class="cs-cols after" aria-hidden="true">'+h.map(function(v,i){return '<i style="--v:'+v/100+';--i:'+i+'"></i>';}).join('')+'</div>';}
  function flow(a,mid,c){var n=mid.length;return '<div class="cs-flow"><div class="cs-box">'+a+'</div>'+ARROW.replace('N',1)+'<div class="cs-stack">'+mid.map(function(m,i){return '<div class="cs-box" style="--i:'+(i+2)+'">'+m+'</div>';}).join('')+'</div>'+ARROW.replace('N',n+2)+'<div class="cs-box out" style="--i:'+(n+3)+'">'+c+'</div></div>';}
  function src(t){return '<p class="cs-src">'+t+'</p>';}
  var DECK='slides/itadatahack-2025/';
  var NAMES=['title','the team','the problem in Task 1','same proportions in training and validation','variables on the same scale','Random Forest and G-Mean','the problem in Task 2','feature engineering','filling the missing values','oversampling','bagging','the LightGBM model','thank you'];

  var TASKS=[[
    {nav:'Data',view:'Chart',slides:[3],title:'Understand the data',
     key:'Each trace has 12 numbers, such as its duration, reads and writes, and one label: normal, or one of four kinds of problem.',
     why:'Seven traces in ten are normal. Always answering “no anomaly” would be right 71% of the time and catch nothing, so the rare cases needed special care.',
     cap:'Share of traces by category',
     fig:bar('No anomaly',71,'71.0%',1)+bar('Network',14.7,'14.7%')+bar('Data',10,'10.0%')+bar('Process',2.9,'2.9%')+bar('System',1.3,'1.3%'),
     code:'train = pd.read_csv("training_categoria.dsv", sep=";")\n\nX = train.drop(["TRACE_ID", "ANOMALY", "ANOMALY_CATEGORY"], axis=1)\ny = train["ANOMALY_CATEGORY"]'},
    {nav:'Preparation',view:'Chart',slides:[4,5],title:'Split and scale',
     key:'We learned from 80% of the labelled traces and kept 20% aside to check the model on cases it had never seen.',
     why:'Both parts keep the same mix of categories. We also put every feature on a common scale, since some are single digits and others reach hundreds of billions.',
     cap:'How we split the 119,860 labelled traces',
     fig:'<div class="cs-split"><div><i></i><b>95,888</b>Training</div><div><i></i><b>23,972</b>Validation</div></div>',
     code:'X_train, X_val, y_train, y_val = train_test_split(\n    X, y, test_size=0.2, random_state=42, stratify=y\n)\n\nscaler = StandardScaler()\nX_train = scaler.fit_transform(X_train)\nX_val = scaler.transform(X_val)\nX_test = scaler.transform(test.drop("TRACE_ID", axis=1))'},
    {nav:'Model',view:'Diagram',slides:[6],title:'Train a Random Forest',
     key:'A decision tree sorts traces with simple tests, such as “is the duration above this value?”. We combined 300 of them.',
     why:'A single tree tends to memorise its data. Many varied trees make different mistakes, which partly cancel out. Errors on rare categories counted more.',
     cap:'From one trace to one category',
     fig:flow('<b>Trace</b>12 features',['Tree 1','Tree 2','…','Tree 300'],'<b>Category</b>most supported'),
     code:'clf = RandomForestClassifier(\n    n_estimators=300,\n    class_weight="balanced",\n    random_state=42\n)\nclf.fit(X_train, y_train)'},
    {nav:'Results',view:'Chart',slides:[6],title:'Read the results',
     key:'The model is dependable on normal traces, network and data problems, and weak on process and system problems.',
     why:'Those two had the fewest examples: 699 and 313 of the 23,972 validation traces. The G-Mean runs from 0 to 1 and falls when traces of a category are missed.',
     cap:'G-Mean by category, validation set',
     fig:bar('No anomaly',100,'1.00',1)+bar('Network',89,'0.89',1)+bar('Data',82,'0.82',1)+bar('Process',50,'0.50')+bar('System',17,'0.17'),
     code:'y_pred = clf.predict(X_val)\n\ngmean = geometric_mean_score(y_val, y_pred, average=\'weighted\')\nprint("G-Mean Weighted:", gmean)'}
  ],[
    {nav:'Target',view:'Table',slides:[7],title:'Define the target',
     key:'The four kinds of problem from Task 1 break down into 14 specific faults. With “no anomaly”, that makes 15 answers.',
     why:'The category says where to look; the exact fault says what to repair.',
     cap:'The 14 faults, by category',
     fig:table(['Category','Faults','What happens'],[['Process','killDN, suspendDN','The storage process is stopped or paused'],['Network','slowHDFS, slowDN, disconnectDN','The connection slows down or drops'],['Data','corruptBlk, corruptMeta, lossBlk, lossMeta, cutBlk, cutMeta','File blocks or their metadata are altered, deleted or cut'],['System','panicDN, deadDN, readOnlyDN','The machine crashes or becomes read-only']])+src('DN is a datanode, a machine that stores the files. Blk is a block, one piece of a file.'),
     code:'train = pd.read_csv("training_tipologia.dsv", sep=";")\n\nX = train[feature_cols].copy()\ny = train["ANOMALY_TYPE"].copy()'},
    {nav:'Features',view:'Table',slides:[8,9],title:'Build better features',
     key:'We combined existing numbers into five new ones, mostly ratios.',
     why:'Many reads may be normal for a large operation and suspicious for a small one. Ratios put both on equal terms.',
     cap:'The five features we built',
     fig:table(['New feature','How it is computed'],[['Duration per event','Average duration ÷ events'],['Reads per datanode','Reads ÷ datanodes'],['Writes per datanode','Writes ÷ datanodes'],['Remote calls per event','Remote calls ÷ events'],['Events and clients','Events × clients']]),
     code:'df[\'AVG_DURATION_PER_EVENT\'] = df[\'AVG_DURATION\'] / (df[\'NUM_EVENTS\'] + 1e-6)\ndf[\'READ_PER_DN\'] = df[\'READ_OPERATION\'] / (df[\'NUM_DATANODES\'] + 1e-6)\ndf[\'WRITE_PER_DN\'] = df[\'WRITE_OPERATION\'] / (df[\'NUM_DATANODES\'] + 1e-6)\ndf[\'RPC_PER_EVENT\'] = df[\'RPC_OPERATION\'] / (df[\'NUM_EVENTS\'] + 1e-6)\ndf[\'EVENTS_CLIENTS\'] = df[\'NUM_EVENTS\'] * df[\'NUM_CLIENTS\']\n\nimputer = SimpleImputer(strategy=\'median\')\nX = pd.DataFrame(imputer.fit_transform(X), columns=X.columns)'},
    {nav:'Balance',view:'Chart',slides:[10],title:'Balance the classes',
     key:'Most faults are rare, so we repeated their traces until all 15 classes were equally frequent.',
     why:'Otherwise a model could overlook them and still seem accurate. We did this on five random samples of 45,000 traces, one per model.',
     cap:'Traces per class',
     fig:'<div class="cs-toggle" role="group" aria-label="Show classes"><button type="button" aria-pressed="false">Before</button><button type="button" aria-pressed="true">After</button></div>'+cols([100,20,2.6,2.3,2.3,2.2,2.2,2.2,2.2,2.2,1.6,1.1,1,.9,.3])+'<div class="cs-legend"><span><i class="hi"></i>No anomaly</span><span><i></i>The 14 faults</span></div>'+src('Approximate heights, read from our slides.'),
     code:'for cls in df_subset[\'target\'].unique():\n    df_cls = df_subset[df_subset[\'target\'] == cls]\n    if len(df_cls) < max_count:\n        df_cls_resampled = resample(df_cls, replace=True, n_samples=max_count, random_state=42+i)\n        df_list.append(df_cls_resampled)\n    else:\n        df_list.append(df_cls)'},
    {nav:'Models',view:'Diagram',slides:[11],title:'Combine five models',
     key:'We trained one LightGBM model per sample. Each gives a probability for every class; we averaged them and kept the highest.',
     why:'Each model builds 300 small trees in sequence, every one correcting those before it. Averaging five makes the answer depend less on any one sample.',
     cap:'From one trace to one fault',
     fig:flow('<b>Trace</b>20 features',['Model 1','Model 2','Model 3','Model 4','Model 5'],'<b>Fault</b>most likely on average'),
     code:'# Inside the loop, once per model\nmodel.fit(X_balanced, y_balanced)\npred_probs += model.predict_proba(X_test)\n\n# After the loop: average, then keep the most likely class\npred_probs /= n_models\ny_test_pred = le.inverse_transform(np.argmax(pred_probs, axis=1))'},
    {nav:'Signals',view:'Chart',slides:[12],title:'See what mattered',
     key:'Time is the strongest signal: four of the five most used features measure duration.',
     why:'Two of the features we built made the top ten, one of them in fourth place.',
     cap:'Features the model used most',
     fig:'<div style="--w:186px;--wm:158px">'+[['Shortest duration',100],['Average children per node',86.3],['Average duration',80.8],['Duration per event',77.7,1],['Longest duration',75.2],['Most nodes per level',32.3],['Events',29.2],['Most children per node',28],['Events and clients',23.4,1],['Average nodes per level',23.1]].map(function(r){return bar(r[0],r[1],'',r[2]);}).join('')+'</div><div class="cs-legend"><span><i class="hi"></i>Built by us</span><span><i></i>Original</span></div>'+src('Nodes and children describe the shape of a trace, drawn as a tree of events.'),
     code:'model = LGBMClassifier(\n    n_estimators=300,\n    learning_rate=0.05,\n    num_leaves=32,\n    class_weight=\'balanced\',\n    subsample=0.8,\n    colsample_bytree=0.8,\n    random_state=42+i,\n    n_jobs=-1,\n    verbose=-1\n)'}
  ]];

  function balance(step,after){
    var c=step.querySelector('.cs-cols');if(!c)return;
    c.classList.toggle('after',after);
    step.querySelectorAll('.cs-toggle button').forEach(function(b,i){b.setAttribute('aria-pressed',(i===1)===after);});
  }
  // Numbers next to the bars count up together with them
  function count(b){
    var end=parseFloat(b.textContent),dec=(b.textContent.split('.')[1]||'').replace(/\D/g,'').length,unit=b.textContent.replace(/[\d.]/g,''),t0=null;
    function tick(t){if(t0===null)t0=t;var p=Math.min(1,(t-t0)/1000);b.textContent=(end*(1-Math.pow(1-p,3))).toFixed(dec)+unit;if(p<1)requestAnimationFrame(tick);}
    requestAnimationFrame(tick);
  }
  function play(el){
    el.classList.remove('wait');
    el.querySelectorAll('.cs-bar b').forEach(count);
    if(el.querySelector('.cs-cols')){var id=++playing;setTimeout(function(){if(id===playing)balance(el,true);},1300);}
  }
  function watch(){
    if(calm)return;
    if(seen)seen.disconnect();
    seen=new IntersectionObserver(function(es){es.forEach(function(e){if(e.isIntersecting){seen.unobserve(e.target);play(e.target);}});},{root:box,threshold:.3});
    out.querySelectorAll('.cs-text,.cs-fig').forEach(function(el){el.classList.add('wait');balance(el,false);seen.observe(el);});
  }
  // The bar under the tabs follows the reading position
  function follow(){
    ticking=false;
    var line=nav.getBoundingClientRect().bottom,steps=out.children,n=steps.length,cur=0,done=0;
    for(var i=0;i<n;i++){var r=steps[i].getBoundingClientRect();if(r.top<=line+90){cur=i;done=(i+Math.min(1,Math.max(0,(line+90-r.top)/r.height)))/n;}}
    Array.prototype.forEach.call(jump.querySelectorAll('button'),function(b,k){if(k===cur)b.setAttribute('aria-current','step');else b.removeAttribute('aria-current');});
    jump.querySelector('i').style.transform='scaleX('+done+')';
  }
  function top(el){return box.scrollTop+el.getBoundingClientRect().top-box.getBoundingClientRect().top-nav.offsetHeight;}
  // Each step can show its picture, its code or its slide in the same place
  function views(s,i){
    return '<div class="cs-view" role="group" aria-label="Show for this step">'+[s.view,'Code',s.slides.length>1?'Slides':'Slide'].map(function(n,k){return '<button type="button" aria-pressed="'+(k===0)+'">'+n+'</button>';}).join('')+'</div>'+
      '<div class="cs-pane"><p class="cs-cap">'+s.cap+'</p>'+s.fig+'</div>'+
      '<div class="cs-pane" hidden><pre tabindex="0">'+window.hiPython(s.code)+'</pre><button class="cs-more" type="button" data-step="'+i+'">Find it in the full script</button></div>'+
      '<div class="cs-pane" hidden>'+s.slides.map(function(n){return '<button class="cs-shot" type="button" data-slide="'+n+'" aria-label="Enlarge slide '+n+'"><img data-src="'+DECK+n+'.png" alt="Slide '+n+' of our presentation: '+NAMES[n-1]+'" width="1600" height="900"></button>';}).join('')+'</div>';
  }
  function pick(group,b){Array.prototype.forEach.call(group.children,function(x){x.setAttribute('aria-pressed',x===b);});return Array.prototype.indexOf.call(group.children,b);}
  function turn(b){
    var fig=b.closest('.cs-fig'),panes=fig.querySelectorAll('.cs-pane');
    if(!fig.style.minHeight)fig.style.minHeight=fig.offsetHeight+'px'; // the page must not jump
    var k=pick(b.parentNode,b);
    panes.forEach(function(p,i){p.hidden=i!==k;});
    panes[k].querySelectorAll('img[data-src]').forEach(function(m){m.src=m.dataset.src;m.removeAttribute('data-src');});
  }
  function render(){
    playing++;
    for(var i=0;i<tabs.length;i++)tabs[i].setAttribute('aria-pressed',i===task);
    jump.innerHTML=TASKS[task].map(function(s){return '<button type="button">'+s.nav+'</button>';}).join('')+'<i></i>';
    out.innerHTML=TASKS[task].map(function(s,i){return '<article class="cs-step"><div class="cs-text"><h4>'+(i+1)+'. '+s.title+'</h4><p class="cs-key-line">'+s.key+'</p><p>'+s.why+'</p></div><figure class="cs-fig">'+views(s,i)+'</figure></article>';}).join('');
    out.querySelectorAll('.cs-fig').forEach(function(f){f.querySelectorAll('.cs-bar').forEach(function(b,i){b.style.setProperty('--i',i);});});
    other.textContent=task===0?'Continue to Task 2':'Back to Task 1';
  }
  function show(t){
    task=t;render();
    var y=top(out);if(box.scrollTop>y)box.scrollTop=y;
    watch();follow();
  }
  Array.prototype.forEach.call(tabs,function(b,k){b.addEventListener('click',function(){if(k!==task)show(k);});});
  other.addEventListener('click',function(){show(1-task);tabs[task].focus({preventScroll:true});});
  jump.addEventListener('click',function(e){
    var b=e.target.closest('button');if(!b)return;
    box.scrollTo({top:top(out.children[Array.prototype.indexOf.call(jump.children,b)])+1,behavior:calm?'auto':'smooth'});
  });
  out.addEventListener('click',function(e){
    var b=e.target.closest('button');if(!b)return;
    if(b.closest('.cs-toggle')){playing++;balance(b.closest('.cs-step'),b===b.parentNode.lastElementChild);}
    else if(b.closest('.cs-view'))turn(b);
    else if(b.dataset.slide){from=b.closest('.cs-step');file(0);deck.go(+b.dataset.slide);reach();}
    else if(b.dataset.step){from=b.closest('.cs-step');file(task+1,TASKS[task][+b.dataset.step].code).then(reach);}
  });
  box.addEventListener('scroll',function(){if(!ticking){ticking=true;requestAnimationFrame(follow);}},{passive:true});
  // Full material: the whole deck and the two scripts
  var fileTabs=document.getElementById('csFileTabs'),act=document.getElementById('csAct'),deck=document.getElementById('csDeck'),script=document.getElementById('csScript'),raw={},shown=0,from=null,opened=false;
  function reach(){var f=document.getElementById('csFiles');box.scrollTo({top:box.scrollTop+f.getBoundingClientRect().top-box.getBoundingClientRect().top-20,behavior:calm?'auto':'smooth'});}
  function file(k,mark){
    shown=k;pick(fileTabs,fileTabs.children[k]);deck.hidden=k>0;script.hidden=k===0;
    // The scripts live once, in projects/itadatahack-2025, and are read from GitHub
    var url='https://raw.githubusercontent.com/AlexCambier/alexcambier.github.io/main/projects/itadatahack-2025/task-'+k+'.py';
    var back=from&&from.isConnected?'<button class="btn btn-sm" type="button" data-back>Back to step '+(Array.prototype.indexOf.call(out.children,from)+1)+'</button>':'';
    act.innerHTML=back+(k?'<button class="btn btn-sm" type="button">Copy</button>':'');
    if(!k)return Promise.resolve();
    return (raw[k]?Promise.resolve(raw[k]):fetch(url).then(function(r){if(!r.ok)throw 0;return r.text();})).then(function(t){
      raw[k]=t;if(shown!==k)return;
      var want=mark?mark.split('\n').map(function(l){return l.trim();}).filter(function(l){return l.length>3;}):[],lines=t.replace(/\s+$/,'').split('\n');
      script.innerHTML=window.hiPython(lines.join('\n')).split('\n').map(function(l,i){return '<span class="l'+(want.indexOf(lines[i].trim())>=0?' on':'')+'">'+(l||' ')+'</span>';}).join('');
      var on=script.querySelector('.on');script.scrollTop=on?on.offsetTop-script.offsetTop-60:0;script.scrollLeft=0;
    }).catch(function(){script.textContent='The file could not be loaded. Please try again.';});
  }
  fileTabs.addEventListener('click',function(e){var b=e.target.closest('button');if(b)file(Array.prototype.indexOf.call(fileTabs.children,b));});
  act.addEventListener('click',function(e){var b=e.target.closest('button');if(b&&b.hasAttribute('data-back')){box.scrollTo({top:top(from)+1,behavior:calm?'auto':'smooth'});return;}if(b&&raw[shown])navigator.clipboard.writeText(raw[shown]).then(function(){b.textContent='Copied';setTimeout(function(){b.textContent='Copy';},1800);});});

  render();follow();file(0);
  // Start the animations when the window opens, not while it is hidden
  new MutationObserver(function(){if(modal.classList.contains('active')&&!opened){opened=true;watch();follow();}}).observe(modal,{attributes:true,attributeFilter:['class']});
})();
