'use strict'
;(()=>{
const $=(s,parent=document)=>parent.querySelector(s)
const $$=(s,parent=document)=>[...parent.querySelectorAll(s)]
const icon=n=>'<svg class="icon i-'+n+'" aria-hidden="true"><use href="#i-'+n+'"/></svg>'
const html=s=>String(s).replaceAll('&','&amp;').replaceAll('<','&lt;').replaceAll('>','&gt;').replaceAll('"','&quot;')
const wrap=document.documentElement
const projects=JSON.parse($('#projects-data').textContent)
const cards=$$('.project'), caseDialog=$('#case'), menu=$('#menu'),nav=$('#navigation')
const reduced=matchMedia('(prefers-reduced-motion: reduce)')
const theme=$('#theme'), canvas=$('#field')
const dark=()=>wrap.dataset.theme==='dark'
function syncTheme(){
  const label=dark()?'Switch to light mode':'Switch to dark mode'
  theme.setAttribute('aria-label',label)
  theme.title=label
  $('meta[name=theme-color]').content=dark()?'#0e1a1b':'#faf9f5'
}
syncTheme()
theme.addEventListener('click',()=>{
  wrap.dataset.theme=dark()?'light':'dark'
  try{localStorage.setItem('kf-appearance',wrap.dataset.theme)}catch{}
  syncTheme()
  drawField()
})
function openNav(open){
  menu.setAttribute('aria-expanded',String(open))
  nav.classList.toggle('open',open)
}
menu.addEventListener('click',()=>openNav(!nav.classList.contains('open')))
document.addEventListener('keydown',e=>{
  if(!nav.classList.contains('open'))return
  if(e.key==='Escape'){openNav(false);menu.focus()}
  if(e.key==='Tab'&&e.target===menu&&!e.shiftKey){e.preventDefault();$('a',nav).focus()}
})
document.addEventListener('focusin',e=>{if(!nav.contains(e.target)&&!menu.contains(e.target))openNav(false)})
document.addEventListener('click',e=>{if(!menu.contains(e.target))openNav(false)})
const navPairs=[...$$('a',nav),$('.head-contact')].map(a=>[a,$(a.hash)])
function updateNav(){
  const marker=$('#site-header').offsetHeight+Math.min(innerHeight*.28,210)
  const current=scrollY+innerHeight>=document.documentElement.scrollHeight-4?'contact':
    navPairs.filter(([,el])=>el.getBoundingClientRect().top<=marker).at(-1)?.[1]?.id
  for(const [a,el] of navPairs){
    if(el.id===current)a.setAttribute('aria-current','location')
    else a.removeAttribute('aria-current')
  }
}
window.addEventListener('scroll',updateNav,{passive:true})
window.addEventListener('resize',()=>{if(innerWidth>850)openNav(false);updateNav()})
updateNav()

// Original dot pattern around the portrait. Positions are decorative, not observations.
function drawField(){
  const ctx=canvas.getContext('2d')
  if(!ctx)return
  const w=canvas.clientWidth,h=canvas.clientHeight,scale=Math.min(devicePixelRatio||1,2)
  if(w===0||h===0)return
  canvas.width=Math.round(w*scale);canvas.height=Math.round(h*scale)
  ctx.scale(scale*w/930,scale*h/608)
  let seed=381
  const rand=()=>((seed=Math.imul(seed,1664525)+1013904223>>>0)/4294967296)
  const dot=(x,y,r,c,a)=>{ctx.beginPath();ctx.fillStyle=c;ctx.globalAlpha=a;ctx.arc(x,y,r,0,Math.PI*2);ctx.fill()}
  const forest=dark()?'#9ee3c9':'#136d61', rust=dark()?'#ffa77c':'#d96f40'
  for(let i=0;i<80;i++){
    const x=i*12+2,edge=Math.min(1,x/167,(937-x)/100)
    for(let j=0;j<52;j++){
      const y=j*12+2
      const u=x/930,v=y/608,dist=Math.hypot((x-436)/(930/600*0.65),(y-301))
      const weight=.78*Math.exp(-Math.pow((v-.43-.19*Math.sin(u*6.8-1.6))/.165,2))
      const k=Math.max(0,edge)*Math.min(1,Math.max(0,(dist-197)/88))
      if(rand()<.38*k)dot(x,y,.62+rand()*.55,forest,.11+rand()*.13)
      if(rand()<weight*k*.65)dot(x+rand()*12-6,y+rand()*12-6,rand()*2.2+.65,rand()<.13?rust:forest,.22+rand()*.48)
    }
  }
  for(let i=0;i<11;i++){
    const t=i/10
    for(let n=0;n<118;n++){
      const x=n*8,y=312+139*Math.sin(x/154-1.48)+94*(t-.5)*Math.sin(x/218+.6)+20*Math.sin(x/77+t*1.25)
      const fade=Math.max(0,Math.min(1,(x-8)/154,(925-x)/118))
      dot(x,y,.5+t*.95,forest,(.12+.37*t)*fade)
    }
  }
  for(const [x,y,r] of [[112,319,4.2],[207,116,3.8],[684,422,5],[820,236,4.2],[174,416,2.4],[622,71,2.5]])dot(x,y,r,r>3.7?rust:forest,.93)
}
if(typeof ResizeObserver==='function'){const observer=new ResizeObserver(drawField);observer.observe(canvas)}
else window.addEventListener('resize',drawField)
drawField()

function choose(button,group){
  for(const b of $$('button',group))b.setAttribute('aria-pressed',String(b===button))
}
const groups=$('#subjects'), grid=$('.project-grid')
const filters=$$('button',groups)
const subjectHash=b=>b.dataset.subject==='All'?'#research':'#'+b.dataset.subject.toLowerCase().replaceAll(' ','-')
function filterProjects(button){
  choose(button,groups)
  const subject=button.dataset.subject
  grid.dataset.view=subject
  // Lead the subject view with the new case study. Preserve the editorial order in All.
  const priority=card=>card.dataset.name==='farmedge'?2:Number(card.matches('.repo'))
  const order=subject==='All'?cards:cards.slice().sort((a,b)=>priority(b)-priority(a))
  for(const card of order)card.hidden=!(subject==='All'||card.dataset.subject===subject)
  grid.replaceChildren(...order)
  $('#projects-status').textContent=cards.filter(c=>!c.hidden).length+' projects shown. '+(subject==='All'?'All subjects':subject)+'.'
  updateNav()
}
function visitSubject(){
  if(location.hash==='#project-farmedge'){
    filterProjects(filters.find(b=>b.dataset.subject==='Data science'))
    $('#project-farmedge').scrollIntoView({block:'start',behavior:'instant'})
    return
  }
  const match=filters.find(b=>subjectHash(b)===location.hash)
  if(match)filterProjects(match)
}
for(const button of filters)button.addEventListener('click',()=>{
  filterProjects(button)
  try{history.replaceState(null,'',subjectHash(button))}catch{/* File previews can restrict history. */}
})
window.addEventListener('hashchange',visitSubject)
visitSubject()
function showData(p,k){
  const d=p.data[k],out=$('#figure-content')
  let result=''
  if(d.bars){
    const number=new Intl.NumberFormat('en-GB',{minimumFractionDigits:d.digits??0,maximumFractionDigits:d.digits??1})
    result=d.bars.map(([title,val])=>'<div class="measure"><div class="measure-label"><span>'+html(title)+'</span><b>'+number.format(val)+(d.unit||'')+'</b></div><div class="track" aria-hidden="true"><span style="--fraction:'+(100*val/d.max)+'%"></span></div></div>').join('')
    if(d.scale)result+='<span class="scale">'+html(d.scale)+'</span>'
  }else if(p.chart==='timeline'){
    result='<div class="line-chart" aria-hidden="true">'+p.picks.map((label,j)=>'<span class="'+(j===k?'highlight':'')+'">'+label+' yrs</span>').join('')+'</div>'
  }else if(p.chart==='skip'||p.chart==='guide'){
    result='<div class="flow">'+d.flow.map(t=>'<span>'+html(t)+'</span>').join(icon('right'))+'</div>'
  }else if(p.chart==='speech'){
    result='<div class="pairs"><strong>'+d.value+'</strong> speeches '+icon('right')+' <strong>'+d.value*(d.value-1)/2+'</strong> pairs</div>'
  }
  out.innerHTML=result+'<p class="caption">'+html(d.caption)+'</p>'
}
function showProject(project){
  const p=project
  $('#case-subject').textContent=p.subject+' · '+p.status
  const source=p.source?'<a class="text-link" href="'+html(p.source.url)+'" target="_blank" rel="noopener noreferrer">'+html(p.source.caption)+icon('diagonal')+'</a>':''
  $('#case-content').innerHTML='<h2 id="case-title">'+html(p.title)+'</h2><p>'+html(p.summary)+'</p>'+
    '<div class="exhibit"><h3 id="chart-name">'+html(p.label)+'</h3><div class="choices" role="group" aria-labelledby="chart-name">'+
    p.picks.map((label,i)=>'<button type="button" aria-pressed="'+(i===0)+'">'+html(label)+'</button>').join('')+
    '</div><div id="figure-content" aria-live="polite" aria-atomic="true"></div></div><p>'+html(p.takeaway)+'</p>'+
    '<div class="case-footer"><span class="method">'+html(p.methods)+'</span>'+source+'</div>'
  if(p.home){
    const buttons=document.querySelector('#project-'+p.slug+' .repo-links').cloneNode(true)
    if(p.references||p.challenge){
      const extra=$('a',buttons).cloneNode(true)
      extra.href=p.references||p.challenge
      extra.removeAttribute('aria-label')
      extra.firstChild.textContent=p.challenge?'Zindi challenge':'References'
      buttons.insertBefore(extra,buttons.lastElementChild)
    }
    $('.exhibit',caseDialog).before(buttons)
  }
  const group=$('.choices',caseDialog)
  $$('button',group).forEach((b,k)=>b.addEventListener('click',()=>{choose(b,group);showData(p,k)}))
  showData(p,0)
  caseDialog.showModal()
  caseDialog.scrollTop=0
}
$$('[data-project]').forEach(btn=>btn.addEventListener('click',()=>showProject(projects.find(x=>x.slug===btn.dataset.project))))
for(const dialog of $$('dialog')){
  $('[data-close]',dialog).addEventListener('click',()=>dialog.close())
  dialog.addEventListener('click',e=>{
    if(e.target!==dialog)return
    const box=dialog.getBoundingClientRect()
    if(e.clientX<box.left||e.clientY<box.top||e.clientX>box.right||e.clientY>box.bottom)dialog.close()
  })
}
$('#credits').addEventListener('click',()=>$('#site-notes').showModal())
const search=$('#search'),type=$('#type'),year=$('#year'),more=$('#more'),reset=$('#reset-search')
const normalize=s=>s.toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g,'').replace(/[^a-z0-9]+/g,' ').trim()
const works=$$('#pub-list>li').map(li=>({li,words:normalize([li.innerText,li.textContent,li.dataset.key,li.dataset.keywords].join(' '))}))
const pageSize=5
let limit=pageSize,results=works
function refresh(){
  const q=normalize(search.value).split(' ')
  results=works.filter(({li,words})=>(!type.value||li.dataset.kind===type.value)&&(!year.value||li.dataset.year===year.value)&&q.every(t=>words.includes(t)))
  const shown=results.slice(0,limit)
  for(const work of works){
    work.li.hidden=!shown.includes(work)
    if(work.li.hidden)$('details',work.li).open=false
  }
  $('#no-papers').hidden=results.length!==0
  $('#pub-count').textContent='Showing '+shown.length+' of '+results.length+' '+(results.length===1?'work':'works')
  reset.hidden=!(year.value||type.value||search.value)
  more.hidden=results.length<=pageSize
  more.innerHTML=limit<results.length?'Show all '+results.length+' works '+icon('down'):'Show fewer '+icon('up')
  updateNav()
}
function refine(){limit=pageSize;refresh()}
search.addEventListener('input',refine)
for(const field of [year,type])field.addEventListener('change',refine)
reset.addEventListener('click',()=>{search.value=type.value=year.value='';refine();search.focus({preventScroll:true})})
more.addEventListener('click',()=>{
  const growing=limit<results.length,idx=growing?limit:0
  limit=growing?results.length:pageSize
  refresh()
  const item=$('summary',results[idx].li)
  item.focus({preventScroll:true})
  ;(growing?item:$('#publications')).scrollIntoView({block:'start',behavior:reduced.matches?'instant':'smooth'})
})
refresh()
let toastTimer
async function copyText(str,success){
  try{
    await navigator.clipboard.writeText(str)
    const toast=$('#toast')
    clearTimeout(toastTimer)
    toast.textContent=success
    toastTimer=setTimeout(()=>toast.textContent='',2600)
  }catch{
    $('#manual-copy').value=str
    $('#copy-dialog').showModal()
    $('#manual-copy').select()
  }
}
$$('[data-citation]').forEach(b=>b.addEventListener('click',()=>copyText(b.dataset.citation,'Citation copied')))
$('#copy-email').addEventListener('click',()=>copyText($('.email').textContent.trim(),'Email address copied'))
})()

