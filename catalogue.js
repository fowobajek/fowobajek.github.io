'use strict'
// Only the approved public repositories and project pages can refresh their cards.
;(() => {
  const year=document.getElementById('current-year')
  if(year) year.textContent=String(Math.max(2027,new Date().getFullYear()))
  if(!['https:','http:'].includes(location.protocol)) return

  const owner='fowobajek'
  const root='https://api.github.com/repos/'+owner+'/'
  const allowed=new Set(['novartis-breast-cancer-progression','nfl-big-data-bowl-2027','pawpost'])
  const hosted=new Map([['gfap-nfl','app'],['farmedge','report']])
  const formatter=new Intl.DateTimeFormat('en-GB',{day:'numeric',month:'short',year:'numeric',timeZone:'UTC'})
  const ttl=30*60*1000
  const options={credentials:'omit',referrerPolicy:'no-referrer',redirect:'error'}

  async function get(url,signal,html=false){
    const res=await fetch(url,{...options,signal})
    if(!res.ok) throw Error('Project source unavailable')
    return html?res.text():res.json()
  }
  async function readSource(name,id,signal){
    if(hosted.has(name) && hosted.get(name)===id){
      const [changes,html]=await Promise.all([
        get(root+'fowobajek.github.io/commits?path='+name+'&per_page=1',signal),
        get('/'+name+'/',signal,true)
      ])
      // Read the public description without executing the linked project.
      const meta=html.match(/<meta\s+name=["']description["']\s+content=["'][^>]*>/i)
      if(!meta || !Array.isArray(changes)) throw Error('Unexpected project metadata')
      const head=new DOMParser().parseFromString(meta[0],'text/html')
      return {updated:changes[0]?.commit?.committer?.date,description:head.querySelector('meta[name=description]')?.content}
    }
    if(!allowed.has(name)) throw Error('Unknown project')
    const repo=await get(root+name,signal)
    if(repo.full_name!==owner+'/'+name || String(repo.id)!==id || repo.private!==false ||
       repo.visibility!=='public' || repo.fork!==false || repo.disabled) throw Error('Unexpected repository')
    return {updated:repo.pushed_at,description:repo.description??''}
  }

  async function refresh(card){
    const {name,id,original}=card.dataset
    if(!allowed.has(name) && !hosted.has(name)) return
    const time=card.querySelector('time'), summary=card.querySelector('p')
    const baseline=time.dateTime, copy=summary.textContent
    const key='kf-project-v1:'+name+':'+id
    const render=data=>{
      if(!data || typeof data.description!=='string' || typeof data.updated!=='string' ||
        !Number.isFinite(Date.parse(data.updated)) || Date.parse(data.updated)<Date.parse(baseline)) return false
      const text=data.description.replace(/\s+/g,' ').trim()
      // Preserve editorial summaries until a project owner changes the source text.
      // Keep any source markup, URLs and commit messages out of the page.
      if(/<[^>]+>|https?:\/\/|[\u202A-\u202E\u2066-\u2069]/iu.test(text)) return false
      summary.textContent=text && text!==original ? (text.length>220?text.slice(0,217).trimEnd()+'…':text) : copy
      time.dateTime=data.updated
      time.textContent=formatter.format(new Date(data.updated))
      time.setAttribute('aria-label','Updated '+time.textContent)
      return true
    }
    try{
      const cached=JSON.parse(localStorage.getItem(key))
      const age=Date.now()-cached?.checked
      if(age>=0 && age<7*86400000 && render(cached) && age<ttl) return
    }catch{ /* Local storage may be unavailable. */ }
    const controller=new AbortController()
    const timer=setTimeout(()=>controller.abort(),9000)
    try{
      const data=await readSource(name,id,controller.signal)
      if(render(data)) localStorage.setItem(key,JSON.stringify({...data,checked:Date.now()}))
    }catch{ /* Keep the last valid card, including its original links. */ }
    finally{clearTimeout(timer)}
  }
  for(const card of document.querySelectorAll('#research article.repo')) refresh(card)
})()
