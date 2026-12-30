// Render the fitted values returned by R. Ratios enter on the link scale;
// predictions enter on the response scale. The caller controls the device.
function ggModels(m,pred=false,refit=false) {
  const clean=s=>String(s).replace(/[\u0000-\u001f\u007f]/g,' ').trim()
  const q=s=>JSON.stringify(clean(s))
  const wrap=(s,width)=>Array.from(clean(s)).reduce((ls,c)=>{
    let i=ls.length-1
    if(Array.from(ls[i]).length>=width){
      const cut=ls[i].lastIndexOf(' ')
      if(cut>=width/2){ls.push(ls[i].slice(cut+1));ls[i]=ls[i].slice(0,cut)}
      else ls.push('')
      i++
    }
    if(c!==' '||ls[i].length)ls[i]+=c
    return ls
  },['']).join('\n')
  const quotedWrap=(s,w)=>JSON.stringify(wrap(s,w))
  const ratio=!pred && !!m.ratio
  const vals=[],labels=[],centres=[],rules=[]
  const hasCrude=!pred && m.rows.slice(1).some(r=>r.crude!=null)
  const measure=pred?(
    m.family==='logistic'?'Standardised probability':
    m.family==='risk'?'Standardised fitted risk':
    ['poisson','negbin'].includes(m.family)?(m.options?.exposure?'Rate per unit exposure':'Standardised expected count'):'Standardised mean'
  ):m.spec.measure
  let bottom=0
  function row(label,all){
    const lines=wrap(label,30)
    const size=Math.max(1,all.length,lines.split('\n').length*.61)
    const mid=bottom-size/2
    if(labels.length)rules.push(bottom)
    labels.push(JSON.stringify(lines));centres.push(mid)
    for(let i=0;i<all.length;i++){
      const [series,est,lo,hi]=all[i]
      if(![est,lo,hi].every(Number.isFinite)||lo>est||hi<est) throw Error('Invalid figure values. Check model estimates and intervals.')
      vals.push({series,est,lo,hi,at:mid+(all.length-1)/2-i})
    }
    bottom-=size
  }
  if(pred){
    for(const r of m.pred||[]) row(clean(r.g)+'  /  '+clean(r.x),[['Prediction',r.mean,r.lo,r.hi]])
  }else{
    m.rows.slice(1).forEach((r,i)=>{
      const all=[]
      if(r.crude!=null)all.push(['Crude',r.crude.estimate,r.crude.lo,r.crude.hi])
      all.push([m.xs?.length===1?'Model':'Adjusted',r.estimate,r.lo,r.hi])
      row(termName(m.terms[i+1]),all)
    })
  }
  if(!vals.length)throw Error('No estimates to plot.')
  const vector=(a)=>'c('+a.join(',')+')'
  const sub=pred?'N = '+m.n+'    |    Rows: '+clean(m.xs[1].label)+'  /  '+clean(m.xs[0].label)+'    |    Pointwise 95% CIs':
    'N = '+m.n+'    |    '+measure+' (95% CI)'+(ratio?'    |    Logarithmic axis':'')
  const axis=pred?measure+' of '+clean(m.y.label):measure
  const legend=hasCrude?'top':'none'
  const names=Array.from(new Set(vals.map(a=>a.series)))
  const colours=names.map(n=>q(n==='Crude'?'#687580':'#00665E'))
  const shape=names.map(n=>n==='Crude'?1:15)
  const coords=refit?(pred?'qs_pred[,c(3,5,6),drop=FALSE]':'rbind('+m.rows.slice(1).flatMap((r,i)=>[...r.crude?['qs_crude['+(i+1)+',c(1,5,6)]']:[],'coef_tab['+(i+(ratio?1:2))+',c(1,5,6)]']).join(',')+')'):null
  return `local({
  ${refit?'coords <- '+coords:''}
  d <- data.frame(pos=${vector(vals.map(v=>v.at))}, estimate=${refit?'coords[,1]':vector(vals.map(v=>v.est))},
      lower=${refit?'coords[,2]':vector(vals.map(v=>v.lo))}, upper=${refit?'coords[,3]':vector(vals.map(v=>v.hi))},
      series=factor(${vector(vals.map(v=>q(v.series)))},levels=${vector(names.map(q))}))
  ${ratio?'d[c("estimate","lower","upper")] <- exp(d[c("estimate","lower","upper")])\n  if(any(!is.finite(as.matrix(d[,2:4]))) || any(d[,2:4]<=0)) stop("Ratio outside plotting limits.")':''}
  format_ci <- function(a,b,c) {
    v <- c(a,b,c)
    dec <- 2L
    while(dec<6L && (round(b,dec)==round(c,dec) || any(v!=0 & round(v,dec)==0)${ratio?' || any(v!=1 & round(v,dec)==1)':''})) dec <- dec+1L
    out <- if(any(abs(v)>=1e5) || any(v!=0 & abs(v)<1e-5)) sprintf("%.4g",v) else sprintf("%.*f",dec,v)
    paste0(out[1]," (",out[2]," to ",out[3],")")
  }
  printed <- mapply(format_ci,d$estimate,d$lower,d$upper,USE.NAMES=FALSE)
  p <- ggplot(d,aes(x=estimate,y=pos,colour=series)) +
    ${rules.length?'geom_hline(yintercept='+vector(rules)+',colour="#E1E8E9",linewidth=.28) +':''}
    ${pred?'':'geom_vline(xintercept='+(ratio?'1':'0')+',linetype="dashed",colour="#465861",linewidth=.45) +'}
    geom_errorbar(aes(xmin=lower,xmax=upper), orientation="y",width=.21,linewidth=.65) +
    geom_point(aes(shape=series),size=2.9,stroke=1) +
    scale_colour_manual(name=NULL,values=${vector(colours)}) +
    scale_shape_manual(name=NULL,values=${vector(shape)}) +
    ${ratio?'scale_x_log10(breaks=scales::breaks_log(n=4),labels=scales::label_number(),expand=expansion(mult=.07))':'scale_x_continuous(n.breaks=5,expand=expansion(mult=.07))'} +
    scale_y_continuous(breaks=${vector(centres)},labels=${vector(labels)},
        limits=c(${bottom},0),expand=c(0,0),
        sec.axis=dup_axis(name=NULL,breaks=d$pos,labels=printed)) +
    labs(x=${quotedWrap(axis,54)},y=NULL,title=${quotedWrap(title(m),66)},subtitle=${quotedWrap(sub,90)}) +
    theme_minimal(base_size=11,base_family="sans") +
    theme(text=element_text(colour="#173443"),
      plot.title=element_text(size=14,face="bold",lineheight=1.12),
      plot.title.position="plot",plot.subtitle=element_text(size=10,margin=margin(b=8)),
      plot.margin=margin(12,14,12,14),plot.background=element_rect(fill="white",colour=NA),
      panel.grid.minor=element_blank(),panel.grid.major.y=element_blank(),
      panel.grid.major.x=element_line(colour="#E0E7E9",linewidth=.3),
      axis.text.x=element_text(size=9,colour="#173443"),
      axis.text.y.left=element_text(size=10,colour="#173443",hjust=0,margin=margin(r=10)),
      axis.text.y.right=element_text(size=9.5,colour="#173443",hjust=1,margin=margin(l=10)),
      axis.title.x=element_text(size=10,margin=margin(t=8)),
      legend.position="${legend}",legend.justification="left",legend.key.width=grid::unit(1,"cm"))
  print(p)
})`
}
