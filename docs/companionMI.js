// Requires fitCode(m,true). Plotting uses the same posterior draws as the fit.
// No individual observations or imputed values are injected in the script.
function companionMI(m,kind='density') {
  if(kind!=='density')throw Error('Choose the observed and imputed density plot.')
  const names=m.xs.map(c=>JSON.stringify(String(c.label||c.name||'Predictor').replace(/[\u0000-\u001f\u007f]/g,' ').trim()))
  return `# QS_MI_DENSITY
  curves <- attr(qs_value, "qs_density",exact=TRUE)
  if (!length(curves)) stop("Re-run multiple imputation with density summaries enabled.")
  varNames <- c(${names.join(',')})
  nImp <- length(curves[[1]]$curves)
  # Each marginal density is normalised separately. The mean curve assigns
  # equal weight to each completed dataset, using imputed cells only.
  slices <- lapply(seq_along(curves),function(i){
    v <- curves[[i]]
    allK <- c(list(v$obs),v$curves)
    grid <- seq(min(vapply(allK,function(k) k$l,0)),max(vapply(allK,function(k) k$u,0)),length.out=256)
    Y <- vapply(allK,function(k){
      stats::approx(seq(k$l,k$u,length.out=length(k$y)),k$y,xout=grid,yleft=0,yright=0)$y
    },numeric(length(grid)))
    label <- varNames[v$index]
    if (nchar(label)>41) label <- paste0(substr(label,1,36),"...")
    panel <- paste0(label,"\\n",v$observed," observed, ",v$missing," missing")
    list(panel=panel, x=grid, observed=Y[,1L],average=rowMeans(Y[,-1L,drop=FALSE]),
         draws=if (v$missing>=5L) Y[,-1L,drop=FALSE] else NULL)
  })
  panels <- make.unique(vapply(slices,function(s) s$panel,""))
  main <- do.call(rbind,lapply(seq_along(slices),function(i) {
    s <- slices[[i]]
    data.frame(panel=panels[i],x=rep(s$x,2),y=c(s$observed,s$average),
               source=rep(c("Observed","Imputed (mean density)"),each=length(s$x)))
  }))
  main$panel <- factor(main$panel,levels=panels)
  main$source <- factor(main$source,levels=c("Observed","Imputed (mean density)"))
  thin <- do.call(rbind,lapply(seq_along(slices),function(i) {
    s <- slices[[i]]
    if(!is.null(s$draws)) data.frame(panel=panels[i],x=rep(s$x,nImp),
             y=as.numeric(s$draws),draw=rep(seq_len(nImp),each=length(s$x)))
  }))
  plot <- ggplot(main,aes(x=x,y=y))
  if (!is.null(thin)) {
    thin$panel <- factor(thin$panel,levels=panels)
    plot <- plot + geom_line(data=thin,aes(group=draw),colour="#BA6537",
                             alpha=max(.07,min(.30,3/nImp)),linewidth=.32)
  }
  note <- if (is.null(thin)) "Few missing values. Interpret the smoothed curves cautiously." else
          "Thin lines show individual imputations for variables with at least five missing values."
  plot <- plot +
    geom_line(aes(colour=source,linetype=source),linewidth=.95) +
    facet_wrap(~panel,scales="free",ncol=min(2L,length(curves))) +
    scale_colour_manual(name=NULL,values=c("#00665E","#A44015")) +
    scale_linetype_manual(name=NULL,values=c("solid","dashed")) +
    scale_y_continuous(expand=expansion(mult=c(0,.08))) +
    labs(title="Observed and imputed distributions",x="Predictor value",y="Density",
         subtitle=paste0(nImp," imputations. Each panel uses the same bandwidth for observed and imputed values."),
         caption=paste0(note,"\\nMarginal distributions can differ under missing at random. These plots do not assess convergence.")) +
    theme_minimal(base_size=11) +
    theme(text=element_text(colour="#173443"),plot.title=element_text(face="bold",size=15),
      plot.subtitle=element_text(size=10),strip.text=element_text(face="bold",size=10,colour="#173443"),
      axis.text=element_text(size=9,colour="#173443"),axis.title=element_text(size=10),
      plot.caption=element_text(size=9,hjust=0,colour="#445762",lineheight=1.2,margin=margin(t=10)),
      panel.grid.minor=element_blank(),panel.grid.major=element_line(colour="#E3EAED",linewidth=.3),
      plot.background=element_rect(fill="white",colour=NA),plot.margin=margin(12,16,12,16),
      panel.spacing=grid::unit(1.2,"lines"),legend.position="top",legend.justification="left",
      legend.key.width=grid::unit(1.3,"cm"))
  print(plot)`
}
