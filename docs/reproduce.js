'use strict'
// Keep the refit, verification and presentation separate. Form the cells from R objects.
function rTableCode(m,write=true){
 const q=JSON.stringify,vec=a=>'c('+a.map(x=>q(x)).join(',')+')'
 const [headers,...rows]=tableRows(m)
 let body
 if(m.family==='km')body=`
cells <- do.call(rbind,lapply(seq_along(km_parts),function(i) {
 v <- km_parts[[i]]
 c(group_labels[i],v[1:2],if(v[3]<0) "Not reached" else fmt(v[3]),v[4:8])
}))`.replace('cells <-','group_labels <- '+vec(rows.map(x=>x[0]))+'\ncells <-')
 else if(m.family==='table1')body=`
summarise_group <- function(g,keep=tbl_group==g) {
  vars <- z[keep,names(z)!="y",drop=FALSE]
  unlist(lapply(names(vars),function(nm) {
    x <- vars[[nm]]
    n <- sum(!is.na(x))
    stat <- if(is.factor(x)) {
      if(n) sprintf("%d (%.1f%%)",as.integer(table(x)),100*as.numeric(table(x))/n) else rep("—",nlevels(x))
    } else if(n) {
      v <- fmt(quantile(x,c(.25,.5,.75),na.rm=TRUE))
      paste0(v[2]," (",v[1],", ",v[3],")")
    } else "—"
    c(stat,if(anyNA(z[[nm]]))as.character(sum(is.na(x))))
  }),use.names=FALSE)
}
${m.t1?.tests?`tbl_rows <- vapply(tbl_vars,function(x) (if(is.factor(x)) nlevels(x) else 1L)+anyNA(x),numeric(1))
tbl_first <- function(v) unlist(lapply(seq_along(tbl_rows),function(i) c(v[i],rep("",tbl_rows[i]-1))),use.names=FALSE)
tbl_p <- ifelse(tbl_tests[,2]<0,"—",ifelse(tbl_tests[,2]<.001,"<0.001",sprintf("%.3f",tbl_tests[,2])))
tbl_test <- c("—","Chi-squared","Fisher exact","Wilcoxon rank-sum","Kruskal–Wallis","Fisher exact (simulated)")[tbl_tests[,1]+1]
`:''}cells <- cbind(${vec(rows.map(x=>x[0]))},${m.t1?.all?'summarise_group(NULL,rep(TRUE,nrow(z))),':''}do.call(cbind,lapply(levels(tbl_group),summarise_group))${m.t1?.tests?',tbl_first(tbl_p),tbl_first(tbl_test)':''})`
 else {
 const f=m.family,cox=f==='cox',mi=f==='impute',glmm=f==='glmm'
 const fit=cox?'matrix(actual[-(1:6)],ncol=10,byrow=TRUE)':mi?'matrix(actual,ncol=8,byrow=TRUE)':glmm?'matrix(actual[-(1:4)],ncol=6,byrow=TRUE)[-1,,drop=FALSE]':'as.matrix(qs_a$rows)'+(m.ratio?'[-1,,drop=FALSE]':'')
 body=`
# Rows follow the fitted design matrix. Keep standard errors on the link scale.
coef_tab <- ${fit}
ratios <- ${m.ratio?'TRUE':'FALSE'}
effects <- function(v) {
  x <- v[c(1,5,6)]
  if(ratios) x <- exp(x)
  digits <- 2L
  while(digits < 6L && (round(x[2],digits)==round(x[3],digits) ||
      (ratios && any(x!=1 & round(x,digits)==1)))) digits <- digits+1L
  vals <- fmt(x,digits)
  c(vals[1],paste(vals[2],"to",vals[3]))
}
pvalue <- function(x) ifelse(x<.001,"<0.001",sprintf("%.3f",x))
terms_qs <- ${vec(rows.map(x=>x[0]))}
stopifnot(length(terms_qs)==nrow(coef_tab))
${m.options.crude?`crude <- rep("—",nrow(coef_tab))
if(nrow(qs_crude)) for(i in seq_len(nrow(qs_crude))) {
 v <- effects(qs_crude[i,])
 crude[i+${m.ratio?0:1}] <- paste0(v[1]," (",v[2],")")
}`:''}
cells <- cbind(terms_qs,${m.options.crude?'crude,':''}t(apply(coef_tab,1,effects)),fmt(coef_tab[,2]),pvalue(coef_tab[,4])${mi?',fmt(coef_tab[,7],1),fmt(coef_tab[,8],3)':cox?',pvalue(coef_tab[,10])':''})`
 }
 return `
sci <- function(x) sub("e-0","e-",sub("e[+]0","e+",sprintf("%.2e",x)))
fmt <- function(x,d=2L) ifelse(x!=0 & (abs(x)<.5*10^(-d) | abs(x)>=1e5),sci(x),sprintf("%.*f",as.integer(d),x))
${m.special?'fmt <- function(x) ifelse(x!=0 & (abs(x)<.01 | abs(x)>=1e5),sci(x),as.character(as.numeric(sprintf("%.2f",x))))':''}
${body}
headers <- ${vec(headers)}
stopifnot(ncol(cells)==length(headers),nrow(cells)==${rows.length})
tab <- as.data.frame(cells,stringsAsFactors=FALSE)
names(tab) <- paste0("col",seq_along(headers))
caption <- ${q(title(m))}
foot <- ${q(note(m))}
method <- ${q(methods(m))}
cautions <- ${m.warnings.length?vec(m.warnings):'character()'}
${write?'write.table(tab,"results-table.csv",sep=",",col.names=headers,row.names=FALSE,qmethod="double",fileEncoding="UTF-8")':''}
${m.vifGrid?'write.csv(qs_vif,"collinearity.csv")':''}
${m.pred?.length?'write.csv(qs_pred,"predictions.csv",row.names=FALSE)':''}`
}
function rPublication(m){
 const q=JSON.stringify
 const kinds=choicesForPlot(m),figs=[],blocks=[]
 for(const k of kinds){
  let focus=Number.isInteger(m.focus)&&m.focus>=0&&m.focus<m.xs.length?m.focus:0
  if(k==='kmgroup'&&(m.focus===-1||!m.cols[focus+1]?.[2]||m.cols[focus+1][2].length>6))focus=-1
  const data={...m,focus},file=plotKey(data,k)+'.svg'
  const code=ggCode(data,k,"svg",true).replace('"figure.svg"',q(file))
  blocks.push('tryCatch({\n'+code+'\nplots <- c(plots,'+q(file)+')\n},error=function(e) warning('+q(plotNames[k]+': ')+',conditionMessage(e),immediate.=TRUE))')
  figs.push(file)
 }
 const analysis=rScript(m,m.family==='impute',true).replace(/^#.*\n/,'').replace('args <- commandArgs(trailingOnly=TRUE)','').split('\nmessage("Verified')[0]
 const required=['ggplot2','scales','flextable','officer',...['MASS','nlme','survival','lme4','haven','readxl','jsonlite'].filter(p=>analysis.includes(p+'::'))]
 return `# QuickStats | Reproduce the active analysis
# In a terminal: Rscript QuickStats.R "path/to/original-file"
# In RStudio: Source this file and choose the original data when prompted.
# Output is written to a new folder in the working directory.
# For HTML install the Quarto CLI from https://quarto.org before running.
# Check labels, group names and individual points before sharing this script or its outputs.
# Install once if needed: install.packages(c(${required.map(p=>q(p)).join(', ')}))
args <- commandArgs(trailingOnly=TRUE)
${m.sample?'if(!length(args)) {\n  trial <- '+q(trialText)+'\n  args <- tempfile(fileext=".csv")\n  writeLines(trial,args,useBytes=TRUE)\n}':m.importCode==='d <- datasets::mtcars'?'':'if(!length(args) && interactive()) args <- file.choose()\nif(!length(args)) stop("Supply your original file as the first argument.")'}
if(length(args)) args[1] <- normalizePath(args[1],mustWork=TRUE)
required <- c(${required.map(p=>q(p)).join(', ')})
missing_pkgs <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing_pkgs)) stop("Install these packages first: ",paste(missing_pkgs,collapse=", "))
out <- tempfile(pattern="QuickStats-",tmpdir=getwd())
stopifnot(dir.create(out))
local({
original_dir <- setwd(out)
on.exit(setwd(original_dir))
capture.output(sessionInfo(),file="sessionInfo.txt")
# Recreate the browser fit. Abort before reporting if the numerical checks fail.
${analysis.replace('else "trial.csv"','else file.path(original_dir,"trial.csv")')}
${m.family==='glmm'?'write.table(tab,"results-table.csv",sep=",",col.names=headers,row.names=FALSE,qmethod="double",fileEncoding="UTF-8")':rTableCode(m)+'\nmessage("Primary results verified.")'}

# Editable Word table, with no second model or default inference.
ft <- flextable::flextable(tab)
ft <- flextable::set_header_labels(ft,values=setNames(as.list(headers),names(tab)))
ft <- flextable::theme_booktabs(ft)
ft <- flextable::font(ft,fontname="Arial",part="all")
ft <- flextable::fontsize(ft,size=if(ncol(tab)>6) 8 else 10,part="all")
ft <- flextable::align(ft,align="right",part="all")
ft <- flextable::align(ft,j=1,align="left",part="all")
ft <- flextable::bold(ft,part="header")
ft <- flextable::width(ft,j=1,width=1.9)
ft <- flextable::width(ft,j=2:ncol(tab),width=4.1/(ncol(tab)-1))
doc <- officer::read_docx()
doc <- officer::body_add_par(doc,paste("Table 1.",caption),style="heading 1")
doc <- flextable::body_add_flextable(doc,ft)
for(line in c(foot,cautions,method)) doc <- officer::body_add_par(doc,line)
print(doc,target="table.docx")

# Each plot has its own graphics device. Keep other figures if one is inapplicable.
plots <- character()
${blocks.join('\n')}
capture.output(sessionInfo(),file="sessionInfo.txt")
fig_names <- setNames(c(${kinds.map(k=>q(plotNames[k])).join(',')}),c(${figs.map(q).join(',')}))
missed <- setdiff(names(fig_names),plots)
if(length(missed)) cautions <- c(cautions,paste("Unavailable plots:",paste(missed,collapse=", ")))
${quartoCode()}
message("Files saved in ",out)
})
`
}

function quartoCode(){
 return `
# Rebuild the Quarto source from the current verified fit. Treat user labels as text.
escape_html <- function(x) {
 x <- gsub("&","&amp;",x,fixed=TRUE)
 x <- gsub("<","&lt;",x,fixed=TRUE)
 x <- gsub(">","&gt;",x,fixed=TRUE)
 gsub("{","&#123;",x,fixed=TRUE)
}
tr <- function(x,tag) paste0("<tr>",paste0("<",tag,">",escape_html(x),"</",tag,">",collapse=""),"</tr>")
html <- c("<h2>",escape_html(caption),"</h2>",
 '<div style="overflow:auto"><table class="table"><thead>',tr(headers,"th"),"</thead><tbody>",
 apply(cells,1,tr,tag="td"),"</tbody></table></div>",
 paste0("<p>",escape_html(c(foot,cautions)),"</p>"),
 "<h2>Methods</h2>",paste0("<p>",escape_html(method),"</p>"))
for(file in plots) html <- c(html,paste0("<h2>",fig_names[[file]],"</h2>"),
 paste0('<img style="max-width:100%" src="',file,'" alt="',fig_names[[file]],'">'))
html <- c(html,"<h2>Computing environment</h2><pre>",escape_html(readLines("sessionInfo.txt")),"</pre>")
fence <- strrep(intToUtf8(96),3)
writeLines(c("---","title: QuickStats analysis","format:","  html:","    embed-resources: true","---","",
 paste0(fence,"{=html}"),html,fence),"report.qmd",useBytes=TRUE)
if(nzchar(Sys.which("quarto"))) {
 status <- system2("quarto",c("render","report.qmd","--to","html"))
 if(status!=0) warning("Render failed. See report.qmd and Quarto messages.")
} else message("Install Quarto, then run quarto render report.qmd to build the HTML report.")`
}
