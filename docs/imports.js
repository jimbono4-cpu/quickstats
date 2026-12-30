'use strict'
const plainFiles=['csv','tsv','txt','tab','psv','dat']
const excelFiles=['xls','xlsx']
const rFiles=['rds','rda','rdata']
const statisticalReaders={dta:'read_dta',sav:'read_sav',zsav:'read_sav',por:'read_por',sas7bdat:'read_sas',xpt:'read_xpt'}
const supportedFiles=[...plainFiles,...excelFiles,...rFiles,...Object.keys(statisticalReaders)]
function importText(text,ext){
 const delimiter=({tsv:'\t',tab:'\t',psv:'|'})[ext]||''
 return parseData(text,false,delimiter)
}
function readerCode(ext,choice){
 const path='"/tmp/input.'+ext+'"'
 if(rFiles.includes(ext))return rFormat(ext,choice)
 if(excelFiles.includes(ext)){
  if(choice===null)return 'readxl::excel_sheets('+path+')'
  return 'as.data.frame(readxl::read_'+ext+'('+path+',sheet='+JSON.stringify(choice)+',guess_max=50000, .name_repair="minimal"))'
 }
 assertFit(Object.hasOwn(statisticalReaders,ext),'Choose a supported dataset.')
 return 'as.data.frame(haven::'+statisticalReaders[ext]+'('+path+'))'
}
function normalizeR(reader){
 return `d <- ${reader}
if(ncol(d)<2 || ncol(d)>250 || nrow(d)<3 || nrow(d)>50000 || nrow(d)*ncol(d)>3000000) stop("Use 2–250 columns, 3–50,000 rows and at most 3 million cells.")
types <- vapply(d,function(x)if(is.factor(x)) "factor" else if(inherits(x,"haven_labelled")) "labelled" else if(inherits(x,c("POSIXt","Date"))) "date" else "data","")
labels <- vapply(d,function(x){s <- attr(x,"label",exact=TRUE);if(length(s)==1L && is.character(s) && !is.na(s)) s else ""},"")
dictionary <- vapply(d,function(x){
 a <- attr(x,"labels",exact=TRUE)
 if(!length(a)||is.null(names(a)))return("")
 paste(head(paste(as.character(a),names(a),sep=" = "),30),collapse=", ")
},"")
d[] <- lapply(d,function(x){
 if(is.list(x)||is.matrix(x)) stop("Convert nested columns to simple columns before importing.")
 if(inherits(x,"haven_labelled")) x <- haven::zap_labels(x)
 if(inherits(x,"POSIXt")) y <- format(x,"%Y-%m-%d %H:%M:%OS6",tz="UTC")
 else if(inherits(x,"Date")||is.factor(x)) y <- as.character(x)
 else if(is.double(x)){
  if(any(is.infinite(x))) stop("Replace infinite values before importing.")
  y <- sprintf("%.17g",x)
  short <- as.character(x)
  ok <- !is.na(x) & as.numeric(short)==x
  y[ok] <- short[ok]
 }else y <- as.character(x)
 if(any(!is.na(y)&trimws(y)=="NA"&!is.na(x)))stop("Literal NA text detected. Rename that category to distinguish it from missing data.")
 y[is.na(x)] <- ""
 y
})`
}
async function importBinary(r,bytes,ext,choice){
 assertFit(supportedFiles.includes(ext),'Unsupported file type.')
 const lib=excelFiles.includes(ext)?'readxl':rFiles.includes(ext)?null:'haven'
 if(lib)await packages(r,['shared',lib])
 const path='/tmp/input.'+ext
 await r.FS.writeFile(path,bytes)
 try{
  const reader=readerCode(ext,choice)
  const listing=choice===null
  const code=listing?reader:`local({
 ${normalizeR(reader)}
 c(as.character(ncol(d)),names(d),types,labels,dictionary,unlist(d,use.names=FALSE))
})`
  const result=await r.evalR('withCallingHandlers({'+code+'},warning=function(w)stop(conditionMessage(w),call.=FALSE))')
  let a
  try{a=Array.from(await result.toArray())}finally{await r.destroy(result)}
  if(listing)return a
  const k=Number(a[0]),start=1+4*k,n=(a.length-start)/k
  assertFit(Number.isInteger(n)&&n>0,'The file did not return a rectangular dataset.')
  const names=a.slice(1,1+k)
  const rows=Array.from({length:n},(_,i)=>names.map((_,j)=>a[start+j*n+i]))
  const data=fromRows([names,...rows])
  data.cols.forEach((c,i)=>{
   const type=a[1+k+i]
   if(['factor','labelled'].includes(type)&&c.levels.length<=30)c.type='categorical'
   c.description=a[1+2*k+i];c.codes=a[1+3*k+i];c.sourceType=type
  })
  data.importCode=normalizeR(reader).replace('"/tmp/input.'+ext+'"','qs_path')
  data.ext=ext
  data.choice=choice
  return data
 }finally{await r.FS.unlink(path).catch(()=>{})}
}
function queueImport(bytes,ext,choice){
 const job=queue.then(async()=>importBinary((await rReady).r,bytes,ext,choice))
 queue=job.catch(()=>{})
 return job
}
function datasetReader(m){
 if(m.importCode==='d <- datasets::mtcars')return m.importCode
 if(m.importCode)return ['if(!length(args))stop("Pass the original dataset path to Rscript.")','qs_path <- args[1]',m.importCode].join('\n')
 return 'd <- read.csv(if(length(args)) args[1] else "trial.csv",sep='+JSON.stringify(m.delimiter||',')+',check.names=FALSE,colClasses="character",na.strings=character(),comment.char="",fileEncoding="UTF-8-BOM")'
}
