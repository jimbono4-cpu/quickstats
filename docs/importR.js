// Trusted R serializations only. base::load/readRDS can do work before we
// inspect the object. These post-load checks are not a security sandbox.
function rFormat(ext, choice) {
  if (!['rds','rda','rdata'].includes(ext)) throw Error('Use .rds, .rda or .RData.')
  const single=ext==='rds', listing=choice===null
  if (!listing && (typeof choice!=='string'||choice.includes('\0')||(!single&&!choice.length))) {
    throw Error('Choose a data frame from the workspace.')
  }
  // Encode names as UTF-8 bytes. Never insert a user-provided object name as
  // an R identifier, an R expression or a filesystem path.
  const key=single||listing?'NULL':'rawToChar(as.raw(c('+Array.from(new TextEncoder().encode(choice)).join(',')+')))'
  return `tryCatch((function() {
    src <- "/tmp/input.${ext}"
    isFrame <- function(v) typeof(v)=="list" && !isS4(v) && inherits(v,"data.frame")
    ${single?`
    tab <- base::readRDS(src)
    if(!isFrame(tab)) stop("Choose an RDS containing a data frame or tibble.")
    ${listing?'return("data")':''}`:`
    box <- new.env(parent=emptyenv())
    loaded <- base::load(src,envir=box)
    if (anyDuplicated(loaded)) stop("Duplicate workspace names. Save each data frame under a distinct name.")
    # Never run an active binding or use get() to force a saved promise.
    peek <- function(key) {
      if (!exists(key,envir=box,inherits=FALSE) || bindingIsActive(key,box)) return(NULL)
      do.call(base::substitute,list(as.name(key),box))
    }
    ${listing?`
    keep <- vapply(loaded,function(key) isFrame(peek(key)),logical(1),USE.NAMES=FALSE)
    if(!any(keep)) stop("No data frames were found in this R workspace.")
    return(unname(loaded[keep]))`:`
    key <- ${key}
    Encoding(key) <- "UTF-8"
    if(!key %in% loaded) stop("Choose an available data frame.")
    tab <- peek(key)
    if(!isFrame(tab)) stop("The selected object is not a data frame.")`}`}
    # Rebuild plain columns without dispatching custom table methods.
    cols <- unclass(tab)
    nm <- attr(cols,"names",exact=TRUE)
    rn <- attr(cols,"row.names",exact=TRUE)
    attributes(cols) <- NULL
    if(!length(cols) || length(cols)>250L) stop("Use a table with 1 to 250 columns.")
    if(typeof(nm)!="character" || is.object(nm) || length(nm)!=length(cols) ||
       anyNA(nm) || any(!nzchar(trimws(nm))) || anyDuplicated(trimws(nm)))
      stop("Use distinct, non-empty column names.")
    if(!typeof(rn) %in% c("integer","character") || is.object(rn) ||
       anyNA(rn) || anyDuplicated(rn)) stop("The data frame has invalid row names.")
    n <- length(rn)
    if(!n || n>50000L) stop("Use a table with 1 to 50,000 rows.")
    for(j in seq_along(cols)){
      v <- cols[[j]]
      kind <- typeof(v)
      bad <- function(why) stop(paste0("Column ",j," (",nm[j],"): ",why))
      if(isS4(v) || !is.null(attr(v,"dim",exact=TRUE)) ||
         !kind %in% c("integer","double","logical","character"))
        bad("Use a simple numeric, logical, text, factor, date or date-time column. Flatten nested columns first.")
      cl <- attr(v,"class",exact=TRUE)
      lev <- attr(v,"levels",exact=TRUE)
      tz <- attr(v,"tzone",exact=TRUE)
      labelledMissing <- !is.null(attr(v,"na_values",exact=TRUE)) || !is.null(attr(v,"na_range",exact=TRUE))
      attributes(v) <- NULL
      if(length(v)!=n) bad("The number of observations does not match the other columns.")
      if(!is.null(cl) && (typeof(cl)!="character" || is.object(cl) || anyNA(cl))) bad("Invalid class.")
      if("integer64" %in% cl) bad("Convert 64-bit integers to text before importing.")
      if(kind=="double"){
        if(any(is.infinite(v))) bad("Replace infinite values before import.")
        v[is.nan(v)] <- NA_real_
      }
      if("factor" %in% cl){
        if(kind!="integer" || typeof(lev)!="character" || is.object(lev) || anyNA(lev) ||
           anyDuplicated(lev) || any(v<1L | v>length(lev),na.rm=TRUE))
          bad("Invalid factor codes or levels. Recode missing levels as NA.")
        v <- structure(v,levels=lev,class=if("ordered" %in% cl)c("ordered","factor") else "factor")
      } else if("haven_labelled" %in% cl || "haven_labelled_spss" %in% cl){
        if(labelledMissing) bad("Recode user-defined missing values to NA in R before importing.")
        # Raw values only. Metadata, value labels and distinct NA tags do not survive.
      } else if("Date" %in% cl && kind %in% c("integer","double")){
        class(v) <- "Date"
      } else if("POSIXct" %in% cl && kind %in% c("integer","double")){
        class(v) <- c("POSIXct","POSIXt")
        if(!is.null(tz)){
          if(typeof(tz)!="character" || is.object(tz) || length(tz)!=1L || anyNA(tz)) bad("Invalid time zone.")
          attr(v,"tzone") <- tz
        }
      } else if(length(cl) && !all(cl %in% c("integer","double","numeric","character","logical","AsIs"))){
        bad("Unsupported R class. Convert to a basic vector before importing.")
      }
      cols[[j]] <- v
    }
    structure(cols,names=nm,row.names=rn,class="data.frame")
  })(),error=function(e) stop(conditionMessage(e),call.=FALSE))`
}
