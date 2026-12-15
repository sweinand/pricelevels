# START

# Title:    Multilateral exogenous price-standardization methods
# Author:   Sebastian Weinand
# Date:     15 December 2026

# multilateral exogenous price-standardization methods:
mxps <- function(p, r, n, q, w, type, base=NULL, simplify=TRUE, settings=list()){

  # set default if missing:
  if(missing(q)) q <- NULL
  if(missing(w)) w <- NULL

  # set default settings if missing:
  settings <- configure.settings(

    s=settings,

    # exported settings:
    "chatty" = getOption("pricelevels.chatty"),
    "plot" = getOption("pricelevels.plot"),

    # non-exported/hidden settings:
    "warn" = settings$warn,
    "connect" = TRUE,
    "missings" = TRUE,
    "prods" = TRUE,
    "duplicates" = TRUE,
    "norm.weights" = TRUE

  )

  # main inputs:
  check.num(x=p, int=c(0.001, Inf))
  check.char(x=r)
  check.char(x=n)
  check.num(x=w, null.ok=TRUE, int=c(0, Inf))
  check.num(x=q, null.ok=TRUE, int=c(0, Inf))
  check.char(x=type, min.len=1, max.len=Inf, na.ok=FALSE)
  check.char(x=base, miss.ok=TRUE, min.len=1, max.len=1, null.ok=TRUE, na.ok=FALSE)
  check.log(x=simplify, miss.ok=TRUE, min.len=1, max.len=1, na.ok=FALSE)
  check.lengths(p=p, r=r, n=n, q=q, w=w)

  # settings:
  check.log(x=settings$chatty, min.len=1, max.len=1, na.ok=FALSE)
  check.log(x=settings$plot, min.len=1, max.len=1, na.ok=FALSE)

  # warn if unexpected settings are provided:
  warn.settings(s=settings, warn=settings$warn)

  # check against allowed index types:
  type <- match.arg(arg=type, choices=c("lehr","banerjee","gerardi"), several.ok=FALSE)

  # error if quantities required but not provided:
  if(type=="lehr" && is.null(q)){
    stop("Non-valid input for q -> missing input", call.=FALSE)
  }

  # error if quantities or weights required but not provided:
  if(is.null(q) && is.null(w)){
    stop("Non-valid input -> q or w required but both missing", call.=FALSE)
  }

  # initialize data:
  pdata <- arrange(p=p, r=r, n=n, q=q, w=w, base=base, settings=settings)

  # set base region:
  base <- set.base(r=pdata$r, base=base, null.ok=TRUE, settings=settings)

  # compute international prices:
  if(type=="gerardi") pdata[, "v":=exp(mean(log(p))), by="n"]
  if(type=="lehr") pdata[, "v":=sum(p*q)/sum(q), by="n"]
  if(type=="banerjee") pdata[, "v":=mean(p), by="n"]

  # compute price levels:
  P <- pdata[, list("index"=sum(w)/sum(w*(v/p))), by="r"]
  P <- stats::setNames(P$index, P$r)

  # normalization:
  if(is.null(base)){
    P <- P/mean(P)
  }else{
    P <- P/P[names(P)==base]
  }

  if(simplify || settings$plot){

    # match to initial ordering:
    r.lvl <- levels(factor(r))
    res <- P[match(x=r.lvl, table=names(P))]
    names(res) <- r.lvl

  }

  if(settings$plot){

    # compute price ratios:
    pdata[, "ratio":=ratios(p=p, r=r, n=n, q=q, w=w, base=base, settings=list(chatty=FALSE, static=TRUE))]
    pdata[, "region":=factor(r, levels=r.lvl)]
    plot.pricelevels(data=pdata, P=res)

  }

  if(!simplify){

    # average product prices using normalized price levels:
    v <- unique(x=pdata, by="n")
    v <- stats::setNames(v$v, v$n)

    # define output:
    res <- c("v"=v, "P"=P)

  }

  # return output:
  return(res)

}

# Gerardi (or augmented Davies) index:
gerardi <- function(p, r, n, q, w=NULL, base=NULL, simplify=TRUE, settings=list()){

  return(mxps(r=r, n=n, p=p, q=q, w=w, type="gerardi", base=base, simplify=simplify, settings=settings))

}

# augmented Lehr index:
aug.lehr <- function(p, r, n, q, base=NULL, simplify=TRUE, settings=list()){

  return(mxps(r=r, n=n, p=p, q=q, w=NULL, type="lehr", base=base, simplify=simplify, settings=settings))

}

# augmented Banerjee index:
aug.banerjee <- function(p, r, n, q, w=NULL, base=NULL, simplify=TRUE, settings=list()){

  return(mxps(r=r, n=n, p=p, q=q, w=w, type="banerjee", base=base, simplify=simplify, settings=settings))

}

# END
