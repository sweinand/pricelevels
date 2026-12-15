# START

# Title:  Spatial price indices
# Author: Sebastian Weinand
# Date:   14 December 2026

# list available price indices:
list.indices <- function(){

  return(sort(pindices$name))

}

# spatial price indices:
pricelevels <- function(p, r, n, q=NULL, w=NULL, base=NULL, settings=list()){

  # set default if missing:
  if(missing(q)) q <- NULL
  if(missing(w)) w <- NULL

  # set default settings if missing:
  settings <- configure.settings(

    s=settings,

    # exported settings:
    "chatty" = getOption("pricelevels.chatty"),
    "plot" = getOption("pricelevels.plot"),
    "method" = NULL,

    # settings of called functions:
    "all.pairs" = getSetting("geks.all.pairs"),
    "qbase" = getSetting("geks.qbase"),
    "w.pairs" = getSetting("geks.w.pairs"),
    "solve" = getSetting("gkhamis.solve"),
    "tol" = getSetting("gkhamis.tol"),
    "max.iter" = getSetting("gkhamis.max.iter"),
    "use.jac" = getSetting("nlcpd.use.jac"),
    "self.start" = getSetting("nlcpd.self.start"),
    "w.delta" = getSetting("nlcpd.w.delta"),

    # non-exported/hidden settings:
    "warn" = settings$warn,
    "connect" = TRUE,
    "missings" = TRUE,
    "prods" = TRUE,
    "duplicates" = TRUE,
    "norm.weights" = TRUE

  )

  # main input checks:
  check.num(x=p, int=c(0.001, Inf))
  check.char(x=r)
  check.char(x=n)
  check.num(x=w, null.ok=TRUE, int=c(0, Inf))
  check.num(x=q, null.ok=TRUE, int=c(0, Inf))
  check.char(x=base, miss.ok=TRUE, min.len=1, max.len=1, null.ok=TRUE, na.ok=FALSE)
  check.lengths(p=p, r=r, n=n, q=q, w=w)

  # check settings:
  check.log(x=settings$chatty, min.len=1, max.len=1, na.ok=FALSE)
  check.log(x=settings$plot, min.len=1, max.len=1, na.ok=FALSE)
  check.char(x=settings$method, min.len=1, max.len=Inf, null.ok=TRUE, na.ok=FALSE)

  # warn if unexpected settings are provided:
  warn.settings(s=settings, warn=settings$warn)

  # exclude indices that are not available in package:
  if(is.null(settings$method)){
    m <- list.indices()
  }else{
    mvals <- list.indices()
    z <- setdiff(settings$method, mvals)
    if(length(z)>0L && settings$chatty){
      warning(paste0("Method not found in list.indices() -> removed settings$method=", paste(z, collapse=", ")), call.=FALSE)
    }
    m <- intersect(settings$method, mvals)
  }

  # exclude indices that require quantities or weights while these are not available:
  if(is.null(q) && is.null(w)){
    mvals <- pindices$name[pindices$uses_none==FALSE & pindices$uses_w==TRUE]
    z <- intersect(m, mvals)
    if(length(z)>0L && settings$chatty && !is.null(settings$method)){
      warning(paste0("Input q or w required but missing -> removed settings$method=", paste(z, collapse=", ")), call.=FALSE)
    }
    mvals <- pindices$name[pindices$uses_none==FALSE & pindices$uses_w==FALSE]
    z <- intersect(m, mvals)
    if(length(z)>0L && settings$chatty && !is.null(settings$method)){
      warning(paste0("Input q required but missing -> removed settings$method=", paste(z, collapse=", ")), call.=FALSE)
    }
    m <- intersect(m, pindices$name[pindices$uses_none==TRUE])
  }else if(is.null(q)){
    # exclude indices that require quantities while these are not available:
    mvals <- pindices$name[(pindices$uses_none==TRUE & pindices$uses_q==FALSE) | pindices$uses_w==TRUE]
    z <- setdiff(m, mvals)
    if(length(z)>0L && settings$chatty && !is.null(settings$method)){
      warning(paste("Input q required but missing -> removed settings$method=", paste(z, collapse=", ")), call.=FALSE)
    }
    m <- intersect(m, mvals)
  }

  # overwrite some exported settings:
  if(identical(settings$solve, "matrix")){
    settings$solve <- "iterative"
    if(any(c("gkhamis","ikle","rao","rhajargasht")%in%m, na.rm=TRUE) && settings$chatty){
      warning("Input for settings$solve reset to 'iterative'", call.=FALSE)
    }
  }

  # overwrite some exported settings:
  if(identical(settings$norm.weights, FALSE)){
    settings$norm.weights <- TRUE
    if(any(c("cpd","nlcpd")%in%m, na.rm=TRUE) && settings$chatty){
      warning("Input for settings$norm.weights reset to TRUE", call.=FALSE)
    }
  }

  # initialize data:
  pdata <- arrange(p=p, r=r, n=n, q=q, w=w, base=base, settings=settings)

  # set base region:
  base <- set.base(r=pdata$r, base=base, null.ok=FALSE, settings=settings)

  # copy and overwrite settings to avoid double checking:
  s <- settings
  s$method <- NULL # drop as we will split this
  s$missings <- s$duplicates <- s$connect <- s$prods <- s$warn <- s$plot <- FALSE

  # bilateral and GEKS indices:
  mbil <- m[m%in%pindices$name[pindices$type=="bilateral"]]
  mgeks <- gsub(pattern="^geks\\.", replacement="", x=grep(pattern="^geks\\.", x=m, value=TRUE))

  # calculations:
  if(is.null(q) && is.null(w)){

    # unweighted indices:
    Pout <- list(

      if(length(mbil)>0){
        pdata[, bilateral.index(p=p, r=r, n=n, base=base, method=mbil, settings=s)]
      },

      "cpd"=if("cpd"%in%m){
        pdata[, cpd(p=p, r=r, n=n, base=base, settings=s)]
      },

      "nlcpd"=if("nlcpd"%in%m){
        pdata[, nlcpd(p=p, r=r, n=n, base=base, settings=s)]
      },

      if(length(mgeks)>0){
        pdata[, geks.main(p=p, r=r, n=n, base=base, settings=c(list("method"=mgeks), s))]
      },

      "rao"=if("rao"%in%m){
        pdata[, rao(p=p, r=r, n=n, base=base, settings=s)]
      },

      "rhajargasht"=if("rhajargasht"%in%m){
        pdata[, rhajargasht(p=p, r=r, n=n, base=base, settings=s)]
      },

      "ikle"=if("ikle"%in%m){
        pdata[, ikle(p=p, r=r, n=n, base=base, settings=s)]
      },

      "gkhamis"=if("gkhamis"%in%m){
        pdata[, gkhamis(p=p, r=r, n=n, base=base, settings=s)]
      }

    )

  }else if(is.null(q) && !is.null(w)){

    # expenditure share weighted indices:
    Pout <- list(

      if(length(mbil)>0){
        pdata[, bilateral.index(p=p, r=r, n=n, w=w, base=base, method=mbil, settings=s)]
      },

      "cpd"=if("cpd"%in%m){
        pdata[, cpd(p=p, r=r, n=n, w=w, base=base, settings=s)]
      },

      "nlcpd"=if("nlcpd"%in%m){
        pdata[, nlcpd(p=p, r=r, n=n, w=w, base=base, settings=s)]
      },

      if(length(mgeks)>0){
        pdata[, geks.main(p=p, r=r, n=n, w=w, base=base, settings=c(list("method"=mgeks), s))]
      },

      "rao"=if("rao"%in%m){
        pdata[, rao(p=p, r=r, n=n, w=w, base=base, settings=s)]
      },

      "rhajargasht"=if("rhajargasht"%in%m){
        pdata[, rhajargasht(p=p, r=r, n=n, w=w, base=base, settings=s)]
      },

      "ikle"=if("ikle"%in%m){
        pdata[, ikle(p=p, r=r, n=n, w=w, base=base, settings=s)]
      },

      "gerardi"=if("gerardi"%in%m){
        pdata[, gerardi(p=p, r=r, n=n, w=w, base=base, settings=s)]
      },

      "aug.banerjee"=if("aug.banerjee"%in%m){
        pdata[, aug.banerjee(p=p, r=r, n=n, w=w, base=base, settings=s)]
      }

    )

  }else{

    # quantity weighted indices:
    Pout <- list(

      if(length(mbil)>0){
        pdata[, bilateral.index(p=p, r=r, n=n, q=q, base=base, method=mbil, settings=s)]
      },

      "cpd"=if("cpd"%in%m){
        pdata[, cpd(p=p, r=r, n=n, q=q, base=base, settings=s)]
      },

      "nlcpd"=if("nlcpd"%in%m){
        pdata[, nlcpd(p=p, r=r, n=n, q=q, base=base, settings=s)]
      },

      if(length(mgeks)>0){
        pdata[, geks.main(p=p, r=r, n=n, q=q, base=base, settings=c(list("method"=mgeks), s))]
      },

      "rao"=if("rao"%in%m){
        pdata[, rao(p=p, r=r, n=n, q=q, base=base, settings=s)]
      },

      "rhajargasht"=if("rhajargasht"%in%m){
        pdata[, rhajargasht(p=p, r=r, n=n, q=q, base=base, settings=s)]
      },

      "ikle"=if("ikle"%in%m){
        pdata[, ikle(p=p, r=r, n=n, q=q, base=base, settings=s)]
      },

      "gerardi"=if("gerardi"%in%m){
        pdata[, gerardi(p=p, r=r, n=n, q=q, base=base, settings=s)]
      },

      "aug.banerjee"=if("aug.banerjee"%in%m){
        pdata[, aug.banerjee(p=p, r=r, n=n, q=q, base=base, settings=s)]
      },

      "gkhamis"=if("gkhamis"%in%m){
        pdata[, gkhamis(p=p, r=r, n=n, q=q, base=base, settings=s)]
      },

      "aug.lehr"=if("aug.lehr"%in%m){
        pdata[, aug.lehr(p=p, r=r, n=n, q=q, base=base, settings=s)]
      }

    )

  }

  # collect results and match to initial ordering:
  out <- do.call("rbind", Pout)
  out <- out[match(x=m, table=rownames(out)), , drop=FALSE]
  r.lvl <- levels(factor(r))
  if(is.null(out)){
    out <- matrix(data=numeric(), nrow=0L, ncol=length(r.lvl))
  }else{
    out <- out[ , match(x=r.lvl, table=colnames(out)), drop=FALSE]
  }
  colnames(out) <- r.lvl

  if(settings$plot){

    # compute price ratios:
    pdata[, "ratio":=ratios(p=p, r=r, n=n, q=w, w=w, base=base, settings=list(chatty=FALSE, static=TRUE))]
    pdata[, "region":=factor(r, levels=r.lvl)]
    plot.pricelevels(data=pdata, P=out)

  }

  return(out)

}

# END
