# START

# Title:  Bilateral index pairs and GEKS method
# Author: Sebastian Weinand
# Date:   15 December 2026

# compute bilateral index pairs:
index.pairs <- function(p, r, n, q=NULL, w=NULL, settings=list()){

  # set default if missing:
  if(missing(q)) q <- NULL
  if(missing(w)) w <- NULL

  # set default settings if missing:
  settings <- configure.settings(

    s=settings,

    # exported settings:
    "chatty" = getOption("pricelevels.chatty"),
    "method" = getSetting("geks.method"),
    "all.pairs" = getSetting("geks.all.pairs"),
    "qbase" = getSetting("geks.qbase"),

    # non-exported/hidden settings:
    "warn" = settings$warn,
    "connect" = FALSE, # different to other index functions!
    "missings" = TRUE,
    "prods" = TRUE,
    "duplicates" = TRUE,
    "norm.weights" = TRUE,
    "base" = NULL # only needed for arrange()

  )

  # main inputs:
  check.num(x=p, int=c(0.001, Inf))
  check.char(x=r)
  check.char(x=n)
  check.num(x=q, miss.ok=TRUE, null.ok=TRUE, int=c(0, Inf))
  check.num(x=w, miss.ok=TRUE, null.ok=TRUE, int=c(0, Inf))
  check.lengths(p=p, r=r, n=n, q=q, w=w)

  # settings:
  check.log(x=settings$chatty, min.len=1, max.len=1, na.ok=FALSE)
  check.char(x=settings$method, min.len=1, max.len=Inf, na.ok=FALSE)
  check.log(x=settings$all.pairs, min.len=1, max.len=1, miss.ok=TRUE, na.ok=FALSE)
  check.char(x=settings$qbase, min.len=1, max.len=1, null.ok=TRUE, na.ok=FALSE)

  # warn if unexpected settings are provided:
  warn.settings(s=settings, warn=settings$warn)

  # allowed index methods:
  mvals <- pindices[pindices$type=="bilateral", ]

  # check against allowed index methods:
  m <- match.arg(arg=settings$method, choices=mvals$name, several.ok=TRUE)

  # error if quantities or weights required but not provided:
  if(any(m%in%mvals$name[mvals$uses_q==TRUE & mvals$uses_w==TRUE]) && is.null(q) && is.null(w)){
    stop("Non-valid input -> q or w required but both missing", call.=FALSE)
  }

  # error if quantities required but not provided:
  if(any(m%in%mvals$name[mvals$uses_q==TRUE & mvals$uses_w==FALSE]) && is.null(q)){
    stop("Non-valid input for q -> missing input", call.=FALSE)
  }

  # set "matrix index function" based on method:
  indexfn <- Pmatrix[match(x=m, table=names(Pmatrix))]

  # initialize data:
  pdata <- arrange(p=p, r=r, n=n, q=q, w=w, base=settings$base, settings=settings)
  # settings$base is provided when index.pairs() is called by geks() and NULL otherwise

  # convert prices into matrix:
  P <- with(data=pdata, expr=tapply(X=p, INDEX=list(n,r), FUN=mean))

  # convert weights or quantities into matrix:
  if(is.null(q) && is.null(w)){
    Z <- NULL
  }else{
    if(is.null(q)){
      Z <- with(data=pdata, expr=tapply(X=w, INDEX=list(n,r), FUN=mean))
    }else{
      Z <- with(data=pdata, expr=tapply(X=q, INDEX=list(n,r), FUN=sum))
    }
  }

  # set quantity base region:
  if(any(c("lowe","young","geoyoung")%in%m)){
    qbase <- set.base(r=pdata$r, base=settings$qbase, null.ok=TRUE, qbase=TRUE, settings=settings)
    if(!is.null(qbase)) qbase <- which(colnames(P)%in%qbase)
  }else{
    qbase <- NULL
  }

  # calculate all index pairs for each method:
  R <- ncol(P) # number of regions
  out <- vector(mode="list", length=length(m))
  for(j in seq_along(m)){

    # container to store price levels:
    res <- matrix(data=NA_real_, nrow=R, ncol=R, dimnames=list(colnames(P), colnames(P)))

    if(!settings$all.pairs){

      # faster, but only upper matrix triangle:
      if(is.null(q)){
        for(i in seq_len(R-1)){
          idx <- i:R # tighten column selection in each iteration
          res[i, idx] <- indexfn[[j]](P=P[, idx, drop=FALSE], W=Z[, idx, drop=FALSE], base=1L, qbase=qbase)
        }
      }else{
        for(i in seq_len(R-1)){
          idx <- i:R # tighten column selection in each iteration
          res[i, idx] <- indexfn[[j]](P=P[, idx, drop=FALSE], Q=Z[, idx, drop=FALSE], base=1L, qbase=qbase)
        }
      }

      # drop the diagonal:
      diag(res) <- NA_real_

    # slower, but full matrix:
    }else{

      if(is.null(q)){
        for(i in seq_len(R)) res[i, ] <- indexfn[[j]](P=P, W=Z, base=i, qbase=qbase)
      }else{
        for(i in seq_len(R)) res[i, ] <- indexfn[[j]](P=P, Q=Z, base=i, qbase=qbase)
      }

    }

    out[[j]] <- res

  }

  # convert matrix into melted datatable:
  res <- expand.grid("base"=colnames(P), "region"=colnames(P), KEEP.OUT.ATTRS=FALSE, stringsAsFactors=TRUE)
  for(j in seq_along(m)) res[, m[j]] <- as.vector(out[[j]])
  res$base <- factor(x=res$base, levels=colnames(P))
  res$region <- factor(x=res$region, levels=colnames(P))
  res <- as.data.table(x=res, key=c("base", "region"))
  res <- stats::na.omit(res)
  return(res)

}

# compute multilateral GEKS index:
geks.main <- function(p, r, n, q=NULL, w=NULL, base=NULL, simplify=TRUE, settings=list()){

  # set default if missing:
  if(missing(q)) q <- NULL
  if(missing(w)) w <- NULL

  # set default settings if missing:
  settings <- configure.settings(

    s=settings,

    # exported settings:
    "chatty" = getOption("pricelevels.chatty"),
    "plot" = getOption("pricelevels.plot"),
    "method" = getSetting("geks.method"),
    "all.pairs" = getSetting("geks.all.pairs"),
    "qbase" = getSetting("geks.qbase"),
    "w.pairs" = getSetting("geks.w.pairs"),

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
  check.num(x=q, miss.ok=TRUE, null.ok=TRUE, int=c(0, Inf))
  check.num(x=w, miss.ok=TRUE, null.ok=TRUE, int=c(0, Inf))
  check.char(x=base, min.len=1, max.len=1, miss.ok=TRUE, null.ok=TRUE, na.ok=FALSE)
  check.log(x=simplify, miss.ok=TRUE, min.len=1, max.len=1, na.ok=FALSE)
  check.lengths(p=p, r=r, n=n, q=q, w=w)

  # settings:
  check.log(x=settings$chatty, min.len=1, max.len=1, na.ok=FALSE)
  check.log(x=settings$plot, min.len=1, max.len=1, na.ok=FALSE)
  check.char(x=settings$w.pairs, min.len=1, max.len=1, na.ok=FALSE)
  check.char(x=settings$method, min.len=1, max.len=Inf, na.ok=FALSE)
  check.log(x=settings$all.pairs, min.len=1, max.len=1, miss.ok=TRUE, na.ok=FALSE)
  check.char(x=settings$qbase, min.len=1, max.len=1, null.ok=TRUE, na.ok=FALSE)

  # warn if unexpected settings are provided:
  warn.settings(s=settings, warn=settings$warn)

  # match weighting method:
  w.pairs <- match.arg(arg=settings$w.pairs, choices=c("none","obs","shares"))

  # check if weighting method can be applied:
  if(is.null(q) && is.null(w) && settings$w.pairs=="shares"){
    settings$w.pairs <- "none"
    if(settings$chatty){
      warning("No quantities 'q' or weights 'w' provided -> settings$w.pairs reset to 'none'", call.=FALSE)
    }
  }

  # store initial ordering of region levels:
  r.lvl <- levels(factor(r))

  # compute bilateral price index numbers:
  settings$warn <- FALSE # prevent duplicated warnings
  settings$base <- base # add base region for index.pairs()
  pdata <- index.pairs(r=r, n=n, p=p, q=q, w=w, settings=settings)

  # get the processed index methods:
  m <- setdiff(colnames(pdata), c("base","region"))

  # no weighting in second aggregation step:
  if(settings$w.pairs=="none"){
    w2 <- NULL
  }

  # weighting with respect to number of intersecting items:
  if(settings$w.pairs=="obs"){

    # compute intersecting observations:
    dtw <- crossprod(as.matrix(table(n, r, dnn=NULL))>0)
    wdata <- as.data.table(as.table(dtw))
    setnames(x=wdata, new=c("region","base","w"))
    wdata[, c("region","base") := list(factor(region), factor(base))]
    pdata <- merge(x=pdata, y=wdata, all.x=TRUE, by=c("region","base"))
    w2 <- pdata$w

  }

  # weighting with respect to intersecting expenditure shares:
  if(settings$w.pairs=="shares"){

    # address global bindings note when checking:
    s <- s.x <- s.y <- NULL

    # derive or set expenditure shares:
    if(!is.null(q)){
      dtw <- data.table(r, n, "s"=p*q)
      dtw[, "s" := s/sum(s), by="r"]
    }else{
      dtw <- data.table(r, n, "s"=w)
    }

    # compute average intersecting expenditure shares:
    dtw <- merge(x=dtw, y=dtw, by="n", all=TRUE, allow.cartesian=TRUE)
    wdata <- dtw[, sum((s.x+s.y)/2), by=c("r.x","r.y")]
    setnames(x=wdata, new=c("region","base","w"))
    wdata[, c("region","base") := list(factor(region), factor(base))]
    pdata <- merge(x=pdata, y=wdata, all.x=TRUE, by=c("region","base"))
    w2 <- pdata$w

  }

  # set response and explanatory variables:
  index <- as.matrix(subset(x=pdata, select=m))
  colnames(index) <- paste("geks", colnames(index), sep=".")
  r0 <- r # store initial regions for plotting
  r.lvl.all <- unique(x=c(levels(pdata$region), levels(pdata$base)))
  r <- factor(x=pdata$region, levels=r.lvl.all)
  rb <- factor(x=pdata$base, levels=r.lvl.all)

  # set base region:
  base <- set.base(r=r, base=base, null.ok=TRUE, settings=settings)

  # relevel to base region:
  if(!is.null(base)){
    r <- stats::relevel(x=r, ref=base)
    rb <- stats::relevel(x=rb, ref=base)
  }

  # define regression model if one region only:
  if(nlevels(r) <= 1){

    # empty regression formula:
    geks_mod <- log(index) ~ 0
    # no regional comparison of prices possible in this case

  }else{

    # update contrasts:
    if(is.null(base)){

      stats::contrasts(x=r) <- stats::contr.sum(levels(r))
      colnames(stats::contrasts(x=r)) <- levels(r)[-nlevels(r)]

      stats::contrasts(x=rb) <- stats::contr.sum(levels(rb))
      colnames(stats::contrasts(x=rb)) <- levels(rb)[-nlevels(rb)]

    }else{

      stats::contrasts(x=r) <- stats::contr.treatment(levels(r))

      stats::contrasts(x=rb) <- stats::contr.treatment(levels(rb))

    }

    # # gather all region levels:
    # r.lvl.all <- unique(x=c(levels(r), levels(rb)))

    # compute model matrix:
    lnP <- stats::model.matrix(~r, xlev=r.lvl.all)-stats::model.matrix(~rb, xlev=r.lvl.all)
    colnames(lnP) <- sub(pattern="^r", replacement="", x=colnames(lnP))
    lnP <- lnP[,-1, drop=FALSE]

    # GEKS regression formula:
    geks_mod <- log(index) ~ lnP - 1

  }

  # estimate GEKS regression model:
  geks_reg_out <- stats::lm(formula=geks_mod, weights=w2, singular.ok=FALSE)

  if(simplify || settings$plot){

    # extract estimated regional price levels:
    out <- as.matrix(stats::coef(geks_reg_out))
    if(nlevels(r)>1 && ncol(lnP)<=1) rownames(out) <- paste0("lnP", colnames(lnP))
    rownames(out) <- gsub(pattern="^lnP", replacement="", x=rownames(out))

    # add price level of base region:
    r.miss <- setdiff(x=levels(r), y=rownames(out))
    if(is.null(base)) out.miss <- -colSums(out) else out.miss <- 0
    out.miss <- matrix(data=out.miss, ncol=ncol(out), dimnames=list(r.miss, paste("geks", m, sep=".")))
    out <- rbind(out, out.miss)

    # match to initial ordering and unlog:
    out <- exp(out)[match(x=r.lvl, table=rownames(out)),, drop=FALSE]
    rownames(out) <- r.lvl
    out <- t(out)

  }

  if(settings$plot){

    # price data must be arranged once again:
    pdata <- arrange(p=p, r=r0, n=n, q=q, w=w, base=base, settings=settings)

    # compute price ratios:
    pdata[, "ratio":=ratios(p=p, r=r, n=n, q=q, w=w, base=base, settings=list(chatty=FALSE, static=TRUE))]
    pdata[, "region":=factor(r, levels=r.lvl)]
    plot.pricelevels(data=pdata, P=out)

  }

  # simplify to price levels only or full regression output:
  if(!simplify){

    # keep lm-object:
    if(length(m)>1L){
      rownames(geks_reg_out$coefficients) <- sub("^(lnP)", "\\1.", rownames(geks_reg_out$coefficients))
    }else{
      names(geks_reg_out$coefficients) <- sub("^(lnP)", "\\1.", names(geks_reg_out$coefficients))
    }
    out <- geks_reg_out

  }

  return(out)

}

# exported function:
geks <- function(p, r, n, q=NULL, w=NULL, base=NULL, simplify=TRUE, settings=list()){

  # we have geks.main(), which always produces a matrix and which is used
  # by pricelevels(). however, geks() returns a named vector if length(m)=1.
  res <- geks.main(p=p, r=r, n=n, q=q, w=w, base=base, simplify=simplify, settings=settings)
  if(simplify && nrow(res)<=1L) res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}

# END
