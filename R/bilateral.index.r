# START

# Title:    Bilateral price indices
# Author:   Sebastian Weinand
# Date:     15 December 2026

# see pages 603-628 of the Export and Import Price Index Manual
# https://www.imf.org/external/np/sta/xipim/pdf/xipim.pdf
# for a comprehensive list of price index formulas

# helper functions for comparison of two regions if
# item sets are already matched. these will be called
# by their corresponding package functions
Pmatched <- list(

  "jevons" = function(p1, q1=NULL, w1=NULL, p0, q0=NULL, w0=NULL){

    return(exp(mean(log(p1/p0))))

  },

  "dutot" = function(p1, q1=NULL, w1=NULL, p0, q0=NULL, w0=NULL){

    return(mean(p1)/mean(p0))

  },

  "carli" = function(p1, q1=NULL, w1=NULL, p0, q0=NULL, w0=NULL){

    return(mean(p1/p0))

  },

  "harmonic" = function(p1, q1=NULL, w1=NULL, p0, q0=NULL, w0=NULL){

    return(1/mean(p0/p1))

  },

  "bmw" = function(p1, q1=NULL, w1=NULL, p0, q0=NULL, w0=NULL){

    return(sum((p1/p0)^0.5) / sum((p0/p1)^0.5))

  },

  "medgeworth" = function(p1, q1, w1=NULL, p0, q0, w0=NULL){

    # define and normalize weights:
    w <- p0*(q0+q1)/sum(p0*(q0+q1))
    w <- w/sum(w)
    return(weighted.mean(x=p1/p0, w=w))

  },

  "lowe" = function(p1, p0, pb=NULL, qb, wb=NULL){

    # define and normalize weights:
    w <- p0*qb/sum(p0*qb)
    w <- w/sum(w)
    return(weighted.mean(x=p1/p0, w=w))

  },

  "young" = function(p1, p0, pb, qb, wb){

    # define and normalize weights:
    if(missing(qb)){
      w <- wb/sum(wb)
    }else{
      w <- (pb*qb)/sum(pb*qb)
    }

    # compute index:
    return(weighted.mean(x=p1/p0, w=w))

  },

  "laspeyres" = function(p1, q1, w1, p0, q0, w0){

    # define and normalize weights:
    if(missing(q0)){
      w <- w0/sum(w0)
    }else{
      w <- p0*q0/sum(p0*q0)
    }

    # compute index:
    return(weighted.mean(x=p1/p0, w=w))

  },

  "paasche" = function(p1, q1, w1, p0, q0, w0){

    # define and normalize weights:
    if(missing(q1)){
      w <- w1/sum(w1)
    }else{
      w <- p1*q1/sum(p1*q1)
    }

    # compute index:
    return(1/weighted.mean(x=p0/p1, w=w))

  },

  "palgrave" = function(p1, q1, w1, p0, q0, w0){

    # define and normalize weights:
    if(missing(q1)){
      w <- w1/sum(w1)
    }else{
      w <- p1*q1/sum(p1*q1)
    }

    # compute index:
    return(weighted.mean(x=p1/p0, w=w))

  },

  "walsh" = function(p1, q1, w1, p0, q0, w0){

    # set weights:
    if(missing(q0) | missing(q1)){
      w0 <- w0/sum(w0)
      w1 <- w1/sum(w1)
    }else{
      w0 <- (p0*q0)/sum(p0*q0)
      w1 <- (p1*q1)/sum(p1*q1)
    }

    # compute index:
    w <- sqrt(w0*w1)
    w <- w/sum(w)
    return(weighted.mean(x=sqrt(p1/p0), w=w) / weighted.mean(x=sqrt(p0/p1), w=w))

  },

  "geo.laspeyres" = function(p1, q1, w1, p0, q0, w0){

    # define and normalize weights:
    if(missing(q0)){
      w <- w0/sum(w0)
    }else{
      w <- p0*q0/sum(p0*q0)
    }

    # compute index:
    return(exp(weighted.mean(x=log(p1/p0), w=w)))

  },

  "geo.paasche" = function(p1, q1, w1, p0, q0, w0){

    # define and normalize weights:
    if(missing(q1)){
      w <- w1/sum(w1)
    }else{
      w <- p1*q1/sum(p1*q1)
    }

    # compute index:
    return(exp(weighted.mean(x=log(p1/p0), w=w)))

  },

  "geo.walsh" = function(p1, q1, w1, p0, q0, w0){

    # set weights:
    if(missing(q0) | missing(q1)){
      w0 <- w0/sum(w0)
      w1 <- w1/sum(w1)
    }else{
      w0 <- (p0*q0)/sum(p0*q0)
      w1 <- (p1*q1)/sum(p1*q1)
    }

    # compute index:
    w <- sqrt(w0*w1)
    w <- w/sum(w)
    return(exp(weighted.mean(x=log(p1/p0), w=w)))

  },

  "geo.young" = function(p1, p0, pb, qb, wb){

    # define and normalize weights:
    if(missing(qb)){
      w <- wb/sum(wb)
    }else{
      w <- (pb*qb)/sum(pb*qb)
    }

    # compute index:
    return(exp(weighted.mean(x=log(p1/p0), w=w)))

  },

  "theil" = function(p1, q1, w1, p0, q0, w0){

    # set weights:
    if(missing(q0) | missing(q1)){
      w0 <- w0/sum(w0)
      w1 <- w1/sum(w1)
    }else{
      w0 <- (p0*q0)/sum(p0*q0)
      w1 <- (p1*q1)/sum(p1*q1)
    }

    # compute index:
    w <- (w0*w1*(w0+w1)/2)^(1/3)
    w <- w/sum(w)
    return(exp(weighted.mean(x=log(p1/p0), w=w)))

  },

  "toernqvist" = function(p1, q1, w1, p0, q0, w0){

    # set weights:
    if(missing(q0) | missing(q1)){
      w0 <- w0/sum(w0)
      w1 <- w1/sum(w1)
    }else{
      w0 <- (p0*q0)/sum(p0*q0)
      w1 <- (p1*q1)/sum(p1*q1)
    }

    # compute index:
    w <- 0.5*(w0/sum(w0) + w1/sum(w1))
    w <- w/sum(w)
    return(exp(weighted.mean(x=log(p1/p0), w=w)))

  },

  "svartia" = function(p1, q1, w1, p0, q0, w0){

    # set weights:
    if(missing(q0) | missing(q1)){
      w0 <- w0/sum(w0)
      w1 <- w1/sum(w1)
    }else{
      w0 <- (p0*q0)/sum(p0*q0)
      w1 <- (p1*q1)/sum(p1*q1)
    }

    # compute index:
    w <- ifelse(test=w1==w0, yes=w0, no=(w1-w0)/(log(w1)-log(w0)))
    w <- w/sum(w)
    return(exp(weighted.mean(x=log(p1/p0), w=w)))

  },

  "uvalue" = function(p1, q1, w1, p0, q0, w0){

    # set weights:
    if(missing(q0) | missing(q1)){
      w0 <- w0/sum(w0)
      w1 <- w1/sum(w1)
    }else{
      w0 <- (p0*q0)/sum(p0*q0)
      w1 <- (p1*q1)/sum(p1*q1)
    }

    # compute index:
    z <- 1
    return(weighted.mean(x=z/p0, w=w0) / weighted.mean(x=z/p1, w=w1))

  },

  "banerjee" = function(p1, q1, w1, p0, q0, w0){

    # set weights:
    if(missing(q0) | missing(q1)){
      w0 <- w0/sum(w0)
      w1 <- w1/sum(w1)
    }else{
      w0 <- (p0*q0)/sum(p0*q0)
      w1 <- (p1*q1)/sum(p1*q1)
    }

    # compute index:
    z <- (p0+p1)/2
    return(weighted.mean(x=z/p0, w=w0) / weighted.mean(x=z/p1, w=w1))

  },

  "davies" = function(p1, q1, w1, p0, q0, w0){

    # set weights:
    if(missing(q0) | missing(q1)){
      w0 <- w0/sum(w0)
      w1 <- w1/sum(w1)
    }else{
      w0 <- (p0*q0)/sum(p0*q0)
      w1 <- (p1*q1)/sum(p1*q1)
    }

    # compute index:
    z <- sqrt(p0*p1)
    return(weighted.mean(x=z/p0, w=w0) / weighted.mean(x=z/p1, w=w1))

  },

  "lehr" = function(p1, q1, w1=NULL, p0, q0, w0=NULL){

    # set weights:
    w0 <- (p0*q0)/sum(p0*q0)
    w1 <- (p1*q1)/sum(p1*q1)

    # compute index:
    z <- ifelse(test=(q0+q1)>0, yes=(p0*q0+p1*q1)/(q0+q1), no=0) # quantities needed!
    return(weighted.mean(x=z/p0, w=w0) / weighted.mean(x=z/p1, w=w1))

  }

)

Pmatched$cswd <- function(p1, q1=NULL, w1=NULL, p0, q0=NULL, w0=NULL){

  # compute carli indices:
  Pc <- Pmatched$carli(p1=p1, q1=q1, w1=w1, p0=p0, q0=q0, w0=w0)

  # compute harmonic indices:
  Ph <- Pmatched$harmonic(p1=p1, q1=q1, w1=w1, p0=p0, q0=q0, w0=w0)

  # compute index:
  return(sqrt(Pc*Ph))

}
Pmatched$fisher <- function(p1, q1, w1, p0, q0, w0){

  # compute laspeyres indices:
  Pl <- Pmatched$laspey(p1=p1, q1=q1, w1=w1, p0=p0, q0=q0, w0=w0)

  # compute paasche indices:
  Pp <- Pmatched$paasche(p1=p1, q1=q1, w1=w1, p0=p0, q0=q0, w0=w0)

  # compute index:
  return(sqrt(Pl*Pp))

}
Pmatched$drobisch <- function(p1, q1, w1, p0, q0, w0){

  # compute laspeyres indices:
  Pl <- Pmatched$laspey(p1=p1, q1=q1, w1=w1, p0=p0, q0=q0, w0=w0)

  # compute paasche indices:
  Pp <- Pmatched$paasche(p1=p1, q1=q1, w1=w1, p0=p0, q0=q0, w0=w0)

  # compute Fisher:
  return((Pl+Pp)/2)

}

# helper functions for comparison of multiple regions to
# one base region subsetting to intersecting items these
# will be called by index.pairs() and thus also geks(),
# where they are faster.
Pmatrix <- list(

  "jevons" = function(P, Q=NULL, W=NULL, base=1L, qbase=NULL){

    # compute index:
    res <- exp(colMeans(x=log(P/P[, base]), na.rm=TRUE))

    # set to NA when no intersecting prices were found:
    res[is.nan(res)] <- NA
    return(res)

  },

  "dutot" = function(P, Q=NULL, W=NULL, base=1L, qbase=NULL){

    # price matrix of base region:
    Pbase <- matrix(data=P[, base], ncol=ncol(P), nrow=nrow(P))

    # avoid that calculations are based on different sets:
    P[is.na(Pbase)] <- NA
    Pbase[is.na(P)] <- NA

    # compute index:
    res <- colMeans(x=P, na.rm=TRUE)/colMeans(x=Pbase, na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res)] <- NA
    return(res)

  },

  "carli" = function(P, Q=NULL, W=NULL, base=1L, qbase=NULL){

    # compute index:
    res <- colMeans(x=P/P[, base], na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res)] <- NA
    return(res)

  },

  "harmonic" = function(P, Q=NULL, W=NULL, base=1L, qbase=NULL){

    # compute index:
    res <- 1/colMeans(x=1/(P/P[, base]), na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res)] <- NA
    return(res)

  },

  "bmw" = function(P, Q=NULL, W=NULL, base=1L, qbase=NULL){

    # price matrix of base region:
    Pbase <- matrix(data=P[, base], ncol=ncol(P), nrow=nrow(P))

    # avoid that calculations are based on different sets:
    P[is.na(Pbase)] <- NA
    Pbase[is.na(P)] <- NA

    # compute index:
    res <- colMeans(x=sqrt(P/Pbase), na.rm=TRUE)/colMeans(x=sqrt(Pbase/P), na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res)] <- NA
    return(res)

  },

  "medgeworth" = function(P, Q, W=NULL, base=1L, qbase=NULL){

    # compute price ratios:
    R <- P/P[, base]

    # define weights:
    W <- matrix(data=P[,base]*(Q[,base]+Q), nrow=nrow(P), ncol=ncol(P))

    # normalize weights:
    W[is.na(R)] <- NA # NA when no price ratios
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- colSums(x=W*R, na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "lowe" = function(P, Q, W=NULL, base=1L, qbase=1L){

    # compute price ratios:
    R <- P/P[, base]

    # define weights:
    if(is.null(qbase)){
      W <- matrix(data=P[,base]*rowSums(Q, na.rm=TRUE), ncol=ncol(P), nrow=nrow(P))
    }else{
      W <- matrix(data=P[,base]*Q[,qbase], ncol=ncol(P), nrow=nrow(P))
    }

    # normalize weights:
    W[is.na(R)] <- NA # NA when no intersection of prices
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- colSums(x=W*R, na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "young" = function(P, Q, W=NULL, base=1L, qbase=1L){

    # compute price ratios:
    R <- P/P[, base]

    # define weights:
    if(is.null(qbase)){
      W <- matrix(data=rowMeans(P, na.rm=TRUE)*rowSums(Q, na.rm=TRUE), ncol=ncol(P), nrow=nrow(P))
    }else{
      W <- matrix(data=P[,qbase]*Q[,qbase], ncol=ncol(P), nrow=nrow(P))
    }

    # normalize weights:
    W[is.na(R)] <- NA # NA when no intersection of prices
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- colSums(x=W*R, na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "laspeyres" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- P/P[, base]

    # define weights:
    if(missing(Q)){
      W <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
    }else{
      W <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
    }

    # normalize weights:
    W[is.na(R)] <- NA # NA when no intersection of prices
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- colSums(x=W*R, na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "paasche" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- 1/(P/P[, base])

    # compute weights:
    if(missing(Q)){
      W <- W
    }else{
      W <- P*Q
    }

    # normalize weights:
    W[is.na(R)] <- NA # NA when no intersection of prices
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- 1/colSums(x=W*R, na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "palgrave" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- P/P[, base]

    # compute weights:
    if(missing(Q)){
      W <- W
    }else{
      W <- P*Q
    }

    # normalize weights:
    W[is.na(R)] <- NA # NA when no intersection of prices
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- colSums(x=W*R, na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "walsh" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- P/P[, base]

    # set weights:
    if(missing(Q)){
      Wbase <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- W
    }else{
      Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- P*Q
    }

    # normalize weights:
    Wbase[is.na(R)] <- NA
    Wbase <- Wbase/colSums(Wbase, na.rm=TRUE)[col(R)]
    Wall[is.na(R)] <- NA
    Wall <- Wall/colSums(Wall, na.rm=TRUE)[col(R)]

    # compute new weights:
    W <- sqrt(Wbase*Wall)
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- colSums(x=W*sqrt(R), na.rm=TRUE)/colSums(x=W*sqrt(1/R), na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*sqrt(R)))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "geo.laspeyres" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- log(P/P[, base])

    # define weights:
    if(missing(Q)){
      W <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
    }else{
      W <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
    }

    # normalize weights:
    W[is.na(R)] <- NA # NA when no intersection of prices
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- exp(colSums(x=W*R, na.rm=TRUE))

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "geo.paasche" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- log(1/(P/P[, base]))

    # compute weights:
    if(missing(Q)){
      W <- W
    }else{
      W <- P*Q
    }

    # normalize weights:
    W[is.na(R)] <- NA # NA when no intersection of prices
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- 1/exp(colSums(x=W*R, na.rm=TRUE))

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "geo.walsh" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- log(P/P[, base])

    # set weights:
    if(missing(Q)){
      Wbase <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- W
    }else{
      Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- P*Q
    }

    # normalize weights:
    Wbase[is.na(R)] <- NA
    Wbase <- Wbase/colSums(Wbase, na.rm=TRUE)[col(R)]
    Wall[is.na(R)] <- NA
    Wall <- Wall/colSums(Wall, na.rm=TRUE)[col(R)]

    # compute new weights:
    W <- sqrt(Wbase*Wall)
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- exp(colSums(x=W*R, na.rm=TRUE))

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "geo.young" = function(P, Q, W=NULL, base=1L, qbase=1L){

    # compute price ratios:
    R <- log(P/P[, base])

    if(is.null(qbase)){
      W <- matrix(data=rowMeans(P, na.rm=TRUE)*rowSums(Q, na.rm=TRUE), ncol=ncol(P), nrow=nrow(P))
    }else{
      W <- matrix(data=P[,qbase]*Q[,qbase], ncol=ncol(P), nrow=nrow(P))
    }

    # normalize weights:
    W[is.na(R)] <- NA # NA when no intersection of prices:
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- exp(colSums(x=W*R, na.rm=TRUE))

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "theil" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- log(P/P[, base])

    # set weights:
    if(missing(Q)){
      Wbase <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- W
    }else{
      Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- P*Q
    }

    # normalize weights:
    Wbase[is.na(R)] <- NA
    Wbase <- Wbase/colSums(Wbase, na.rm=TRUE)[col(R)]
    Wall[is.na(R)] <- NA
    Wall <- Wall/colSums(Wall, na.rm=TRUE)[col(R)]

    # compute new weights:
    W <- (Wall*Wbase*(Wall+Wbase)/2)^(1/3)
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- exp(colSums(x=W*R, na.rm=TRUE))

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "toernqvist" = function(P, Q, W, base=1L, qbase=NULL){

    # compute price ratios:
    R <- log(P/P[, base])

    # set weights:
    if(missing(Q)){
      Wbase <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- W
    }else{
      Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- P*Q
    }

    # normalize weights:
    Wbase[is.na(R)] <- NA
    Wbase <- Wbase/colSums(Wbase, na.rm=TRUE)[col(R)]
    Wall[is.na(R)] <- NA
    Wall <- Wall/colSums(Wall, na.rm=TRUE)[col(R)]

    # compute new weights:
    W <- 0.5*(Wbase+Wall)
    W <- W/colSums(x=W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- exp(colSums(x=W*R, na.rm=TRUE))

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "svartia" = function(P, Q, W, base=1L, qbase=NULL){

    # compute logarithmic differences:
    R <- log(P/P[, base])

    # set weights:
    if(missing(Q)){
      Wbase <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- W
    }else{
      Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- P*Q
    }

    # normalize weights:
    Wbase[is.na(R)] <- NA
    Wbase <- Wbase/colSums(Wbase, na.rm=TRUE)[col(R)]
    Wall[is.na(R)] <- NA
    Wall <- Wall/colSums(Wall, na.rm=TRUE)[col(R)]

    # compute new weights:
    W <- (Wall-Wbase)/(log(Wall)-log(Wbase))
    W <- ifelse(test=Wall==Wbase, yes=Wbase, no=W)
    W <- W/colSums(W, na.rm=TRUE)[col(W)]

    # compute index:
    res <- exp(colSums(x=W*R, na.rm=TRUE))

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(W*R))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "uvalue" = function(P, Q, W, base=1L, qbase=NULL){

    # set base period prices:
    Pbase <- matrix(data=P[,base], ncol=ncol(P), nrow=nrow(P))

    # set weights:
    if(missing(Q)){
      Wbase <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- W
    }else{
      Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- P*Q
    }

    # normalize weights:
    Wbase[is.na(Pbase) | is.na(P)] <- NA
    Wbase <- Wbase/colSums(x=Wbase, na.rm=TRUE)[col(Wbase)]
    Wall[is.na(Pbase) | is.na(P)] <- NA
    Wall <- Wall/colSums(x=Wall, na.rm=TRUE)[col(Wall)]

    # compute index:
    Z <- 1
    res <- colSums(x=Wbase*(Z/Pbase), na.rm=TRUE)/colSums(x=Wall*(Z/P), na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(Wbase*(Z/Pbase)))<=0 | colSums(!is.na(Wall*(Z/P)))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "banerjee" = function(P, Q, W, base=1L, qbase=NULL){

    # set base period prices:
    Pbase <- matrix(data=P[,base], ncol=ncol(P), nrow=nrow(P))

    # set weights:
    if(missing(Q)){
      Wbase <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- W
    }else{
      Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- P*Q
    }

    # normalize weights:
    Wbase[is.na(Pbase) | is.na(P)] <- NA
    Wbase <- Wbase/colSums(x=Wbase, na.rm=TRUE)[col(Wbase)]
    Wall[is.na(Pbase) | is.na(P)] <- NA
    Wall <- Wall/colSums(x=Wall, na.rm=TRUE)[col(Wall)]

    # compute index:
    Z <- (Pbase+P)/2
    res <- colSums(x=Wbase*(Z/Pbase), na.rm=TRUE)/colSums(x=Wall*(Z/P), na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(Wbase*(Z/Pbase)))<=0 | colSums(!is.na(Wall*(Z/P)))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "davies" = function(P, Q, W, base=1L, qbase=NULL){

    # set base period prices:
    Pbase <- matrix(data=P[,base], ncol=ncol(P), nrow=nrow(P))

    # set weights:
    if(missing(Q)){
      Wbase <- matrix(data=W[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- W
    }else{
      Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
      Wall <- P*Q
    }

    # normalize weights:
    Wbase[is.na(Pbase) | is.na(P)] <- NA
    Wbase <- Wbase/colSums(x=Wbase, na.rm=TRUE)[col(Wbase)]
    Wall[is.na(Pbase) | is.na(P)] <- NA
    Wall <- Wall/colSums(x=Wall, na.rm=TRUE)[col(Wall)]

    # compute index:
    Z <- sqrt(Pbase*P)
    res <- colSums(x=Wbase*(Z/Pbase), na.rm=TRUE)/colSums(x=Wall*(Z/P), na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(Wbase*(Z/Pbase)))<=0 | colSums(!is.na(Wall*(Z/P)))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  },

  "lehr" = function(P, Q, W=NULL, base=1L, qbase=NULL){

    # set base period prices:
    Pbase <- matrix(data=P[,base], ncol=ncol(P), nrow=nrow(P))

    # set weights:
    Wbase <- matrix(data=P[,base]*Q[,base], ncol=ncol(P), nrow=nrow(P))
    Wall <- P*Q

    # normalize weights:
    Wbase[is.na(Pbase) | is.na(P)] <- NA
    Wbase <- Wbase/colSums(x=Wbase, na.rm=TRUE)[col(Wbase)]
    Wall[is.na(Pbase) | is.na(P)] <- NA
    Wall <- Wall/colSums(x=Wall, na.rm=TRUE)[col(Wall)]

    # compute index:
    Z <- (Pbase*Q[,base]+P*Q)/(Q[,base]+Q) # we still need quantities!
    res <- colSums(x=Wbase*(Z/Pbase), na.rm=TRUE)/colSums(x=Wall*(Z/P), na.rm=TRUE)

    # set to NA when no intersecting prices were found:
    res[is.nan(res) | colSums(!is.na(Wbase*(Z/Pbase)))<=0 | colSums(!is.na(Wall*(Z/P)))<=0] <- NA
    # -> colSums() returns 0 when everything is NA
    return(res)

  }

)

Pmatrix$cswd <- function(P, Q=NULL, W=NULL, base=1L, qbase=NULL){

  # compute carli indices:
  Pc <- Pmatrix$carli(P=P, Q=Q, W=W, base=base)

  # compute harmonic indices:
  Ph <- Pmatrix$harmonic(P=P, Q=Q, W=W, base=base)

  # compute index:
  return(sqrt(Ph*Pc))

}
Pmatrix$fisher <- function(P, Q, W, base=1L, qbase=NULL){

  # compute laspeyres indices:
  Pl <- Pmatrix$laspey(P=P, Q=Q, W=W, base=base)

  # compute paasche indices:
  Pp <- Pmatrix$paasche(P=P, Q=Q, W=W, base=base)

  # compute Fisher:
  return(sqrt(Pl*Pp))

}
Pmatrix$drobisch <- function(P, Q, W, base=1L, qbase=NULL){

  # compute laspeyres indices:
  Pl <- Pmatrix$laspey(P=P, Q=Q, W=W, base=base)

  # compute paasche indices:
  Pp <- Pmatrix$paasche(P=P, Q=Q, W=W, base=base)

  # compute index:
  return((Pl+Pp)/2)

}

# main function to be called, used for input checking
# and data preparation, which is the same for each
# bilateral index
bilateral.index <- function(p, r, n, q, w=NULL, method, base=NULL, settings=list()){

  # set default if missing:
  if(missing(q)) q <- NULL
  if(missing(w)) w <- NULL

  # set default settings if missing:
  settings <- configure.settings(

    s=settings,

    # exported settings:
    "chatty" = getOption("pricelevels.chatty"),
    "plot" = getOption("pricelevels.plot"),
    "qbase" = getSetting("qbase"),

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
  check.num(x=q, null.ok=TRUE, int=c(0, Inf))
  check.num(x=w, null.ok=TRUE, int=c(0, Inf))
  check.char(x=method, min.len=1, max.len=Inf, na.ok=FALSE)
  check.char(x=base, min.len=1, max.len=1, null.ok=TRUE, na.ok=FALSE)
  check.lengths(p=p, r=r, n=n, q=q, w=w)

  # settings:
  check.log(x=settings$chatty, min.len=1, max.len=1, na.ok=FALSE)
  check.log(x=settings$plot, min.len=1, max.len=1, na.ok=FALSE)
  check.char(x=settings$qbase, min.len=1, max.len=1, null.ok=TRUE, na.ok=FALSE)

  # warn if unexpected settings are provided:
  warn.settings(s=settings, warn=settings$warn)

  # allowed index methods:
  mvals <- pindices[pindices$type=="bilateral", ]

  # check against allowed index methods:
  m <- match.arg(arg=method, choices=mvals$name, several.ok=TRUE)

  # error if quantities or weights required but not provided:
  if(any(m%in%mvals$name[mvals$uses_q==TRUE & mvals$uses_w==TRUE]) && is.null(q) && is.null(w)){
    stop("Non-valid input -> q or w required but both missing", call.=FALSE)
  }

  # error if quantities required but not provided:
  if(any(m%in%mvals$name[mvals$uses_q==TRUE & mvals$uses_w==FALSE]) && is.null(q)){
    stop("Non-valid input for q -> missing input", call.=FALSE)
  }

  # initialize data:
  pdata <- arrange(p=p, r=r, n=n, q=q, w=w, base=base, settings=settings)

  # set base region:
  base <- set.base(r=pdata$r, base=base, null.ok=FALSE, settings=settings)

  # intersection with base region prices and weights:
  pdata <- merge(x=pdata, y=pdata[r==base,], by="n", all=FALSE, suffixes=c("","_base"))

  # compute lowe, young and geometric young indices:
  out.lowe <- out.young <- out.geoyoung <-NULL
  if(any(c("lowe","young","geo.young")%in%m)){

    # set qbase-region:
    settings$qbase <- set.base(r=pdata$r, base=settings$qbase, null.ok=TRUE, qbase=TRUE, settings=settings)

    # add data:
    if(is.null(settings$qbase)){
      pdata.qbase <- pdata[, list("p"=mean(p),"q"=sum(q)), by="n"]
    }else{
      pdata.qbase <- pdata[r==settings$qbase, list(n,p,q)]
    }
    pdata <- merge(x=pdata, y=pdata.qbase, by="n", all=FALSE, suffixes=c("","_qbase"))

    if("lowe"%in%m){
      out.lowe <- pdata[, Pmatched$lowe(p1=p, p0=p_base, qb=q_qbase), by="r"]
    }

    if("young"%in%m){
      out.young <- pdata[, Pmatched$young(p1=p, p0=p_base, pb=p_qbase, qb=q_qbase), by="r"]
    }

    if("geo.young"%in%m){
      out.geoyoung <- pdata[, Pmatched$geo.young(p1=p, p0=p_base, pb=p_qbase, qb=q_qbase), by="r"]
    }

  }

  # compute remaining indices:
  msub <- setdiff(m, c("lowe","young","geo.young"))

  # set "matched index function" based on method:
  indexfn <- Pmatched[match(x=msub, table=names(Pmatched))]

  # loop over all indices:
  out <- vector(mode="list", length=length(msub))
  for(j in seq_along(msub)){

    # compute price index for each region:
    if(is.null(q)){
      out[[j]] <- pdata[, indexfn[[j]](p1=p, w1=w, p0=p_base, w0=w_base), by="r"]
    }else{
      out[[j]] <- pdata[, indexfn[[j]](p1=p, q1=q, p0=p_base, q0=q_base), by="r"]
    }

  }

  # gather data:
  names(out) <- msub
  out <- rbindlist(
    l=c(list("lowe"=out.lowe, "young"=out.young, "geo.young"=out.geoyoung), out),
    use.names=TRUE, fill=TRUE, idcol="index")
  out <- as.matrix(x=dcast(data=out, formula=index~r, value.var="V1", fill=NA), rownames=TRUE)
  out <- out[match(x=m, table=rownames(out)), , drop=FALSE]

  # ensure that results contain all regions, also in cases
  # where no product matches were found. This is important
  # in cases of incomplete price data:
  r.lvl <- levels(factor(r))
  out <- out[ ,match(x=r.lvl, table=colnames(out)), drop=FALSE]
  colnames(out) <- r.lvl

  if(settings$plot){

    # compute price ratios:
    pdata[, "ratio":=ratios(p=p, r=r, n=n, q=q, w=w, base=base, settings=list(chatty=FALSE, static=TRUE))]
    pdata[, "region":=factor(r, levels=r.lvl)]
    plot.pricelevels(data=pdata, P=out)

  }

  # print output to console:
  return(out)

}

# package functions:
jevons <- function(p, r, n, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, w=NULL, q=NULL, method="jevons", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
dutot <- function(p, r, n, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, w=NULL, q=NULL, method="dutot", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
carli <- function(p, r, n, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, w=NULL, q=NULL, method="carli", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
harmonic <- function(p, r, n, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, w=NULL, q=NULL, method="harmonic", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
bmw <- function(p, r, n, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, w=NULL, q=NULL, method="bmw", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
cswd <- function(p, r, n, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, w=NULL, q=NULL, method="cswd", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
medgeworth <- function(p, r, n, q, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=NULL, method="medgeworth", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
uvalue <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="uvalue", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
davies <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="davies", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
banerjee <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="banerjee", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
lehr <- function(p, r, n, q, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=NULL, method="lehr", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
lowe <- function(p, r, n, q, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=NULL, method="lowe", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
young <- function(p, r, n, q, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=NULL, method="young", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
laspeyres <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="laspey", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
paasche <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="paasche", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
palgrave <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="palgrave", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
fisher <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="fisher", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
drobisch <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="drobisch", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
walsh <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="walsh", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
geo.laspeyres <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="geo.laspey", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
geo.paasche <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="geo.paasche", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
geo.walsh <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="geo.walsh", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
geo.young <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="geo.young", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
theil <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="theil", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
toernqvist <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="toernq", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}
svartia <- function(p, r, n, q, w=NULL, base=NULL, settings=list()){

  res <- bilateral.index(r=r, n=n, p=p, q=q, w=w, method="svartia", base=base, settings=settings)
  res <- stats::setNames(as.vector(res), colnames(res))
  return(res)

}

# END
