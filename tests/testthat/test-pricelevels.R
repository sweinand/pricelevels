# START


options(pricelevels.chatty=FALSE)


# price indices:
Punw <- sort(pricelevels:::pindices[uses_none==TRUE, name])
Pw <- sort(pricelevels:::pindices[(uses_none==TRUE & uses_q==FALSE) | uses_w==TRUE, name])
Pq <- sort(pricelevels:::pindices[, name])


# Data with one region only -----------------------------------------------


# example data:
set.seed(123)
dt <- rdata(R=1, B=1, N=4)

expect_equal(
  dt[, pricelevels(p=price, r=region, n=product, base="1")],
  matrix(data=1, ncol=1, nrow=length(Punw), dimnames=list(Punw, "1"))
)

expect_equal(
  dt[, pricelevels(p=price, r=region, n=product, w=weight, base="1")],
  matrix(data=1, ncol=1, nrow=length(Pw), dimnames=list(Pw, "1"))
)

expect_equal(
  dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1")],
  matrix(data=1, ncol=1, nrow=length(Pq), dimnames=list(Pq, "1"))
)


# Data with one product only ----------------------------------------------


# example data with one product only:
set.seed(123)
dt <- rdata(R=4, B=1, N=1)

expect_no_error(
  dt[, pricelevels(p=price, r=region, n=product, base="1")]
)

expect_no_error(
  dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1")]
)

expect_no_error(
  dt[, pricelevels(p=price, r=region, n=product, w=quantity, base="1")]
)


# Data with gaps ----------------------------------------------------------


# example data:
set.seed(1)
dt <- rdata(R=3, B=1, N=4, gaps=0.2, settings=list("gaps.exclude"=data.frame("r"=1, "n"=NA)))
dt[, "weight" := rweights(r=region, b=product, type=~b)]

# expect no error:
expect_no_error(
  dt[, pricelevels(p=price, r=region, n=product, base="1")]
)

expect_no_error(
  dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1")]
)

expect_no_error(
  dt[, pricelevels(p=price, r=region, n=product, w=quantity, base="1")]
)

# check rebasing:
expect_equal(
  dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1")][,1],
  setNames(rep(1, length(Pq)), Pq)
)

expect_equal(
  dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="2")][,2],
  setNames(rep(1, length(Pq)), Pq)
)

# test quantities versus shares as weights:
dt[, "share" := (price*quantity)/sum(price*quantity), by="region"]

A <- dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1")]
B <- dt[, pricelevels(p=price, r=region, n=product, w=share, base="1")]

expect_true(
  all(abs(A[rownames(A)%in%intersect(rownames(A), rownames(B)),]-B)<1e-5, na.rm=TRUE)
)


# Non-connected data ------------------------------------------------------


# example data:
set.seed(123)
dt1 <- pricelevels::rdata(R=3, B=1, N=5)
dt2 <- pricelevels::rdata(R=4, B=1, N=4)
dt2[, "region":=factor(region, labels=4:7)]
dt2[, "product":=factor(product, labels=6:9)]
dt <- rbind(dt1, dt2)

expect_error(
  dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1", settings=list(connect=FALSE))]
)

expect_equal(
  is.na(dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1")]),
  matrix(data=rep(c(FALSE,TRUE), c(3,4)), byrow=TRUE, ncol=7, nrow=length(Pq), dimnames=list(Pq,1:7))
)

expect_equal(
  is.na(dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="4")]),
  matrix(data=rep(c(TRUE,FALSE), c(3,4)), byrow=TRUE, ncol=7, nrow=length(Pq), dimnames=list(Pq,1:7))
)


# Further output checks ---------------------------------------------------


# one index method:
methods <- c("jevons")
P <- dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(method=methods))]
expect_true(is.matrix(P))
expect_equal(rownames(P), methods)
expect_equal(colnames(P), levels(dt$region))
expect_equal(nrow(P), length(methods))

# several index methods:
methods <- c("geks.jevons","bmw","jevons")
P <- dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(method=methods))]
expect_true(is.matrix(P))
expect_equal(rownames(P), methods)
expect_equal(colnames(P), levels(dt$region))
expect_equal(nrow(P), length(methods))

# several index methods but three not possible to calculate:
methods <- c("geks.jevons","bmw","laspeyres","jevons","XXX","medgeworth")
P <- dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(method=methods))]
expect_true(is.matrix(P))
expect_equal(rownames(P), setdiff(methods, c("laspeyres","XXX","medgeworth")))
expect_equal(colnames(P), levels(dt$region))
expect_equal(nrow(P), length(methods)-3L)

# several index methods but none possible to calculate:
methods <- c("laspeyres","XXX","medgeworth")
P <- dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(method=methods))]
expect_true(is.matrix(P))
expect_equal(rownames(P), NULL)
expect_equal(colnames(P), levels(dt$region))
expect_equal(nrow(P), length(methods)-3L)

# all unweighted index methods:
P <- dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(method=NULL))]
expect_true(is.matrix(P))
expect_equal(rownames(P), sort(Punw))
expect_equal(colnames(P), levels(dt$region))
expect_equal(nrow(P), length(Punw))

# all index methods available in package:
P <- dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1", settings=list(method=NULL))]
expect_true(is.matrix(P))
expect_equal(rownames(P), list.indices())
expect_equal(colnames(P), levels(dt$region))
expect_equal(nrow(P), length(list.indices()))


# Settings and inputs -----------------------------------------------------


# example data:
set.seed(123)
dt <- rdata(R=3, B=1, N=4)

expect_no_warning(
  dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(method="jevons", chatty=TRUE))]
)

expect_warning(
  dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(method="abc", chatty=TRUE))]
)

expect_warning(
  dt[, pricelevels(p=price, r=region, n=product, w=, base="1", settings=list(method="medgeworth", chatty=TRUE))]
)

expect_warning(
  dt[, pricelevels(p=price, r=region, n=product, w=, base="1", settings=list(method="laspeyres", chatty=TRUE))]
)

expect_warning(
  dt[, pricelevels(p=price, r=region, n=product, q=, w=, base="1", settings=list(method="laspeyres", chatty=TRUE))]
)

expect_error(
  dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(chatty="abc"))]
)

expect_error(
  dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(plot="abc"))]
)

expect_error(
  dt[, pricelevels(p=price, r=region, n=product, base="1", settings=list(w.pairs="abc"))]
)

expect_error(
  dt[, pricelevels(p=price, r=region, n=product, q=quantity, base="1", settings=list(solve="abc"))]
)


# END

