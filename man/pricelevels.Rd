\name{pricelevels}

\alias{pricelevels}
\alias{list.indices}

\title{Regional price levels}

\description{Simultaneous calculation of regional price levels using multiple index number methods.}

\usage{
# list all available price indices:
list.indices()

# compute price levels using multiple indices:
pricelevels(p, r, n, q=NULL, w=NULL, base=NULL, settings=list())
}

\arguments{
   \item{p}{A numeric vector of positive prices.}
   \item{r, n}{A character vector or factor of regional entities \code{r} and products \code{n}, respectively.}
   \item{q, w}{A numeric vector of non-negative quantities \code{q} or expenditure share weights \code{w}.
   Either \code{q} or \code{w} must be provided for weighted indices.
   If both \code{q} and \code{w} are provided, \code{q} will be used.}
   \item{base}{A character specifying the base region to which the price levels are expressed.
   If \code{NULL}, the base region is set internally.}
   \item{settings}{A list of control settings to be used. The following settings are supported:
   \itemize{
   \item \code{chatty} : A logical specifying if warnings and info messages should be printed or not. The default is \code{getOption("pricelevels.chatty")}.
   %\item \code{connect} : A logical specifying if the data should be checked for connectedness or not. The default is \code{getOption("pricelevels.connect")}. If the data are not connected, price levels are computed within the biggest block of connected regions or the block of regions to which the \code{base} region belongs. See also \code{\link{connect}()}.
   \item \code{plot} : A logical specifying if the calculated price levels should be plotted or not. If \code{TRUE}, the price ratios of each region are displayed as boxplots and the price levels are added as colored points. The default is \code{getOption("pricelevels.plot")}.
   \item \code{method} : A character specifying the index method(s) used to aggregate individual prices into price indices. See \code{list.indices()} for allowed values. The default is \code{NULL} in which case all possible price indices are computed.
   \item \code{...} : Further settings allowed for the index methods.
   The following two settings are overridden by predefined values:
   \code{solve='iterative'} (for \code{\link{gkhamis}}) and \code{norm.weights=TRUE} (for \code{\link{cpd}} and \code{\link{nlcpd}}).
   }}
}

\author{Sebastian Weinand}

\details{
Before calculations start, the data are prepared as follows:
\enumerate{
  \item Missing values (\code{NA}) are removed.
  \item The data are checked to be connected.
  If not, they are subsetted to the block of regions to which the \code{base} region belongs or to the biggest block of connected regions if \code{base=NULL} (see also \code{\link{connect}()}).
  \item Duplicated observations for \code{r} and \code{n} are aggregated, that is, duplicated prices \code{p} and weights \code{w} are averaged and duplicated quantities \code{q} added up.
  \item Products with prices in only one region \code{r} are removed if the data contain more than one region.
  \item Expenditure share weights are derived from prices \code{p} and quantities \code{q}.
  If only weights \code{w} are provided, these are normalized such that they add up to 1 for each region \code{r}
  It is important to note that the weights \code{w} must represent expenditure shares defined as \eqn{w_i^r = p_i^r q_i^r / \sum_{j=1}^{N} p_j^r q_j^r}.
}
}

\value{A matrix of price levels where the rows contain the index methods and the columns the regions.}

\examples{
\donttest{# sample complete price data:
set.seed(123)
dt1 <- rdata(R=3, B=1, N=5)

# compute specific unweighted price indices:
dt1[, pricelevels(p=price, r=region, n=product, base="1",
                  settings=list(method=c("jevons","cswd","bmw")))]

# compute all unweighted price indices:
dt1[, pricelevels(p=price, r=region, n=product, base="1")]

# compute the price indices using all methods:
dt1[, pricelevels(p=price, r=region, n=product, q=quantity, base="1")]

# add price data:
dt2 <- rdata(R=4, B=1, N=4)
dt2[, "region":=factor(region, labels=4:7)]
dt2[, "product":=factor(product, labels=6:9)]
dt <- rbind(dt1, dt2)
dt[, is.connected(r=region, n=product)] # non-connected now

# compute all unweighted indices:
dt[, pricelevels(p=price, r=region, n=product, base="1")]

# change base region:
dt[, pricelevels(p=price, r=region, n=product, base="4")]}
}
