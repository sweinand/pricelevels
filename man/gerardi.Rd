\name{gerardi}

\alias{gerardi}
\alias{aug.lehr}
\alias{aug.banerjee}

\title{Multilateral exogenous price-standardization methods}

\description{
Calculation of regional price levels using the
\itemize{
  \item Augmented Banerjee index: \code{aug.banerjee()}
  \item Augmented Lehr index (Auer, 2017; Lamboray, 2017): \code{aug.lehr()}
  \item Augmented Davies or Gerardi index (Gerardi, 1974; Eurostat, 1978): \code{gerardi()}
}
}

\usage{
aug.banerjee(p, r, n, q, w=NULL, base=NULL, simplify=TRUE, settings=list())

aug.lehr(p, r, n, q, base=NULL, simplify=TRUE, settings=list())

gerardi(p, r, n, q, w=NULL, base=NULL, simplify=TRUE, settings=list())
}

\arguments{
   \item{p}{A numeric vector of positive prices.}
   \item{r, n}{A character vector or factor of regional entities \code{r} and products \code{n}, respectively.}
   \item{q, w}{A numeric vector of non-negative quantities \code{q} or expenditure share weights \code{w}.
   If both \code{q} and \code{w} are provided, \code{q} will be used.}
   \item{base}{A character specifying the base region to which the price levels are expressed.
   If \code{NULL}, they refer to the (unweighted) regional average.}
   \item{simplify}{A logical indicating whether a named vector of estimated regional price levels (\code{TRUE}) should be returned, or also the average product prices.}
   \item{settings}{A list of control settings to be used. The following settings are supported:
   \itemize{
   \item \code{chatty} : A logical specifying if warnings and info messages should be printed or not. The default is \code{getOption("pricelevels.chatty")}.
   %\item \code{connect} : A logical specifying if the data should be checked for connectedness or not. The default is \code{getOption("pricelevels.connect")}. If the data are not connected, price levels are computed within the biggest block of connected regions or the block of regions to which the \code{base} region belongs. See also \code{\link{connect}()}.
   \item \code{plot} : A logical specifying if the calculated price levels should be plotted or not. If \code{TRUE}, the price ratios of each region are displayed as boxplots and the price levels are added as colored points. The default is \code{getOption("pricelevels.plot")}.
   }}
}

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

\author{Sebastian Weinand}

\references{
Auer, L. von (2017). Processing scanner data by an augmented GUV index. \emph{Eurostat Review on National Accounts and Macroeconomic Indicators (EURONA)}, 1/2017, 73–91.

Eurostat (1978). Comparison in real values of the aggregates of ESA 1975. Publications Office, Luxembourg.

Gerardi, D. (1974). Sul problema della comparazione dei poteri d'acquisto delle valute. Istituto di Statistica dell'Università di Padova, Series Papers.

Lamboray, C. (2017). The Geary Khamis index and the Lehr index: How much do they differ? 15th meeting of the Ottawa Group on Price Indices, Germany, Eltville, 10–12 May.
}

\value{
For \code{simplify=TRUE}, a named vector of regional price levels.
Otherwise, for \code{simplify=FALSE}, a list containing the named vector of international product prices and regional price levels.
}

\examples{
require(data.table)

# example data:
set.seed(123)
dt1 <- rdata(R=3, B=1, N=5)

# Gerardi price index:
dt1[, gerardi(p=price, q=quantity, r=region, n=product)]

# add price data:
dt2 <- rdata(R=4, B=1, N=4)
dt2[, "region":=factor(region, labels=4:7)]
dt2[, "product":=factor(product, labels=6:9)]
dt <- rbind(dt1, dt2)
dt[, is.connected(r=region, n=product)] # non-connected now

# compute expenditure share weights:
dt[, "share" := price*quantity/sum(price*quantity), by="region"]

# Gerardi index with quantites or expenditure share weights:
dt[, gerardi(p=price, q=quantity, r=region, n=product)]
dt[, gerardi(p=price, w=share, r=region, n=product)]
}
