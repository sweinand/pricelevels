# Price level comparisons

The `pricelevels`-package provides index number methods for price comparisons within or between countries.
Currently, the following index number methods (or price indices) are implemented.

1. **Bilateral price indices**:
    - Unweighted indices:
      * Jevons: `jevons()`
      * Dutot: `dutot()`
      * Carli: `carli()`
      * Harmonic: `harmonic()`
      * BMW: `bmw()`
      * CSWD: `cswd()`
    - Exogenous price-standardization (or unit value) indices:
      * Unit value: `uvalue()`
      * Banerjee: `banerjee()`
      * Davies: `davies()`
      * Lehr: `lehr()`
    - Quantity- and expenditure-share-weighted indices:
      * (Geometric) Laspeyres: `laspeyres()` and `geo.laspeyres()`
      * (Geometric) Paasche: `paasche()` and `geo.paasche()`
      * Fisher: `fisher()`
      * Törnqvist: `toernqvist()`
      * (Geometric) Walsh: `walsh()` and `geo.walsh()`
      * Theil: `theil()`
      * Marshall-Edgeworth: `medgeworth()`
      * Palgrave: `palgrave()`
      * Sato-Vartia: `svartia()`
      * Drobisch: `drobisch()`
      * Lowe: `lowe()`
      * (Geometric) Young: `young()` and `geo.young()`
2. **Multilateral price indices**: 
    - Exogenous price-standardization methods:
      * Augmented Lehr: `aug.lehr()`
      * Augmented Banerjee: `aug.banerjee()`
      * Gerardi: `gerardi()`
    - Endogenous price-standardization methods:
      * Geary-Khamis: `gkhamis()`
      * Iklé: `ikle()`
      * Rao system: `rao()`
      * Rao-Hajargasht: `rhajargasht()` 
    - CPD and NLCPD methods: `cpd()` and `nlcpd()`
    - GEKS method: `geks()`

Moreover, the package offers functions for sampling and characterizing price data.
To some extent, it can also be used for price comparisons over time, which usually rely on the same index number methods.
However, the chaining (or splicing) of the resulting temporal price indices is not supported by the `pricelevels`-package.

The package is designed based on `R`'s [`data.table`](https://CRAN.R-project.org/package=data.table)-package.
