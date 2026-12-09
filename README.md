# gtop

Reconciliation methods for hierarchical time series forecasting. Given
forecasts for K individual series and for their total, `gtop` returns
forecasts that satisfy the aggregate constraint (individuals sum to the total).

Three methods are implemented:

* `proj()`: simple weighted L2 projection
* `hts()`: OLS reconciliation (Hyndman, Ahmed, Athanasopoulos & Shang, 2011)
* `gtop()`: game-theoretically optimal reconciliation with bounds on the
  individual corrections (van Erven & Cugliari, 2014), solved either by
  quadratic programming (`solver = "quad"`) or a lasso-type solver
  (`solver = "lasso"`)

## Installation

```r
# install.packages("remotes")
remotes::install_github("cugliari/gtop")
```

## Example

```r
library(gtop)

K <- 5
gtop(preds_indiv   = rep(0, K),
     pred_total    = 1,
     weights_indiv = rep(1, K),
     weight_total  = 2,
     bounds_indiv  = rep(1 / K, K))
```

## References

van Erven, T. and Cugliari, J. (2014). Game-theorically Optimal Reconciliation
of Contemporaneous Hierarchical Time Series Forecasts. In *Modeling and
Stochastic Learning for Forecasting in High Dimension* (eds. Antoniadis,
Brossat & Poggi), Springer.

Hyndman, R. J., Ahmed, R. A., Athanasopoulos, G. and Shang, H. L. (2011).
Optimal combination forecasts for hierarchical time series.
*Computational Statistics & Data Analysis*, 55(9), 2579-2589.
