# carparts.csv

Monthly demand for car parts, January 1998 to March 2002 (51 months), used by the
vignette "Stock Planning for Slow-Moving Spare Parts". One column per part (the column
name is the part number), one row per month, no missing values.

Source: the data set `carparts` of the R package `expsmooth` (Rob J. Hyndman,
GPL-3), which accompanies Hyndman, R. J., Koehler, A. B., Ord, J. K. and
Snyder, R. D. (2008), *Forecasting with Exponential Smoothing: The State Space
Approach*, Springer. The original data set has 2,674 parts; this file keeps the 2,121
parts with at least 24 months of data and a mean monthly demand strictly between 0
and 1, the subset the vignette analyses. Values are unchanged.
