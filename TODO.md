# TODO

 * `idCollinear()`: Fails for very small values, make abs(det) test relative to scale
 * `getRangeStatEff.Rd` formula mismatch. The docs say efficiency is “one over the square root of” nTotal·CV², but the code computes 1/(nTotal*CV^2) with no sqrt. The values are also not normalized (RS efficiency ≈3.1 at n=5, where the Rayleigh estimator should be near 1, i.e. 1/(2*nTotal*CV^2)). Clarify the definition.
 * `getRangeStatCI()` is prediction interval, not confidence interval
 * pMaxwell upper tail loses precision (maxwell.R:42). 1 - (cdf) cancels in the far tail. Use 2*pnorm(z, lower.tail=FALSE) + sqrt(2/pi)*z*exp(-z^2/2
 * quantile functions should return 0 / Inf for p=1
 * `getRiceParam()`: Li-Zhang-Dai estimator should be applied to the standardized statistic N*sum(ctr^2)/sigma^2 (noncentral chi² with df=p) and then scaled back
 * `saddlepoint()`: near the mean fall back to a Lugannani-Rice limit 
 * function: rescale group to make variances equal, by removing excess variance from x or y, or Mahalanobis + rescaling?
 * function: take group n - return uncertainty of zero estimate as mean (sigma*sqrt(pi/2)) and median (sigma*sqrt(2*log(2))) in terms of multiples of Rayleigh sigma, or supply sigma estimate, or supply data to estimate sigma (p95)
 * `bs4Dash` shiny app: active distance to target should depend on current group selection

## Short / medium term
### Misc

 * `readData()` function that uses `file=Sys.glob("*pat1/*.csv")` and option `type` to select input file type

### Statistics

 * Gammon 2017 Shot Group Statistics p25 ex16
 * `polyCub::polyCub()` for integration of other multivariate distribution functions over elliptical domain like in `pmvnEll()`
 * `polyCub::polyCub()` for integration of multivariate normal distribution over polygons like in `pmvnEll()`
 * Zhang & An 2012 CEP estimator - general case and Rice case
 * CEP CIs: parametric, delta method with (parametric) bootstrap calibration
 * Rayleigh order stats estimators from lstange/mcgs

### Sugar

 * `print.*()` methods for human readable formatted output

### Target definitions

 * DSU targets a2, b2, b5 simulated score -> score function
 * BDMP PP target -> add target and create score function
 * WRABF targets

## Long term

 * Add formulas for calculated statistics to the vignette
 * Allow dates be associated with group data to track accuracy and precision performance over time
