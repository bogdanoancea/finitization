# Writes exprs.csv: the symbolic finitized pmf at n - 1 and the MFPS upper bound, for every family
# and n = 1, ..., 10. Input of mfps_root_uniqueness.py.
suppressMessages(library(finitization))
out <- list()
g <- function(fam, n, par, s, mfps) data.frame(fam=fam, n=n, par=par, expr=s, mfps=mfps)
for (n in 1:10) {
  out[[length(out)+1]] <- g("pois", n, NA, {capture.output(s <- printFinitizedPoissonDensity(n=n, val=n-1)); s}, getPoissonMFPS(n)[2])
  out[[length(out)+1]] <- g("log", n, NA, {capture.output(s <- printFinitizedLogarithmicDensity(n=n, val=n-1)); s}, getLogarithmicMFPS(n)[2])
  for (N in c(10, 25)) out[[length(out)+1]] <- g("binom", n, N, {capture.output(s <- printFinitizedBinomialDensity(n=n, N=N, val=n-1)); s}, getBinomialMFPS(n, N)[2])
  for (k in c(1, 2, 5)) out[[length(out)+1]] <- g("negbinom", n, k, {capture.output(s <- printFinitizedNegativeBinomialDensity(n=n, k=k, val=n-1)); s}, getNegativeBinomialMFPS(n, k)[2])
}
d <- do.call(rbind, out)
write.csv(d, "exprs.csv", row.names=FALSE)
cat(nrow(d), "rows\n")
