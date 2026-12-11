library(edgeR)

# Compare the unit deviance with the log likelihood at a zero count.
mu <- c(0, 3, 1e-200, 1e-4, 1e6 - 1, 1e6, 1e6 + 1, 2e6, 2e7)
phi <- c(0, 0, 1e-200, 0.1, 1, 1, 1, 1, 0.1)
expected <- -2 * dnbinom(0, size = 1 / phi, mu = mu, log = TRUE)
expected[phi == 0] <- 2 * mu[phi == 0]
observed <- nbinomUnitDeviance(numeric(length(mu)), mu, phi)
stopifnot(isTRUE(all.equal(observed, expected, tolerance = 1e-12)),
          observed[3] == 2 * mu[3])

# Finite inputs can have a product beyond the range of a double.
observed <- nbinomUnitDeviance(0, 1e300, 1e20)
expected <- 2 * (log(1e300) + log(1e20)) / 1e20
stopifnot(abs(observed / expected - 1) < 1e-12)
