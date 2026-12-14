library(dbreg)
library(fixest)

set.seed(162)
d = expand.grid(firm = 1:30, year = 1:10, rep = 1:3)
n = nrow(d)
d$x = rnorm(n)
d$z = runif(n)
d$w = runif(n, 0.5, 2)
d$exposure = runif(n, 1, 4)
d$y = rpois(n, d$exposure * exp(0.3 * d$x - 0.2 * d$z + sin(d$firm))) / 2
d$y[d$firm == 1] = 0
# Year 11 is a singleton, then firm 31, then year 12.
tail_rows = d[2:4, ]
tail_rows$firm = c(31, 31, 2)
tail_rows$year = c(11, 12, 12)
tail_rows$y = 1
d = rbind(d, tail_rows)
f = y ~ x + z | firm + year

compare = function(m, ref) {
  expect_true(m[["converged"]])
  expect_equal(m[["nobs_orig"]], nobs(ref))
  expect_equal(coef(m), coef(ref), tolerance = 1e-7)
  expect_equal(c(vcov(m)), c(vcov(ref)), tolerance = 1e-6)
}
for (v in list("iid", "hetero", ~firm, ~firm + year)) {
  m = dbpois(f, d, vcov = v, weights = ~w, offset = ~log(exposure), glm.tol = 1e-13)
  ref = fepois(f, d, vcov = v, weights = ~w, offset = ~log(exposure),
               glm.tol = 3e-13, fixef.tol = 1e-10, notes = FALSE)
  compare(m, ref)
  expect_equal(m[["n_perfect_fit"]], 33)
}
compare(dbpois(y ~ x + z, d), fepois(y ~ x + z, d))
keep = dbpois(f, d, fixef.rm = "infinite_coef")
expect_equal(keep[["n_perfect_fit"]], 30)
expect_equal(coef(keep), coef(dbreg(f, data = d, family = "poisson")))
expect_error(dbpois(y ~ x, transform(d, y = -1)), "non-negative")
expect_error(dbpois(f, transform(d, y = 0)), "No observations")
expect_warning(short <- dbpois(f, d, glm.iter = 1), "did not converge")
expect_false(short[["converged"]])

if (requireNamespace("RSQLite", quietly = TRUE)) {
  con = DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "flows", d)
  compare(dbpois(f, conn = con, table = "flows", cluster = ~firm, glm.tol = 1e-13),
          fepois(f, d, vcov = ~firm, glm.tol = 3e-13, notes = FALSE))
  expect_equal(DBI::dbListTables(con), "flows")
  DBI::dbDisconnect(con)
}
