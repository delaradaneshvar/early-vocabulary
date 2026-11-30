# Vocabulary at 18 vs 24 months and spread within age.
suppressMessages({library(quantreg); library(splines); library(jsonlite)})
set.seed(20261130)
dir.create("results", showWarnings = FALSE)
d <- read.csv("data/vocabulary.csv")
B <- 10000
med <- function(x) quantile(x, .5, names = FALSE, type = 7)
p1090 <- function(x) diff(quantile(x, c(.1, .9), names = FALSE, type = 7))
iqr <- function(x) diff(quantile(x, c(.25, .75), names = FALSE, type = 7))
boot2 <- function(a, b, f, k = B) {                # independent groups, within-group resampling
  t(replicate(k, f(sample(a, replace = TRUE), sample(b, replace = TRUE))))
}
summ <- function(a, b) {
  bs <- boot2(a, b, function(x, y) c(med(y) - med(x), p1090(x), p1090(y),
                                     iqr(x), iqr(y), iqr(y) / iqr(x)))
  bs <- matrix(bs, ncol = 6)
  ci <- function(j) unname(quantile(bs[, j], c(.025, .975)))
  list(n18 = length(a), n24 = length(b), med18 = med(a), med24 = med(b),
       diff = med(b) - med(a), diff_ci = ci(1),
       p10_18 = unname(quantile(a, .1)), p90_18 = unname(quantile(a, .9)),
       p10_24 = unname(quantile(b, .1)), p90_24 = unname(quantile(b, .9)),
       range18 = p1090(a), range18_ci = ci(2), range24 = p1090(b), range24_ci = ci(3),
       iqr18 = iqr(a), iqr24 = iqr(b), iqr_ratio = iqr(b) / iqr(a), iqr_ratio_ci = ci(6))
}
g <- function(a) d$production[d$age == a]
primary <- summ(g(18), g(24))
wilson <- function(x, n, z = qnorm(.975)) {
  p <- x / n; c((p + z^2/(2*n) + c(-1,1) * z * sqrt(p*(1-p)/n + z^2/(4*n^2))) / (1 + z^2/n))
}
k <- sum(g(24) < 50); u50 <- list(k = k, n = length(g(24)), share = k / length(g(24)),
                                 ci = wilson(k, length(g(24))))
# Sensitivity
sens <- list(
  marchman = { e <- d[d$source_name == "Marchman (Norming)", ]
               summ(e$production[e$age == 18], e$production[e$age == 24]) },
  window = summ(d$production[d$age %in% 17:19], d$production[d$age %in% 23:25]))
# Quantile regression with age spline plus sex and maternal education
q <- d[!is.na(d$sex) & !is.na(d$mom_ed), ]
q$girl <- as.integer(q$sex == "Female")
q$college <- as.integer(q$mom_ed %in% c("College", "Some Graduate", "Graduate"))
taus <- c(.10, .25, .50, .75, .90)
fit <- rq(production ~ ns(age, 3) + girl + college, tau = taus, data = q)
qr_rows <- lapply(seq_along(taus), function(i) {
  f <- rq(production ~ ns(age, 3) + girl + college, tau = taus[i], data = q)
  s <- summary(f, se = "boot", R = 1000)$coefficients
  z <- qnorm(.975)
  list(tau = taus[i], girl = s["girl", 1], girl_lo = s["girl", 1] - z * s["girl", 2],
       girl_hi = s["girl", 1] + z * s["girl", 2], college = s["college", 1],
       college_lo = s["college", 1] - z * s["college", 2],
       college_hi = s["college", 1] + z * s["college", 2])
})
ages <- seq(16, 30, .1)
pf <- data.frame(age = ages, girl = mean(q$girl), college = mean(q$college))
curves <- do.call(cbind, lapply(taus, function(t)
  predict(rq(production ~ ns(age, 3) + girl + college, tau = t, data = q), pf)))
colnames(curves) <- paste0("q", taus * 100)
write.csv(cbind(pf, curves), "results/quantile_curves.csv", row.names = FALSE)
# Observed summary by age for Table 1
tab <- do.call(rbind, lapply(16:30, function(a) { x <- g(a)
  data.frame(age = a, n = length(x), median = med(x),
             p10 = unname(quantile(x, .1)), p90 = unname(quantile(x, .9)), iqr = iqr(x)) }))
write.csv(tab, "results/table_by_age.csv", row.names = FALSE)
out <- list(n_total = nrow(d), n_age_min = min(d$age), n_age_max = max(d$age),
            n_qr = nrow(q), n_qr_missing = nrow(d) - nrow(q),
            primary = primary, under50 = u50, sensitivity = sens, quantile_regression = qr_rows)
write_json(out, "results/summary.json", auto_unbox = TRUE, digits = 4, pretty = TRUE)
