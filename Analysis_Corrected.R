#### Corrected CES analysis: Equity in One Health survey ####
## Base R only. Input: equity_master.csv (written by Build_Master.R from the raw Qualtrics exports).
##
## Corrections relative to Analysis_Final.R and Dofile_Equity_project.do
##  1. Choice coding. q = 0 is Programme A and q = 1 is Programme B. The original likelihood
##     used log(pnorm(cesL - cesR)), the probability of choosing A, for q == 1, i.e. each
##     choice was scored against the option not chosen.
##  2. Welfare function. Equation 1 of the manuscript in full,
##     W = (0.5*S^(1-r) + 0.5*V^(1-r))^(1/(1-r)), with an estimated error scale e:
##     P(A) = pnorm((W(A) - W(B)) / e).
##  3. Data. Built from the raw exports via equity_master.csv. 
##  4. Standard errors are clustered by respondent (sandwich estimator).
##  5. Alternative specification (S2 Appendix): Kolm index, with the same corrected likelihood.
##     The 'Atkinson' model of the original code is identical to Equation 1, so it is not estimated separately.

if (!exists("master_file")) master_file <- "equity_master.csv"
M <- read.csv(master_file, stringsAsFactors = FALSE)
M <- M[M$in_analysis == 1, ]

out_dir <- "Final results"
dir.create(out_dir, showWarnings = FALSE)   # creates the folder if it doesn't exist

#### 1. Long file: one row per answered choice ####
## Gains are in the units of the 'net gain of 20 QALYs' wording (later versions showed totals x10).
## Final health = baseline + gain; baselines: standard 59; vulnerable 48 (X), 33 (Y), 23 (Z).
gain_B_S <- c(22, 19, 16, 13, 7, 4, 1); gain_B_V <- c(2, 4, 6, 8, 12, 14, 16)
base_S <- 59; base_V <- c(X = 48, Y = 33, Z = 23)
L <- do.call(rbind, lapply(c("X", "Y", "Z"), function(s) do.call(rbind, lapply(1:7, function(k) {
  ch <- M[[sprintf("choice_%s%d", s, k)]]; ok <- !is.na(ch) & ch != ""
  data.frame(id = M$resp_id[ok], scenario = s, question = k, q = as.integer(ch[ok] == "B"),
             a1 = 10, v1 = 10, a2 = gain_B_S[k], v2 = gain_B_V[k])
}))))
L$a1t <- base_S + L$a1; L$v1t <- unname(base_V[L$scenario]) + L$v1
L$a2t <- base_S + L$a2; L$v2t <- unname(base_V[L$scenario]) + L$v2
L$HaveA <- floor((L$a1t + L$v1t) / 2 + 0.5); L$HaveB <- floor((L$a2t + L$v2t) / 2 + 0.5)   # used by Kolm / Atkinson
blank <- function(x) ifelse(is.na(x) | x == "", NA, x)
cov <- data.frame(id = M$resp_id, survey = M$survey,
                  gender = ifelse(is.na(blank(M$gender)), "Not given", M$gender), female = M$female,
                  age = M$age_code, own_health = M$own_health, exp = M$experience_years,
                  q1_agree = M$q1_agree, q2_unaware = M$q2_unaware,
                  pref3 = factor(blank(M$q1_3option), levels = c("Maximise efficiency",
                          "Trade some efficiency for equality", "Maximise equality")), stringsAsFactors = FALSE)
L <- merge(L, cov, by = "id"); L <- L[order(L$id, L$scenario, L$question), ]; rownames(L) <- NULL
L$scenY <- as.integer(L$scenario == "Y"); L$scenZ <- as.integer(L$scenario == "Z")
P <- L[!duplicated(L$id), ]
cat("Respondents:", nrow(P), "  Choices:", nrow(L), "\n")

#### 2. Descriptives ####
cat("\nGender:\n"); print(table(P$gender))
cat("\nQ1 Likert (5 = strongly agree), n =", sum(!is.na(P$q1_agree)), "\n"); print(table(P$q1_agree))
cat("\nQ1 three-option version, n =", sum(!is.na(P$pref3)), "\n"); print(table(P$pref3))
cat("\nQ2 'was not aware' (5 = strongly agree), n =", sum(!is.na(P$q2_unaware)), "\n"); print(table(P$q2_unaware))
L$more_equal_is_B <- as.integer(abs(L$a2t - L$v2t) < abs(L$a1t - L$v1t))
L$chose_more_equal <- as.integer(L$q == L$more_equal_is_B)
cat("\n% choosing the more equal (and lower-total) option, by question and scenario:\n")
print(round(100 * tapply(L$chose_more_equal, list(question = L$question, scenario = L$scenario), mean)))

#### 3. Model ####
logW <- function(a, v, r) {                          # log of CES welfare, Equation 1
  rho <- 1 - r; la <- log(a); lv <- log(v)
  m <- pmax(rho * la, rho * lv)
  out <- (m + log(0.5 * exp(rho * la - m) + 0.5 * exp(rho * lv - m))) / rho
  small <- abs(rho) < 1e-8
  out[small] <- (0.5 * (la + lv))[small]             # r = 1: geometric mean
  out
}
obs_ll <- function(theta, d, X) {                    # theta = (coefficients on r, log e)
  k <- ncol(X)
  r <- as.vector(X %*% theta[1:k]); e <- exp(theta[k + 1])
  z <- (exp(logW(d$a1t, d$v1t, r)) - exp(logW(d$a2t, d$v2t, r))) / e
  ifelse(d$q == 0, pnorm(z, log.p = TRUE), pnorm(-z, log.p = TRUE))   # q = 0: A chosen; q = 1: B chosen
}
num_grad_obs <- function(theta, d, X, h = 1e-5, ll = obs_ll) {    # per-observation scores
  sapply(seq_along(theta), function(i) { dt <- replace(0 * theta, i, h)
    (ll(theta + dt, d, X) - ll(theta - dt, d, X)) / (2 * h) })
}
num_hess <- function(f, theta, h = 1e-4) {
  k <- length(theta); H <- matrix(0, k, k)
  for (i in 1:k) for (j in 1:k) {
    ei <- replace(0 * theta, i, h); ej <- replace(0 * theta, j, h)
    H[i, j] <- (f(theta + ei + ej) - f(theta + ei - ej) - f(theta - ei + ej) + f(theta - ei - ej)) / (4 * h^2)
  }
  H
}
fit_ces <- function(d, X, starts, ll = obs_ll) {
  best <- NULL
  for (s in starts) {
    o <- try(optim(s, function(t) -sum(ll(t, d, X)), method = "BFGS",
                   control = list(maxit = 10000, reltol = 1e-14)), silent = TRUE)
    if (!inherits(o, "try-error") && is.finite(o$value) && (is.null(best) || o$value < best$value)) best <- o
  }
  th <- best$par
  H <- num_hess(function(t) sum(ll(t, d, X)), th)
  Hinv <- solve(-H)
  S <- rowsum(num_grad_obs(th, d, X, ll = ll), d$id); nc <- nrow(S)
  V <- Hinv %*% crossprod(S) %*% Hinv * nc / (nc - 1)          # clustered by respondent
  se <- sqrt(diag(V)); k <- ncol(X)
  data.frame(term = c(colnames(X), "error scale e"),
             estimate = c(th[1:k], exp(th[k + 1])),
             se_clustered = c(se[1:k], exp(th[k + 1]) * se[k + 1]),
             p = c(2 * pnorm(-abs(th[1:k] / se[1:k])), NA),
             n_resp = nc, n_choices = nrow(d), logL = -best$value)
}
profile_r <- function(d, grid, ll = obs_ll) {         # profile log-likelihood for a single parameter
  X1 <- matrix(1, nrow(d), 1)
  sapply(grid, function(r) -optimize(function(le) -sum(ll(c(r, le), d, X1)), c(-3, 5))$objective)
}

#### 4. Inequity aversion: pooled and by scenario ####
starts1 <- list(c(0.5, 0), c(2, 1), c(5, 1.5), c(15, 2))
est <- do.call(rbind, lapply(c("Pooled", "X", "Y", "Z"), function(s) {
  d <- if (s == "Pooled") L else L[L$scenario == s, ]
  f <- fit_ces(d, matrix(1, nrow(d), 1, dimnames = list(NULL, "r")), starts1)
  cbind(sample = s, f)
}))
grid <- c(seq(0, 5, 0.25), 6:60)
pl <- profile_r(L, grid); inside <- grid[pl >= max(pl) - qchisq(0.95, 1) / 2]
cat("\nInequity aversion r (and error scale e):\n")
print(est[, c("sample", "term", "estimate", "se_clustered", "n_resp", "n_choices", "logL")], digits = 3, row.names = FALSE)
cat(sprintf("Pooled r: 95%% profile-likelihood interval %.2f to %.2f%s\n", min(inside), max(inside),
            if (max(inside) == max(grid)) " (open above)" else ""))
cat("Elasticity of substitution, sigma = 1/r (pooled):", round(1 / est$estimate[1], 3), "\n")

#### 5. Covariates of inequity aversion (replaces Table 2) ####
## r_i = X_i %*% gamma, respondents with complete covariates. Age, own health and experience
## are centred on their sample means, so the constant is r for a male (or other) respondent of
## average age, health and experience in Scenario X.
## Q1 and Q2 are not included: they were not asked in WOHC.Final / Pilot, and adding them
## gave unstable estimates. Section 6 compares stated and revealed preferences instead.
vars <- c("age", "female", "own_health", "exp", "scenY", "scenZ")
d <- L[complete.cases(L[, vars]), ]
mu <- sapply(c("age", "own_health", "exp"), function(v) mean(d[[v]]))    # means used for centring (also in section 7)
for (v in names(mu)) d[[v]] <- d[[v]] - mu[[v]]
X <- cbind(constant = 1, as.matrix(d[, vars]))
tab2 <- fit_ces(d, X, list(c(est$estimate[1], rep(0, length(vars)), log(est$estimate[2])),
                           c(5, rep(0, length(vars)), 1), c(2, rep(0, length(vars)), 1)))
cat("\nCovariates of r (clustered SEs):\n")
print(tab2[, c("term", "estimate", "se_clustered", "p", "n_resp", "n_choices", "logL")], digits = 3, row.names = FALSE)

#### 6. Stated versus revealed preferences ####
## Share of choices going to the more equal option, by stated preference, in each question format.
## (Fitting r separately within these small groups gives unstable estimates, so shares are reported.)
L$stated <- with(L, ifelse(!is.na(q1_agree),
  c("1" = "Likert: disagree", "2" = "Likert: disagree", "3" = "Likert: neither",
    "4" = "Likert: somewhat agree", "5" = "Likert: strongly agree")[as.character(q1_agree)],
  paste("3-option:", as.character(pref3))))
grp <- do.call(rbind, lapply(split(L, L$stated), function(dg)
  data.frame(group = dg$stated[1], n_resp = length(unique(dg$id)),
             pct_more_equal = round(100 * mean(dg$chose_more_equal)))))
cat("\n% of choices going to the more equal option, by stated preference:\n")
print(grp, row.names = FALSE)
resp <- aggregate(chose_more_equal ~ id, data = L, FUN = mean)
resp$q1_agree <- P$q1_agree[match(resp$id, P$id)]
rl <- resp[!is.na(resp$q1_agree), ]
ct <- suppressWarnings(cor.test(rl$q1_agree, rl$chose_more_equal, method = "spearman"))
cat(sprintf("Likert agreement vs each respondent's share of more-equal choices: Spearman rho = %.2f, p = %.3g, n = %d\n",
            ct$estimate, ct$p.value, nrow(rl)))

write.csv(est,  file.path(out_dir, "ces_estimates_corrected.csv"), row.names = FALSE)
write.csv(tab2, file.path(out_dir, "table2_corrected.csv"),        row.names = FALSE)
write.csv(grp,  file.path(out_dir, "stated_vs_revealed.csv"),      row.names = FALSE)

#### 6b. Alternative specification: Kolm index (S2 Appendix) ####
## Equally distributed equivalent health, EDE = Hbar - (1/alpha) * log(0.5*exp(alpha*(Hbar - S)) + 0.5*exp(alpha*(Hbar - V))).
## Hbar cancels, so EDE = -(1/alpha) * log(0.5*exp(-alpha*S) + 0.5*exp(-alpha*V)); alpha > 0 = aversion to absolute
## inequality, alpha -> 0 = utilitarian (mean), alpha -> infinity = maximin. Same corrected likelihood as the CES model.
kolm_W <- function(a, v, al) {
  m <- pmax(-al * a, -al * v)
  out <- -(m + log(0.5 * exp(-al * a - m) + 0.5 * exp(-al * v - m))) / al
  small <- abs(al) < 1e-10
  out[small] <- ((a + v) / 2)[small]
  out
}
obs_ll_kolm <- function(theta, d, X) {               # theta = (alpha, log e)
  al <- as.vector(X %*% theta[1:ncol(X)]); e <- exp(theta[ncol(X) + 1])
  z <- (kolm_W(d$a1t, d$v1t, al) - kolm_W(d$a2t, d$v2t, al)) / e
  ifelse(d$q == 0, pnorm(z, log.p = TRUE), pnorm(-z, log.p = TRUE))   # q = 0: A chosen; q = 1: B chosen
}
starts_k <- list(c(0.05, 1), c(0.2, 1.5), c(0.5, 1), c(1, 0.5))
kolm_est <- do.call(rbind, lapply(c("Pooled", "X", "Y", "Z"), function(s) {
  d <- if (s == "Pooled") L else L[L$scenario == s, ]
  f <- fit_ces(d, matrix(1, nrow(d), 1, dimnames = list(NULL, "alpha")), starts_k, ll = obs_ll_kolm)
  cbind(sample = s, f)
}))
grid_k <- c(seq(0.01, 0.5, 0.01), seq(0.55, 3, 0.05))
pl_k <- profile_r(L, grid_k, ll = obs_ll_kolm); inside_k <- grid_k[pl_k >= max(pl_k) - qchisq(0.95, 1) / 2]
cat("\nKolm inequity aversion alpha (and error scale e):\n")
print(kolm_est[, c("sample", "term", "estimate", "se_clustered", "n_resp", "n_choices", "logL")], digits = 3, row.names = FALSE)
cat(sprintf("Pooled alpha: 95%% profile-likelihood interval %.2f to %.2f%s\n", min(inside_k), max(inside_k),
            if (max(inside_k) == max(grid_k)) " (open above)" else ""))
write.csv(kolm_est, file.path(out_dir, "kolm_estimates_corrected.csv"), row.names = FALSE)

#### 7. Analysis-ready long file (e.g. for Stata) ####
## One row per answered choice. id = resp_id in equity_master.csv.
## Centred covariates use the section 5 means.
out <- data.frame(id = L$id, survey = L$survey, scenario = L$scenario, question = L$question,
  q = L$q, a1t = L$a1t, v1t = L$v1t, a2t = L$a2t, v2t = L$v2t,
  a1 = L$a1, v1 = L$v1, a2 = L$a2, v2 = L$v2, HaveA = L$HaveA, HaveB = L$HaveB,
  chose_more_equal = L$chose_more_equal, scenY = L$scenY, scenZ = L$scenZ,
  female = L$female, gender = L$gender, age = L$age, own_health = L$own_health, experience = L$exp,
  age_c = L$age - mu[["age"]], own_health_c = L$own_health - mu[["own_health"]], experience_c = L$exp - mu[["exp"]],
  q1_agree = L$q1_agree, q2_unaware = L$q2_unaware, pref3 = as.character(L$pref3), stated = L$stated)
write.csv(out, file.path(out_dir, "long_data_equity_corrected.csv"), row.names = FALSE, na = "")
cat("\nWrote long_data_equity_corrected.csv:", nrow(out), "rows,", length(unique(out$id)), "respondents\n")
