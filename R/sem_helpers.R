# Reusable helpers for reporting a lavaan measurement model.
# source("R/sem_helpers.R") and pass a fitted lavaan CFA object.

library(lavaan)
library(semTools)

# Fit indices with the usual cut-offs (Hu & Bentler, 1999).
fit_table <- function(fit) {
  robust <- any(lavInspect(fit, "options")$test != "standard")
  idx <- if (robust) c("chisq.scaled", "df", "pvalue.scaled", "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
         else c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "srmr")
  v <- fitMeasures(fit, idx)
  data.frame(
    Index = c("Chi-square", "df", "p", "CFI", "TLI", "RMSEA", "SRMR"),
    Value = round(unname(v), 3),
    `Good fit` = c("", "", "> .05 (rarely met with large n)", ">= .95", ">= .95", "<= .06", "<= .08"),
    check.names = FALSE
  )
}

# Standardised loadings, with items below `cut` flagged.
loading_table <- function(fit, cut = 0.5) {
  s <- standardizedSolution(fit)
  s <- s[s$op == "=~", c("lhs", "rhs", "est.std", "pvalue")]
  names(s) <- c("Construct", "Item", "Loading", "p")
  s$Loading <- round(s$Loading, 3)
  s$p <- ifelse(s$p < .001, "< .001", sprintf("%.3f", s$p))
  s$Flag <- ifelse(s$Loading < cut, "below cut-off", "")
  s
}

# Cronbach's alpha, composite reliability (omega) and AVE per construct.
reliability_table <- function(fit, data) {
  pt <- parTable(fit)
  items <- split(pt$rhs[pt$op == "=~"], factor(pt$lhs[pt$op == "=~"], unique(pt$lhs[pt$op == "=~"])))
  alpha <- sapply(items, function(i) psych::alpha(data[, i], warnings = FALSE)$total$raw_alpha)
  cr <- unlist(compRelSEM(fit))
  ave <- AVE(fit)
  out <- data.frame(Construct = names(items), Items = lengths(items),
                    Alpha = alpha[names(items)], CR = cr[names(items)], AVE = ave[names(items)])
  out[, 3:5] <- round(out[, 3:5], 3)
  out$`Meets cut-offs` <- ifelse(out$Alpha >= .70 & out$CR >= .70 & out$AVE >= .50, "yes", "no")
  rownames(out) <- NULL
  out
}

# Fornell-Larcker: sqrt(AVE) on the diagonal, latent correlations below.
fornell_larcker <- function(fit) {
  r <- lavInspect(fit, "cor.lv")
  diag(r) <- sqrt(AVE(fit)[rownames(r)])
  r[upper.tri(r)] <- NA
  round(r, 3)
}

# Heterotrait-monotrait ratio (Henseler et al., 2015); values < .85 support discriminant validity.
htmt_table <- function(fit, data) {
  pt <- parTable(fit)
  items <- split(pt$rhs[pt$op == "=~"], factor(pt$lhs[pt$op == "=~"], unique(pt$lhs[pt$op == "=~"])))
  syntax <- paste(names(items), "=~", sapply(items, paste, collapse = " + "), collapse = "\n")
  h <- htmt(syntax, data = data)
  h[upper.tri(h, diag = TRUE)] <- NA
  round(h, 3)
}

# Compare nested invariance models: configural -> metric -> scalar.
invariance_table <- function(fits) {
  m <- t(sapply(fits, fitMeasures, c("cfi", "rmsea", "srmr")))
  out <- data.frame(Model = names(fits), round(m, 3), row.names = NULL)
  out$dCFI <- c(NA, round(diff(out$cfi), 3))
  out$dRMSEA <- c(NA, round(diff(out$rmsea), 3))
  out$Holds <- c("", ifelse(abs(out$dCFI[-1]) <= .01 & out$dRMSEA[-1] <= .015, "yes", "no"))
  out
}

# "p < .001" or "p = .023" in APA style.
apa_p <- function(p) ifelse(p < .001, "p < .001", paste0("p = ", sub("^0", "", sprintf("%.3f", p))))
