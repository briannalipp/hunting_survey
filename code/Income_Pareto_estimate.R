# Pareto estimate for an open-ended top income bracket + income recode
# Parker & Fenwick (1983)

# ---- Pareto function ------------------------------------------------------
# L_lower : lower bound of the second-highest bracket (e.g., 150000)
# L_top   : lower bound of the open-ended top bracket (e.g., 200000)
# n_lower : count (or weighted count) in the second-highest bracket
# n_top   : count (or weighted count) in the top bracket
pareto_top_value <- function(L_lower, L_top, n_lower, n_top, fallback_mult = 1.5) {
  alpha <- (log(n_lower + n_top) - log(n_top)) / (log(L_top) - log(L_lower))
  if (alpha <= 1) {
    warning(sprintf("alpha = %.3f <= 1; using %.1f x lower bound instead.",
                    alpha, fallback_mult))
    return(list(alpha = alpha, value = L_top * fallback_mult))
  }
  list(alpha = alpha, value = L_top * alpha / (alpha - 1))
}

# ---- Our Data ---------------------------------------------------------
res <- pareto_top_value(L_lower = 150000, L_top = 200000,
                        n_lower = 89,     n_top = 80)
cat(sprintf("alpha = %.3f\nTop-bracket value = $%s\n",
            res$alpha, format(round(res$value), big.mark = ",")))
