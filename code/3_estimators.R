source("code/functions.R")
suppressPackageStartupMessages({ library(fixest); library(didimputation) })

nc <- function(oc, sub = NULL) {
  d <- sample_cs(oc, "in25 == TRUE", TREAT)$d[, .(unit, year, y, g, state, district, poly_dist)]
  if (!is.null(sub)) d <- d[g == 0 | eval(parse(text = sub))]
  x <- X[[oc]]; d <- merge(d, x, by = "unit", all.x = TRUE, sort = FALSE)
  xv <- setdiff(names(x), "unit"); u1 <- unique(d, by = "unit")
  xv <- xv[vapply(xv, function(v) uniqueN(u1[[v]]) >= 2, TRUE)]
  d[, state := as.character(state)]; d[, gsa := fifelse(g == 0, 10000L, as.integer(g))]; d[, fy := factor(year)]
  sl <- paste0("fy[", paste(xv, collapse = ", "), "]")
  out <- list(); sefe <- NA_real_
  for (v in c("FE", "X")) {
    f <- as.formula(if (v == "FE") "y ~ sunab(gsa, year) | unit + state^year" else paste("y ~ sunab(gsa, year) | unit + state^year +", sl))
    m <- feols(f, d, cluster = ~district)
    if (v == "X" && coeftable(summary(m, agg = "ATT"))["ATT", 2] > 100 * sefe) m <- feols(f, d, cluster = ~district, collin.tol = 1e-6)
    ct <- coeftable(summary(m, agg = "ATT")); if (v == "FE") sefe <- ct["ATT", 2]
    out[[paste0("SA_", v)]] <- c(ct["ATT", 1], ct["ATT", 2])
  }
  d[, gb := fifelse(g == 0, NA_integer_, as.integer(g))]; d[, sy := paste(state, year)]
  for (v in c("FE", "X")) {
    f <- as.formula(if (v == "FE") "~ 0 | unit + sy" else paste("~ 0 | unit + sy +", sl))
    b <- did_imputation(d, yname = "y", gname = "gb", tname = "year", idname = "unit", first_stage = f, cluster_var = "district")
    out[[paste0("BJS_", v)]] <- c(b$estimate[1], b$std.error[1])
  }
  data.table(column = paste0(oc, if (is.null(sub)) "" else paste0("_", names(sub))), estimator = names(out),
             estimate = sapply(out, `[`, 1), se = sapply(out, `[`, 2))
}

res <- rbind(nc("lights"), nc("lights", c(lt1 = "poly_dist < 1")), nc("lights", c(ge1 = "poly_dist >= 1")), nc("buildings"), nc("ndvi"))
fwrite(res, file.path(OUT, "estimators.csv"))
