suppressPackageStartupMessages({ library(data.table); library(did); library(HonestDiD) })

DATA <- "data"
OUT <- "output"
dir.create(OUT, showWarnings = FALSE)
OC <- c("lights", "buildings", "ndvi")
WIN <- list(lights = c(2012, 2026), buildings = c(2016, 2023), ndvi = c(2012, 2025))
DROP <- list(buildings = c(2017, 2022))
CAP <- 2.931562
TREAT <- "n_ep10 == 1 & typ10 == 2 & ep_widen == 1"

S <- fread(file.path(DATA, "settlements.csv.gz"))
Y <- list(); X <- list()
for (oc in OC) {
  y <- melt(fread(file.path(DATA, sprintf("outcome_%s.csv.gz", oc))), id.vars = "unit", variable.name = "year", value.name = "y", na.rm = TRUE)
  y[, year := as.integer(sub("y", "", year))]
  Y[[oc]] <- y
  X[[oc]] <- fread(file.path(DATA, sprintf("covariates_%s.csv.gz", oc)))
}

sample_cs <- function(oc, filter, treat = NULL, gcol = "g_start", cg = "notyettreated", ant = 0, gzero = NULL,
                      units = S, xcov = X[[oc]], xconst = TRUE) {
  y0 <- WIN[[oc]][1]; y1 <- WIN[[oc]][2]
  u <- units[eval(parse(text = filter))]
  u[, g := get(gcol)]; u[is.na(g), g := 0]
  if (!is.null(gzero)) u[u[, eval(parse(text = gzero))], g := 0]
  if (!is.null(treat)) u <- u[g == 0 | eval(parse(text = treat))]
  u <- u[!(g > 0 & g < y0)]
  if (cg == "nevertreated") u <- u[!(g > y1)] else u[g > y1, g := 0]
  d <- merge(Y[[oc]], u, by = "unit")
  ny <- y1 - y0 + 1
  if (!is.null(DROP[[oc]])) {
    ky <- setdiff(y0:y1, DROP[[oc]]); d <- d[!(year %in% DROP[[oc]])]
    d[g > 0 & g %in% DROP[[oc]], g := sapply(g, function(v) min(ky[ky > v]))]; ny <- length(ky)
  }
  n <- d[, .N, by = unit]; d <- d[unit %in% n[N == ny]$unit]
  sc <- d[, .(ctrl = uniqueN(unit[g == 0])), by = state]; d <- d[!(state %in% sc[ctrl < 30]$state)]
  d <- d[!is.na(log_tri) & !is.na(elev_km)]
  if (length(setdiff(unique(d$unit), xcov$unit))) stop("units without covariates")
  v <- setdiff(names(xcov), "unit"); d <- merge(d, xcov, by = "unit")
  c0 <- if (cg == "nevertreated") d[g == 0] else d
  vk <- character(0)
  for (z in v) { s <- sd(d[[z]]); if (s > 0 && (!xconst || sd(c0[[z]]) > 0)) { set(d, j = z, value = (d[[z]] - mean(d[[z]])) / s); vk <- c(vk, z) } }
  if (ant > 0) d <- d[!(g > 0 & g - ant <= y0)]
  setorder(d, unit, year)
  list(d = d, x = vk)
}

cse <- function(IF, cl) { IF <- as.matrix(IF); sqrt(colSums(rowsum(IF, cl)^2)) / nrow(IF) }
cV <- function(IF, cl) { IF <- as.matrix(IF); S <- rowsum(IF, cl); crossprod(S) / nrow(IF)^2 }
wald <- function(e, b, V) {
  k <- which(e >= -5 & e <= -2); k <- k[diag(V)[k] > 1e-14]
  pchisq(drop(t(b[k]) %*% solve(V[k, k, drop = FALSE]) %*% b[k]), length(k), lower.tail = FALSE)
}

cs <- function(id, oc, filter, treat = NULL, gcol = "g_start", cg = "notyettreated", ant = 0, gzero = NULL,
               biters = 999, units = S, xcov = X[[oc]], xconst = TRUE, seed = 1) {
  s <- sample_cs(oc, filter, treat, gcol, cg, ant, gzero, units, xcov, xconst)
  d <- s$d
  xf <- as.formula(paste("~", paste(c(sprintf("`%s`", s$x), "factor(state)"), collapse = " + ")))
  set.seed(seed)
  a <- att_gt(yname = "y", tname = "year", idname = "unit", gname = "g", xformla = xf, data = as.data.frame(d),
              control_group = cg, anticipation = ant, base_period = "universal", est_method = "dr",
              clustervars = c("unit", "district"), allow_unbalanced_panel = FALSE, bstrap = TRUE, cband = TRUE,
              biters = biters, print_details = FALSE)
  si <- aggte(a, "simple", na.rm = TRUE)
  es <- aggte(a, "dynamic", na.rm = TRUE)
  dp <- a$DIDparams
  ids <- as.data.frame(dp$time_invariant_data)[[dp$idname]]
  U <- unique(d[, .(unit, district, episode)]); setkey(U, unit)
  cd <- U[J(ids)]$district; ce <- U[J(ids)]$episode
  tl <- sort(unique(d$year))
  base <- vapply(seq_along(a$att), function(i) { b <- max(tl[tl < a$group[i]])
    is.finite(b) && a$t[i] == b && b != a$group[i] - 1 && isTRUE(a$att[i] == 0) }, logical(1))
  a2 <- a; a2$att[base] <- NA
  es2 <- if (any(base)) aggte(a2, "dynamic", na.rm = TRUE) else es
  IFe <- es$inf.function$dynamic.inf.func.e; IF2 <- es2$inf.function$dynamic.inf.func.e
  V <- cV(IFe, cd); V2 <- cV(IF2, cd)
  ug <- d[, .(g = g[1]), by = unit]$g
  pg <- sapply(a$group, function(x) mean(ug == x))
  Hg <- d[g > 0, .(H = median(H10, na.rm = TRUE)), by = g]; H <- Hg$H[match(a$group, Hg$g)]
  ec <- a$t - a$group
  reg <- sapply(c("construction", "after"), function(r) {
    cells <- if (r == "construction") ec >= 0 & !is.na(H) & ec < H else ec >= 0 & !is.na(H) & ec >= H
    w <- pg * cells; w <- w / sum(w); c(sum(w * a$att), cse(as.numeric(a$inffunc %*% w), cd)) })
  tu <- unique(d[g > min(year), unit])
  bl <- if (oc == "lights") d[unit %in% tu & year %in% 2012:2013, mean(y)] else d[unit %in% tu & year == min(year), mean(y)]
  list(row = data.table(id = id, outcome = oc, units = uniqueN(d$unit), treated = uniqueN(d[g > 0]$unit), treated_used = length(tu),
                        baseline = bl, att = si$overall.att, se_boot = si$overall.se,
                        se_district = cse(si$inf.function$simple.att, cd), se_episode = cse(si$inf.function$simple.att, ce),
                        construction = reg[1, 1], construction_se = reg[2, 1], after = reg[1, 2], after_se = reg[2, 2],
                        pre_p = wald(es$egt, es$att.egt, V), pre_p_fix = wald(es2$egt, es2$att.egt, V2),
                        cells = length(a$att), cells_na = sum(is.na(a$att)), terms = length(s$x)),
       es = data.table(id = id, e = es$egt, att = es$att.egt, se = cse(IFe, cd)),
       hd = list(e = es2$egt, beta = es2$att.egt, V = V2))
}

breakdown <- function(h, target) {
  keep <- h$e != -1 & h$e >= -5 & h$e <= 6
  e <- h$e[keep]; b <- h$beta[keep]; V <- h$V[keep, keep, drop = FALSE]
  ep <- e[e >= 0]; l <- if (target == "cons") as.numeric(ep < 5) else as.numeric(ep >= 5)
  if (sum(l) == 0) return(NA_real_)
  l <- l / sum(l); npre <- sum(e < 0); npost <- sum(e >= 0)
  MB <- sort(unique(c(seq(0, 2, 0.05), 0.5, 1))); est <- sum(l * b[e >= 0]); glb <- NA; gub <- NA; gp <- 1000
  for (r in 1:5) {
    open <- FALSE
    rm <- withCallingHandlers(as.data.table(createSensitivityResults_relativeMagnitudes(betahat = b, sigma = V, numPrePeriods = npre,
            numPostPeriods = npost, l_vec = l, Mbarvec = MB, grid.lb = glb, grid.ub = gub, gridPoints = gp)),
            warning = function(w) { if (grepl("CI is open", conditionMessage(w))) { open <<- TRUE; invokeRestart("muffleWarning") } })
    if (!open) break
    G <- 2 * max(abs(c(rm$lb, rm$ub) - est), na.rm = TRUE); glb <- est - G; gub <- est + G; gp <- 2000
  }
  z <- rm[lb <= 0 & ub >= 0]
  if (nrow(z) == 0) Inf else min(z$Mbar)
}

run_specs <- function(sp, file, ...) {
  done <- if (file.exists(file)) readRDS(file) else list()
  for (i in seq_len(nrow(sp))) {
    s <- sp[i]
    if (!is.null(done[[s$id]])) next
    done[[s$id]] <- cs(s$id, s$outcome, s$filter, if (is.na(s$treat)) NULL else s$treat, s$gcol, s$cg, s$ant,
                       if (is.na(s$gzero)) NULL else s$gzero, ...)
    saveRDS(done, file)
  }
  done
}
