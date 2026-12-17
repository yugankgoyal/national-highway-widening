source("code/functions.R")
suppressPackageStartupMessages(library(jsonlite))

T <- file.path(OUT, "tables"); dir.create(T, showWarnings = FALSE)
R <- fread(file.path(OUT, "cs.csv")); setkey(R, id)
P <- fread(file.path(OUT, "placebo.csv"))
N <- fread(file.path(OUT, "estimators.csv"))
LC <- fread(file.path(OUT, "lasso_cs.csv")); setkey(LC, id)
LS <- fread(file.path(OUT, "lasso_selected.csv"))
DG <- c(lights = 3, buildings = 4, ndvi = 4)

f <- function(x, d) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))
st <- function(b, s) { p <- 2 * pnorm(-abs(b / s)); ifelse(is.na(p), "", ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", "")))) }
est <- function(b, s, d) paste0(f(b, d), st(b, s))
se <- function(s, d) paste0("(", f(s, d), ")")
n0 <- function(x) formatC(x, big.mark = ",", format = "d")
mb <- function(a, b) ifelse(is.na(a), "---", paste(f(a, 2), "/", f(b, 2)))
out <- function(x, name) fwrite(x, file.path(T, paste0(name, ".csv")))

E <- as.data.table(fromJSON(file.path(DATA, "episodes.geojson"))$features$properties)
E[, `:=`(start = as.IDate(construction_start), done = as.IDate(completion))][, sy := year(start)]
E <- E[sy >= 2012]
E[, dur := as.numeric(done - start) / 365.25]
g <- list(All = E, Completed = E[status == "completed"], Ongoing = E[status == "ongoing"])
du <- g$Completed[!is.na(dur)]$dur
w <- E[, .N, by = finished_width]; wn <- function(k) { x <- w[finished_width == k]$N; if (length(x)) x else 0 }
t1a <- data.table(row = c("Episodes", "Length upgraded, km (median)", "Total length upgraded, km", "Lane-km delivered"),
  All = c(nrow(g$All), f(median(g$All$counted_km), 1), n0(round(sum(g$All$counted_km))), n0(round(sum(g$All$counted_lane_km)))),
  Completed = c(nrow(g$Completed), f(median(g$Completed$counted_km), 1), n0(round(sum(g$Completed$counted_km))), n0(round(sum(g$Completed$counted_lane_km)))),
  Ongoing = c(nrow(g$Ongoing), f(median(g$Ongoing$counted_km), 1), n0(round(sum(g$Ongoing$counted_km))), n0(round(sum(g$Ongoing$counted_lane_km)))))
t1a <- rbind(t1a, data.table(row = c("Construction duration, years: median", "interquartile range", "Finished width: 2 / 4 / 6 lanes", "Construction start: 2012-15 / 2016-19 / 2020-23 / 2024-26"),
  All = c("", "", paste(wn("2L"), wn("4L"), wn("6L"), sep = " / "), paste(sum(E$sy <= 2015), sum(E$sy %between% c(2016, 2019)), sum(E$sy %between% c(2020, 2023)), sum(E$sy >= 2024), sep = " / ")),
  Completed = c(f(median(du), 2), sprintf("[%s, %s]", f(quantile(du, .25), 2), f(quantile(du, .75), 2)), "", ""), Ongoing = ""))
out(t1a, "table1_panelA")

U <- S[in25 == TRUE][, g := fifelse(is.na(g_start), 0, g_start)]
U <- U[g == 0 | (n_ep10 == 1 & ep_widen == 1)][!(g > 0 & g <= 2012)][g > 2026, g := 0]
cs0 <- U[g == 0, .N, by = state]; U <- U[state %in% cs0[N >= 30]$state][!is.na(log_tri) & !is.na(elev_km)]
U[, grp := fifelse(g == 0, "none", fifelse(typ10 == 2, "comp", fifelse(typ10 == 1, "ong", "other")))]
n_other <- sum(U$grp == "other"); U <- U[grp != "other"]
yl <- Y$lights[year %in% 2012:2013, .(light = mean(y)), by = unit]
U <- merge(U, yl, by = "unit", all.x = TRUE)
U <- merge(U, Y$buildings[year == 2016, .(unit, bldg = expm1(y))], by = "unit", all.x = TRUE)
U <- merge(U, Y$ndvi[year == 2012, .(unit, ndvi = y)], by = "unit", all.x = TRUE)
U[, `:=`(rugg = expm1(log_tri), elev = elev_km * 1000, near1 = 100 * (near_dist < 1))]
vars <- list(c("Population, 2011", "pop11", 0, 1), c("Nighttime light, 2012-13", "light", 3, 0), c("Building structures, 2016", "bldg", 0, 1),
             c("NDVI, 2012", "ndvi", 3, 0), c("Households with electricity, 2011 (%)", "elec11", 1, 0), c("Terrain ruggedness index", "rugg", 2, 0),
             c("Elevation (m)", "elev", 0, 0), c("Road distance to nearest episode (km)", "dmin", 2, 0), c("Boundary within 1 km of an upgraded road (%)", "near1", 1, 0))
t1b <- rbindlist(lapply(vars, function(v) { k <- c("comp", "ong", "none"); dd <- as.integer(v[3])
  r <- data.table(row = v[1], Completed = f(U[grp == "comp", mean(get(v[2]), na.rm = TRUE)], dd), Ongoing = f(U[grp == "ong", mean(get(v[2]), na.rm = TRUE)], dd), None = f(U[grp == "none", mean(get(v[2]), na.rm = TRUE)], dd))
  if (v[2] != "near1") r <- rbind(r, data.table(row = "sd", Completed = f(U[grp == "comp", sd(get(v[2]), na.rm = TRUE)], dd), Ongoing = f(U[grp == "ong", sd(get(v[2]), na.rm = TRUE)], dd), None = f(U[grp == "none", sd(get(v[2]), na.rm = TRUE)], dd)))
  if (v[4] == "1") r <- rbind(r, data.table(row = "median", Completed = f(U[grp == "comp", median(get(v[2]), na.rm = TRUE)], dd), Ongoing = f(U[grp == "ong", median(get(v[2]), na.rm = TRUE)], dd), None = f(U[grp == "none", median(get(v[2]), na.rm = TRUE)], dd)))
  r }))
t1b <- rbind(t1b, data.table(row = "Settlements", Completed = n0(sum(U$grp == "comp")), Ongoing = n0(sum(U$grp == "ong")), None = n0(sum(U$grp == "none"))),
             data.table(row = "Undated completed (excluded)", Completed = n0(n_other), Ongoing = "", None = ""),
             data.table(row = "Districts / states", Completed = paste(uniqueN(U$district), "/", uniqueN(U$state)), Ongoing = "", None = ""))
out(t1b, "table1_panelB")

t2 <- rbindlist(lapply(OC, function(oc) { r <- R[paste0("main_", oc)]; d <- DG[[oc]]
  data.table(outcome = oc, overall = est(r$att, r$se_boot, d), overall_se = se(r$se_boot, d), construction = est(r$construction, r$construction_se, d),
             construction_se = se(r$construction_se, d), after = est(r$after, r$after_se, d), after_se = se(r$after_se, d), treated = n0(r$treated_used),
             baseline = f(r$baseline, if (oc == "lights") 3 else 4), mde = f(2.8 * r$se_boot, d), pretest_p = f(r$pre_p_fix, 2),
             honestdid = if (oc == "lights") mb(r$mbar_cons, r$mbar_after) else "---") }))
out(t2, "table2")

pl <- function(k, b, s) { x <- P[sub("^draw[0-9]+_", "", id) == k]; t <- x$att / x$se_boot
  list(med = median(x$att), sd = sd(x$att), sig = mean(abs(t) > 1.96), pt = (1 + sum(abs(t) >= abs(b / s))) / (nrow(x) + 1),
       pb = (1 + sum(abs(x$att) >= abs(b))) / (nrow(x) + 1), n = nrow(x), treated = median(x$treated)) }
c3 <- c("lt1_lights", "r12_lights", "ge1_lights", "ge2_lights", "ge5_lights", "far1km_lights")
t3 <- rbindlist(lapply(c3, function(i) { r <- R[i]
  p <- if (i %in% c("lt1_lights", "ge2_lights")) pl(sub("_lights", "", i), r$att, r$se_boot) else list(med = NA, pt = NA)
  data.table(column = i, overall = est(r$att, r$se_boot, 3), overall_se = se(r$se_boot, 3), construction = est(r$construction, r$construction_se, 3),
             construction_se = se(r$construction_se, 3), after = est(r$after, r$after_se, 3), after_se = se(r$after_se, 3),
             pct_baseline = sprintf("%.0f%%", 100 * r$att / r$baseline), baseline = f(r$baseline, 3), treated = n0(r$treated_used),
             pretest_p = f(r$pre_p, 2), honestdid = mb(r$mbar_cons, r$mbar_after),
             placebo_median = ifelse(is.na(p$med), "---", f(p$med, 3)), placebo_p = ifelse(is.na(p$pt), "---", f(p$pt, 3))) }))
out(t3, "table3")

t4 <- rbindlist(lapply(c("main", "ongoing"), function(k) rbindlist(lapply(OC, function(oc) { r <- R[paste0(k, "_", oc)]; d <- DG[[oc]]
  data.table(row = k, outcome = oc, effect = est(r$att, r$se_boot, d), se = se(r$se_boot, d), treated = n0(r$treated_used),
             pretest_p = f(if (k == "main") r$pre_p_fix else r$pre_p, 2)) }))))
out(t4, "table4")

t5 <- rbindlist(lapply(c(paste0("band", c("0_5", "5_10", "10_25", "25_50")), sprintf("ring%02d", 1:12)), function(k) rbindlist(lapply(OC, function(oc) {
  r <- R[paste0(k, "_", oc)]; d <- DG[[oc]]
  data.table(row = k, outcome = oc, effect = est(r$att, r$se_boot, d), se = se(r$se_boot, d), treated = n0(r$treated_used), pretest_p = f(r$pre_p, 2)) }))))
out(t5, "table5")

t6 <- rbindlist(lapply(OC, function(oc) { r <- R[paste0("main_", oc)]; d <- DG[[oc]]; p <- pl(oc, r$att, r$se_boot)
  data.table(outcome = oc, real = est(r$att, r$se_boot, d), real_se = se(r$se_boot, d), placebo_median = f(p$med, d), placebo_sd = f(p$sd, d),
             share_sig5 = f(p$sig, 2), perm_p_t = f(p$pt, 3), perm_p_est = f(p$pb, 3), draws = p$n, placebo_treated = n0(round(p$treated))) }))
out(t6, "table6")

fb <- rbindlist(lapply(OC, function(oc) {
  y0 <- WIN[[oc]][1]; y1 <- WIN[[oc]][2]
  u <- S[in25 == TRUE][, g := fifelse(is.na(g_start), 0, g_start)][g == 0 | (n_ep10 == 1 & ep_widen == 1)][!(g > 0 & g < y0)][g > y1, g := 0]
  d <- merge(Y[[oc]][!(year %in% DROP[[oc]])], u, by = "unit")
  n <- d[, .N, by = unit]; d <- d[unit %in% n[N == uniqueN(d$year)]$unit]
  sc <- d[, .(ctrl = uniqueN(unit[g == 0])), by = state]; d <- d[!(state %in% sc[ctrl < 30]$state)][!is.na(log_tri) & !is.na(elev_km)]
  u <- unique(d[, .(unit, g, typ10)]); fy <- min(d$year); tr <- u[g > fy]; cp <- u[g == 0]
  data.table(outcome = oc, years = paste(y0, y1, sep = "-"), sample = n0(nrow(tr) + nrow(cp)), treated = n0(nrow(tr)), completed = n0(sum(tr$typ10 == 2)),
             ongoing = n0(sum(tr$typ10 == 1)), undated = n0(sum(tr$typ10 == 3)), comparison = n0(nrow(cp))) }))
fa <- data.table(row = c("Within 25 km by road of an upgrade episode", "with an episode within 10 km by road", "near exactly one episode", "whose construction starts in 2012-2026"),
                 settlements = n0(c(nrow(S[in25 == TRUE]), nrow(S[in25 == TRUE & n_ep10 >= 1]), nrow(S[in25 == TRUE & n_ep10 == 1]),
                                    nrow(S[in25 == TRUE & n_ep10 == 1 & g_start %between% c(2012, 2026)]))))
ea <- data.table(row = c("Final sample of project records", "construction episodes", "episodes starting 2012-2026", "records in them", "completed / ongoing"),
                 value = c(sum(as.data.table(fromJSON(file.path(DATA, "episodes.geojson"))$features$properties)$n_rows), nrow(fromJSON(file.path(DATA, "episodes.geojson"))$features),
                           nrow(E), sum(E$n_rows), paste(nrow(g$Completed), "/", nrow(g$Ongoing))))
out(ea, "tableA1_panelA_final_rows"); out(fa, "tableA1_panelB_frame"); out(fb, "tableA1_panelB_outcomes")

ma <- rbindlist(lapply(OC, function(oc) { u <- unique(sample_cs(oc, "in25 == TRUE", TREAT)$d$unit); x <- X[[oc]][unit %in% u]
  m <- grep("^miss_", names(x), value = TRUE); data.table(outcome = oc, indicator = m, pct_missing = f(100 * sapply(m, function(v) mean(x[[v]])), 1)) }))
out(ma, "tableA2_missing")

ka <- list(c("main", "Main specification"), c("ant1", "Anticipation, 1 year"), c("ant2", "Anticipation, 2 years"), c("elec75", "Electrified >= 75%"),
           c("elec90", "Electrified >= 90%"), c("w4L", "Finished width: 4 lanes"), c("w6L", "Finished width: 6 lanes"),
           c("pcodstart", "Valid-PCOD: construction start"), c("pcod", "Valid-PCOD: PCOD"), c("pcodcomp", "Valid-PCOD: completion"))
t7 <- rbindlist(lapply(ka, function(k) rbindlist(lapply(OC, function(oc) { r <- R[paste0(k[1], "_", oc)]; d <- DG[[oc]]
  data.table(row = k[2], outcome = oc, effect = est(r$att, r$se_boot, d), se = se(r$se_boot, d), pretest_p = f(if (k[1] == "main") r$pre_p_fix else r$pre_p, 2)) }))))
out(t7, "tableA3")

cols <- c(lights = "main_lights", lights_lt1 = "lt1_lights", lights_ge1 = "ge1_lights", buildings = "main_buildings", ndvi = "main_ndvi")
t8 <- rbindlist(lapply(names(cols), function(k) { r <- R[cols[[k]]]; d <- if (k %in% c("buildings", "ndvi")) 4 else 3; z <- N[column == k]; setkey(z, estimator)
  data.table(column = k, cs = est(r$att, r$se_boot, d), cs_se = se(r$se_boot, d), cs_se_episode = se(r$se_episode, d),
             sa_fe = est(z["SA_FE"]$estimate, z["SA_FE"]$se, d), sa_fe_se = se(z["SA_FE"]$se, d), sa_x = est(z["SA_X"]$estimate, z["SA_X"]$se, d), sa_x_se = se(z["SA_X"]$se, d),
             bjs_fe = est(z["BJS_FE"]$estimate, z["BJS_FE"]$se, d), bjs_fe_se = se(z["BJS_FE"]$se, d), bjs_x = est(z["BJS_X"]$estimate, z["BJS_X"]$se, d), bjs_x_se = se(z["BJS_X"]$se, d)) }))
out(t8, "tableA4")

rows <- list(c("lights", "main_lights", "lasso_lights", 3), c("lights_lt1", "lt1_lights", "lasso_lt1_lights", 3), c("lights_ge1", "ge1_lights", "lasso_ge1_lights", 3),
             c("buildings", "main_buildings", "lasso_buildings", 4), c("ndvi", "main_ndvi", "lasso_ndvi", 4))
t9 <- rbindlist(lapply(rows, function(k) { d <- as.integer(k[4]); a <- R[k[2]]; b <- LC[k[3]]; main <- grepl("^main_", k[2])
  rbind(data.table(row = k[1], covariates = "Main set", effect = paste(est(a$att, a$se_boot, d), se(a$se_boot, d)), terms = a$terms,
                   pretest_p = f(if (main) a$pre_p_fix else a$pre_p, 2), not_estimable = paste0(a$cells_na, "/", a$cells), honestdid = mb(a$mbar_cons, a$mbar_after)),
        data.table(row = k[1], covariates = "Lasso, full", effect = paste(est(b$att, b$se_boot, d), se(b$se_boot, d)), terms = b$terms,
                   pretest_p = f(if (main) b$pre_p_fix else b$pre_p, 2), not_estimable = paste0(b$cells_na, "/", b$cells), honestdid = mb(b$mbar_cons, b$mbar_after))) }))
out(t9, "tableA5")

for (oc in OC) {
  s <- LS[outcome == oc][, chosen_by := fifelse(upgrading & trend, "both", fifelse(upgrading, "upgrading", "trend"))]
  out(s[, .(variable = feature, chosen_by)], paste0("tableA", c(lights = 6, buildings = 7, ndvi = 8)[[oc]], "_lasso_", oc))
}
