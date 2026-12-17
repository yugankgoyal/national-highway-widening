source("code/functions.R")

sp <- function(id, outcome, filter = "in25 == TRUE", treat = TREAT, gcol = "g_start", cg = "notyettreated", ant = 0, gzero = NA_character_)
  data.table(id = id, outcome = outcome, filter = filter, treat = treat, gcol = gcol, cg = cg, ant = ant, gzero = gzero)

L <- list()
for (oc in OC) {
  L <- c(L, list(sp(paste0("main_", oc), oc),
    sp(paste0("ongoing_", oc), oc, "in25 == TRUE & n_ep10 == 1 & typ10 %in% c(1, 2) & ep_widen == 1", NA, cg = "nevertreated", gzero = "typ10 == 1"),
    sp(paste0("ant1_", oc), oc, ant = 1), sp(paste0("ant2_", oc), oc, ant = 2),
    sp(paste0("elec75_", oc), oc, "in25 == TRUE & !is.na(elec11) & elec11 >= 75"),
    sp(paste0("elec90_", oc), oc, "in25 == TRUE & !is.na(elec11) & elec11 >= 90"),
    sp(paste0("w4L_", oc), oc, treat = paste(TREAT, '& ep_width == "4L"')),
    sp(paste0("w6L_", oc), oc, treat = paste(TREAT, '& ep_width == "6L"')),
    sp(paste0("pcodstart_", oc), oc, "in25 == TRUE & pcod_ok == 1"),
    sp(paste0("pcod_", oc), oc, "in25 == TRUE & pcod_ok == 1", gcol = "g_pcod"),
    sp(paste0("pcodcomp_", oc), oc, "in25 == TRUE & pcod_ok == 1", gcol = "g_comp")))
  for (b in c("0_5", "5_10", "10_25", "25_50"))
    L <- c(L, list(sp(sprintf("band%s_%s", b, oc), oc, sprintf("band %%in%% c('%s', 'far') & ldmsp01 <= %s", b, CAP), NA, "g_band", "nevertreated")))
  for (k in 1:12)
    L <- c(L, list(sp(sprintf("ring%02d_%s", k, oc), oc, sprintf("((ring == %d & near_comp == 1 & g_near >= 2012) | band == 'far') & ldmsp01 <= %s", k, CAP), NA, "g_near", "nevertreated")))
}
L <- c(L, list(sp("lt1_lights", "lights", treat = paste(TREAT, "& poly_dist < 1")),
  sp("ge1_lights", "lights", treat = paste(TREAT, "& poly_dist >= 1")),
  sp("ge2_lights", "lights", treat = paste(TREAT, "& poly_dist >= 2")),
  sp("ge5_lights", "lights", treat = paste(TREAT, "& poly_dist >= 5")),
  sp("far1km_lights", "lights", "in25 == TRUE & near_dist >= 1")))
for (k in 1:7) L <- c(L, list(sp(sprintf("r%d%d_lights", k, k + 1), "lights", treat = sprintf("%s & poly_dist >= %d & poly_dist < %d", TREAT, k, k + 1))))
SPECS <- rbindlist(L)

R <- run_specs(SPECS, file.path(OUT, "cs.rds"))
res <- rbindlist(lapply(R, `[[`, "row"))
hd_ids <- c("main_lights", "lt1_lights", "r12_lights", "ge1_lights", "ge2_lights", "ge5_lights", "far1km_lights", "main_buildings", "main_ndvi")
res[, `:=`(mbar_cons = NA_real_, mbar_after = NA_real_)]
for (i in hd_ids) res[id == i, `:=`(mbar_cons = breakdown(R[[i]]$hd, "cons"), mbar_after = breakdown(R[[i]]$hd, "ben"))]
fwrite(res, file.path(OUT, "cs.csv"))
fwrite(rbindlist(lapply(R, `[[`, "es")), file.path(OUT, "es.csv"))
