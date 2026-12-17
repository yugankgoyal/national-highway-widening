source("code/functions.R")

P <- fread(file.path(DATA, "placebo.csv.gz"))
A <- S[, .(unit, state, district, episode, log_tri, elev_km, H10)]
file <- file.path(OUT, "placebo.rds")
done <- if (file.exists(file)) readRDS(file) else list()
for (k in 1:20) {
  u <- merge(P[draw == k, .(unit, g_start = g, n_ep10, typ10, pdist, ep_widen = 1, in25 = TRUE)], A, by = "unit")
  runs <- list(c("lights", "n_ep10 == 1 & typ10 == 2"), c("buildings", "n_ep10 == 1 & typ10 == 2"), c("ndvi", "n_ep10 == 1 & typ10 == 2"),
               c("lights", "n_ep10 == 1 & typ10 == 2 & pdist >= 0 & pdist < 1", "lt1"), c("lights", "n_ep10 == 1 & typ10 == 2 & pdist >= 2", "ge2"))
  for (r in runs) {
    id <- sprintf("draw%02d_%s", k, if (length(r) == 3) r[3] else r[1])
    if (!is.null(done[[id]])) next
    done[[id]] <- cs(id, r[1], "in25 == TRUE", r[2], biters = 199, units = u)$row
    saveRDS(done, file)
  }
}
fwrite(rbindlist(done), file.path(OUT, "placebo.csv"))
