suppressPackageStartupMessages({ library(data.table); library(ggplot2) })

OUT <- "output"; FG <- file.path(OUT, "figures"); dir.create(FG, showWarnings = FALSE)
R <- fread(file.path(OUT, "cs.csv")); setkey(R, id)
E <- fread(file.path(OUT, "es.csv"))
yl <- expression("Night lights (nW/cm"^2*"/sr)")
th <- theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), axis.text = element_text(color = "grey30"),
  legend.position = c(0.02, 0.98), legend.justification = c(0, 1), legend.title = element_blank(), legend.background = element_blank())
save <- function(p, n, w = 6.5, h = 3.6) ggsave(file.path(FG, paste0(n, ".pdf")), p, width = w, height = h, device = "pdf")

c3 <- R[c("lt1_lights", "r12_lights", sprintf("r%d%d_lights", 2:7, 3:8))][, x := seq(0.5, 7.5, 1)]
c3[, `:=`(lo = att - 1.96 * se_boot, hi = att + 1.96 * se_boot)]
save(ggplot(c3, aes(x, att)) + geom_hline(yintercept = 0, linewidth = 0.4) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") +
  geom_line(linewidth = 0.6) + geom_point(size = 1.8) + scale_x_continuous(breaks = 0:8, limits = c(0, 8), expand = c(0.01, 0)) +
  labs(x = "Distance from settlement boundary to its upgraded road (km)", y = yl) + th, "figure3")

e4 <- E[id %in% c("lt1_lights", "ge2_lights") & e >= -6 & e <= 8]
e4[, grp := factor(ifelse(id == "lt1_lights", "Boundary within 1 km of the road", "Boundary 2 km or more from the road"),
                   levels = c("Boundary within 1 km of the road", "Boundary 2 km or more from the road"))]
e4[, `:=`(x = e + ifelse(id == "lt1_lights", -0.12, 0.12), lo = att - 1.96 * se, hi = att + 1.96 * se)]
save(ggplot(e4, aes(x, att, shape = grp, color = grp)) + geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "grey40", linewidth = 0.4) + geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5) +
  geom_point(size = 2) + scale_color_manual(values = c("black", "grey55")) + scale_shape_manual(values = c(16, 15)) +
  scale_x_continuous(breaks = seq(-6, 8, 2)) + labs(x = "Years since construction start", y = yl) + th, "figure4")

tt <- c(lights = "Night lights (nW/cm²/sr)", buildings = "Building structures (log)", ndvi = "Vegetation (NDVI)")
for (k in seq_along(tt)) {
  e <- E[id == paste0("main_", names(tt)[k]) & e >= -6 & e <= 8]
  save(ggplot(e, aes(e, att)) + geom_hline(yintercept = 0) + geom_vline(xintercept = -0.5, linetype = "dashed") +
    geom_errorbar(aes(ymin = att - 1.96 * se, ymax = att + 1.96 * se), width = 0, colour = "grey45") + geom_point(size = 2) +
    scale_x_continuous(breaks = -6:8) + labs(title = tt[[k]], x = "Years since construction start", y = "ATT") +
    theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank()), paste0("figureA", k), 6, 3.6)
}
