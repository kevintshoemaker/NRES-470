# Draws two figures used on exponential_growth.Rmd and PVA1_421.Rmd.
# Run from the repo root.

# Positive feedback loop: births and population size -----------------

png("figures/feedback_loop_births.png", width = 1320, height = 600, res = 180)
par(mar = rep(0, 4))
plot(NA, xlim = c(0, 11), ylim = c(0, 5), axes = FALSE, ann = FALSE)
rect(3.6, c(0.4, 3.8), 7.4, c(1.2, 4.6))
text(5.5, c(0.8, 4.2), c("Population (N)", "Births"), cex = 1.2)
angle <- seq(0, pi, length.out = 60)
lines(3.6 - 2 * sin(angle), 2.5 + 1.7 * cos(angle), lwd = 2)
lines(7.4 + 2 * sin(angle), 2.5 - 1.7 * cos(angle), lwd = 2)
arrows(3.4, 0.82, 3.6, 0.8, lwd = 2, length = 0.12)
arrows(7.6, 4.18, 7.4, 4.2, lwd = 2, length = 0.12)
text(c(2.1, 8.9), 2.5, "+", cex = 2.2)
dev.off()

# Human population: year each billion was reached --------------------
# UN estimates (World Population Prospects 2022), as listed at
# https://en.wikipedia.org/wiki/World_population_milestones

year <- c(1804, 1927, 1960, 1974, 1987, 1999, 2011, 2022)
billions <- 1:8

png("figures/human_population_milestones.png", width = 1200, height = 860, res = 180)
par(mar = c(4, 4, 1, 1))
plot(year, billions, type = "b", pch = 16, col = "firebrick", las = 1,
     xlim = c(1800, 2025), ylim = c(0, 8),
     xlab = "Year", ylab = "People (billions)")
dev.off()
