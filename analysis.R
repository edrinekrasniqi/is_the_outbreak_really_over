source("model.R")              # to load the functions from model.R
library(ggplot2)
theme_set(theme_classic(base_size = 14))
set.seed(2026)                 
dir.create("figures", showWarnings = FALSE)

W <- 0:120                     # waiting times to evaluate (days)

# the main figure: how the waiting time depends on eta_H
etaH_values <- c(0.25, 0.5, 0.75, 1)
main <- do.call(rbind, lapply(etaH_values, function(e) {
  s <- run_scenario(10000, n_D = 5, n_H = 5, R_D = 0.1, R_H = 0.6,
                    eta_D = 0.2, eta_H = e)
  data.frame(W = W, p = p_comes_back(s, W), eta_H = factor(e),
             d95 = days_to_95(s))           # also keep days needed for 95%
}))

# smth new: one row per line to build the legend labels
crossings <- unique(main[, c("eta_H", "d95")])
legend_labels <- paste0(etaH_values * 100, "% found: ", crossings$d95, " days")

ggplot(main, aes(W, p, colour = eta_H)) +
  geom_line(linewidth = 1.3) +
  geom_vline(xintercept = 42, linetype = "dashed", colour = "grey40") +
  geom_hline(yintercept = 0.05, linetype = "dotted", colour = "grey40") +
  annotate("text", x = 43, y = 0.95, label = "WHO rule: 42 days", hjust = 0) +
  annotate("text", x = 100, y = 0.09, label = "5% risk", hjust = 1) +
  scale_colour_viridis_d(end = 0.9, labels = legend_labels) +
  scale_y_continuous(labels = scales::percent) +
  coord_cartesian(xlim = c(0, 100)) +
  labs(x = "Days since the last detected case",
       y = "Chance the outbreak comes back",
       colour = "Contacts of hidden cases\nfound (days for 95%)",
       title = "The less we find hidden cases, the longer we must wait")
ggsave("figures/main_figure.png", width = 9, height = 5.5)