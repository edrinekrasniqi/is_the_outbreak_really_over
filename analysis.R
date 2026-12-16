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

# reference case vs when contact is traced
# reference: no tracing. Detection does not depend on who infected you:
# eta_D = 1 - eta_H = 0.5, so every new case is detected with probability 0.5.
# when tracing: contacts of detected cases are found more often (eta_D smaller).
etaD_values <- c(0.5, 0.2, 0.05)
etaD_names  <- c("Reference: no tracing", "Tracing", "Good tracing")

trace <- do.call(rbind, lapply(etaD_values, function(e) {
  s <- run_scenario(10000, n_D = 5, n_H = 5, R_D = 0.1, R_H = 0.6,
                    eta_D = e, eta_H = 0.5)
  data.frame(W = W, p = p_comes_back(s, W), eta_D = factor(e, levels = etaD_values),
             d95 = days_to_95(s))
}))

# one row per line, used for the legend labels
trace_crossings <- unique(trace[, c("eta_D", "d95")])
print(trace_crossings)                       # the numbers for your slides
trace_labels <- paste0(etaD_names, " (eta_D = ", etaD_values, "): ",
                       trace_crossings$d95, " days")

ggplot(trace, aes(W, p, colour = eta_D)) +
  geom_line(linewidth = 1.3) +
  geom_vline(xintercept = 42, linetype = "dashed", colour = "grey40") +
  geom_hline(yintercept = 0.05, linetype = "dotted", colour = "grey40") +
  annotate("text", x = 43, y = 0.95, label = "WHO rule: 42 days", hjust = 0) +
  annotate("text", x = 100, y = 0.09, label = "5% risk", hjust = 1) +
  scale_colour_viridis_d(end = 0.9, labels = trace_labels) +
  scale_y_continuous(labels = scales::percent) +
  coord_cartesian(xlim = c(0, 100)) +
  labs(x = "Days since the last detected case",
       y = "Chance the outbreak comes back",
       colour = "Scenario (days for 95%)",
       title = "Reference vs contact tracing")
ggsave("figures/reference_vs_tracing.png", width = 9, height = 5.5)

# extreme scenario: hidden cases spread more and are rarely found
s_extreme <- run_scenario(10000, n_D = 5, n_H = 5, R_D = 0.1, R_H = 0.9,
                          eta_D = 0.2, eta_H = 0.1)
cat("Extreme scenario (R_H = 0.9, eta_H = 0.1): days to 95% =",
    days_to_95(s_extreme), "\n")

#how much does tracing help for different R_D?

for (rd in c(0, 0.3, 0.6)) {
  ref <- run_scenario(10000, n_D = 5, n_H = 5, R_D = rd, R_H = 0.6, eta_D = 0.5, eta_H = 0.5)
  trc <- run_scenario(10000, n_D = 5, n_H = 5, R_D = rd, R_H = 0.6, eta_D = 0.2, eta_H = 0.5)
  cat("R_D =", rd, " reference:", days_to_95(ref), "days   tracing:", days_to_95(trc), "days\n")
}

#R_D = 0  reference: 42 days   tracing: 43 days
#R_D = 0.3  reference: 46 days   tracing: 42 days
#R_D = 0.6  reference: 51 days   tracing: 42 days