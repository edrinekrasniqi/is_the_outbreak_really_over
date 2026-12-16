# the number of people that each case infects 
# R = average number infected, k = dispersion
# k = Inf means Poisson (everyone similar); small k means superspreading

draw_offspring <- function(R, k) {
  if (is.infinite(k)) {
    rpois(length(R), R)
  } else {
    rnbinom(length(R), size = k, mu = R)
  }
}

# this funct will simulate one outbreak until it dies out.
# it starts with n_D (detected) and n_H (hidden) cases on day 0.
# it returns the days on which detected cases appear (here hidden cases are never seen).

simulate_outbreak <- function(n_D, n_H, R_D, R_H, eta_D, eta_H, k = Inf,
                              si_mean = 15.3, si_sd = 9.3) {
  # the gamma distribution for the serial interval, from its mean and sd
  shape <- (si_mean / si_sd)^2
  rate  <- si_mean / si_sd^2
  
  # the current generation: when was each case infected and its type
  time <- rep(0, n_D + n_H)
  type <- c(rep("D", n_D), rep("H", n_H))
  detected_days <- time[type == "D"]
  
  while (length(time) > 0) {
    # first question: how many people does each case infect? (R depends on the type)
    R     <- ifelse(type == "D", R_D, R_H)
    n_off <- draw_offspring(R, k)
    n_new <- sum(n_off)
    if (n_new == 0) break        # nobody infected anyone: outbreak is declared over
    
    # now, each new case starts with the time and type of whoever infected it
    parent_time <- rep(time, n_off)
    parent_type <- rep(type, n_off)
    
    # here's where switching types happens: D -> H with prob eta_D (missed by tracing),
    #                 H -> D with prob eta_H (found by chance)
    p_switch <- ifelse(parent_type == "D", eta_D, eta_H)
    switched <- runif(n_new) < p_switch
    new_type <- ifelse(switched, ifelse(parent_type == "D", "H", "D"), parent_type)
    
    # each new case appears one serial interval after its infector
    new_time <- parent_time + rgamma(n_new, shape = shape, rate = rate)
    
    # the detected ones are recorded here, then the new generation becomes the current one
    detected_days <- c(detected_days, new_time[new_type == "D"])
    time <- new_time
    type <- new_type
  }
  sort(detected_days)
}

# fourth step

# the longest gap between two detected cases in one outbreak?
# a "declare over after w(waiting) days" rule is wrong if this gap is longer than w.

longest_silence <- function(detected_days) {
  if (length(detected_days) < 2) return(0)
  max(diff(detected_days))
}

# this runs many outbreaks and returns the longest silence of each one
run_scenario <- function(reps, ...) {
  sapply(1:reps, function(i) longest_silence(simulate_outbreak(...)))
}

# P(outbreak comes back) for each waiting time W
p_comes_back <- function(silences, W) {
  sapply(W, function(w) mean(silences > w))
}

# the shortest waiting time with less than 5% risk of being wrong
days_to_95 <- function(silences, W = 0:400) {
  W[which(p_comes_back(silences, W) < 0.05)[1]]
}

# mean matrix: average number of new cases of each type per case.
# rows = infector (D, H), columns = new case (D, H).
mean_matrix <- function(R_D, R_H, eta_D, eta_H) {
  matrix(c(R_D * (1 - eta_D), R_D * eta_D,
           R_H * eta_H,       R_H * (1 - eta_H)),
         nrow = 2, byrow = TRUE)
}

# largest eigenvalue = R of the whole system (below 1: the outbreak dies out)
eigen_R <- function(R_D, R_H, eta_D, eta_H) {
  max(Re(eigen(mean_matrix(R_D, R_H, eta_D, eta_H))$values))
}



