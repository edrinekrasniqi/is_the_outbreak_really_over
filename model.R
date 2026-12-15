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
