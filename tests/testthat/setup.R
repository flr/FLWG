data(ple4, package="FLCore")

set.seed(1)

# ADD lognormal noise to each cell to generate iterations
add_noise <- function(x, sdlog=0.1) {
  x@.Data <- x@.Data * array(rlnorm(length(x), 0, sdlog), dim(x))
  x
}

n <- stock.n(ple4)

# CREATE single age without iterations
ple_single <- n[1]

# CREATE single age with iterations
ple_single_iters <- add_noise(propagate(n[1], 50))

# CREATE three ages with iterations
ple_iters <- add_noise(propagate(n[1:3], 50))

# CREATE FLQuantPoint from the single age with iterations
ple_point <- FLQuantPoint(ple_single_iters)
