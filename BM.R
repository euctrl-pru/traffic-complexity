# Parameters
T <- 10 # Total simulation time
dt <- 0.01 # Time step
sigma <- 2 # Magnitude of uncertainty
mu <- 9 # Drift term

# Generate time points
time <- seq(0, T, by = dt)
n <- length(time)

# Generate Brownian motion increments
dB <- rnorm(n - 1, mean = mu * dt, sd = sqrt(dt))

# Construct Brownian motion
B <- c(0, cumsum(dB))

# Scale the uncertainty
X <- sigma * B

# Plot
plot(
  time,
  X,
  type = "l",
  lwd = 2,
  xlab = "Time",
  ylab = "Position deviation",
  main = "Simulated Brownian Motion"
)

abline(h = 0, lty = 2, col = "red")
