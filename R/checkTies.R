checkTies <- function(X, Y) {
  Z <- c(X,Y)
  # Observed samples in X and Y, respectively
  X_prime <- X[!is.na(X)]
  Y_prime <- Y[!is.na(Y)]
  # All observed samples
  Z_prime <-c(X_prime, Y_prime)
  if(length(Z_prime) != length(unique(Z_prime))){
    warning("Observed samples are tied. The bounds might be inaccurate.")
  }
}
