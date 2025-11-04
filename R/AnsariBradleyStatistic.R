# return the Ansari-Bradley test statistic
AnsariBradley <- function(RanksX, N){
  # Input: ranks of X, and sample size: N = n + m.
  return(sum(abs(RanksX - 0.5*(N+1))))
}