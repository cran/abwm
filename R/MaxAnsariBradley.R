# Compute the maximum possible Ansari-Bradley test statistic with missing data
MaxAnsariBradley <- function(X,Y){
  n <- length(X)
  m <- length(Y)
  N <- n + m
  if(N%%2 == 0){
   res <- -MinAnsariBradley(Y,X) + N^2/4
  }else{
   res <- -MinAnsariBradley(Y,X) + (N^2 - 1)/4
  }
  return(res)
}
