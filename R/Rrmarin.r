#' @export
rmarin <- function(ij,kl){
  ## check for valid seeds
  u <- rep(0,97)
  i <- as.integer(ij/177)%%177 +2
  j <- ij%%177 +2
  k <- as.integer(kl/169)%%178 +1
  l <- kl%%169
  for (ii in seq(97)){
    sr <- 0
    tr <- 0.5
    for (jj in seq(24)){
      m <- (((i*j)%%179)*k)%%179
      i <- j
      j <- k
      k <- m
      l <- (53*l+1)%%169
      if ((l*m)%%64 >= 32) {sr <- sr+tr}
      tr <- 0.5*tr
    }
    u[ii] <- sr
  }
  cv <- 362436/16777216
  cd <- 7654321/16777216
  cm <- 16777213/16777216
  i97 <- 97
  j97 <- 33
  list(u=u,cv=cv,cd=cd,cm=cm,i97=i97,j97=j97)
}
