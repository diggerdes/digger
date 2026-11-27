#' @export
ranmar <- function(len,rng){
  rvec <- rep(0,len)
  for (ivec in seq(len)){
    uni <- rng$u[rng$i97] - rng$u[rng$j97]
    if (uni<0) uni <- uni+1
    rng$u[rng$i97] <- uni
    rng$i97 <- rng$i97-1
    if (rng$i97==0) rng$i97 <- 97
    rng$j97 <- rng$j97-1
    if (rng$j97==0) rng$j97 <- 97
    rng$cv <- rng$cv-rng$cd
    if (rng$cv<0) rng$cv <- rng$cv + rng$cm
    uni <- uni - rng$cv
    if (uni<0) uni <- uni+1
    rvec[ivec] <- uni
  }
  list(rvec=rvec,rng=rng)
}
