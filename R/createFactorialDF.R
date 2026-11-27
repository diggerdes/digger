#' @export
createFactorialDF <- function(nlevelsVector=NULL,
                              treatName=NULL,
                              treatRepPerRep=NULL){
    ## factors created cycling last factor fastest
    ## numeric levels in F1 ... Fn
    ## names in Fname1 ... FnameN default
    ## or from list with levels in treatName
    nf <- length(nlevelsVector)
    if (nf==0) stop("Must give the levels in each factor")
    if (nf==1) stop("Not factorial, use DiGGer()")
    eachLev <- prod(nlevelsVector)
    remainder <- 1
    DF <- data.frame(TRT=seq(eachLev))
    for (i in seq(nf)){
        current <- nlevelsVector[i]
        eachLev <- eachLev/current
        DF[[paste("F",i,sep="")]] <- rep(rep(seq(current),
                                             each=eachLev),remainder)
        if (is.null(treatName)){
            namei <- paste("Fname",i,sep="")
            nameL <- paste(rep(LETTERS[i],current),seq(current),
                           sep="")
            DF[[namei]] <- nameL[DF[[paste("F",i,sep="")]]]
        } else {
            if (length(treatName[[i]]) != current)
                stop("Treatment names do not match levels")
            DF[[names(treatName)[i]]] <- treatName[[i]][DF[[paste("F",i,sep="")]]]
        }
        remainder=remainder*current
    }
    if (is.null(treatRepPerRep))
      DF$Repeats <- rep(1,nrow(DF))
    else
      DF$Repeats <- treatRepPerRep
    DF
}
