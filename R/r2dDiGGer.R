#' @export
r2dDiGGer <- function(
    numberOfTreatments,
    rowsInDesign,
    columnsInDesign,
    rowsInReplicate = NULL,
    columnsInReplicate = NULL,
    maxInterchanges = 100000,
    searchIntensity = 100,
    aType = NULL,
    runSearch=TRUE,
    rngSeeds = NULL,
    treatName = NULL,
    treatNumber = NULL,
    treatRepPerRep=NULL,
    treatGroup = NULL,
    spatial = TRUE,
    rowColumn = TRUE){
    ## Initialise RNG
    if (is.null(rngSeeds)){
        rngSeeds <- c(sample(seq(31329), 1) - 1,
                      sample(seq(30082), 1) - 1)
    } else {
        if (length(rngSeeds) == 2){ ## changed from >= 2
            if (rngSeeds[1] == -1){
                rngSeeds[1] <- sample(seq(31329), 1) - 1
            } else {
                if (rngSeeds[1] < 0 | rngSeeds[1] > 31328)
                    stop('rngSeeds[1] must be 0 <= seed 1 <= 31328')
            }
            if (rngSeeds[2] == -1){
                rngSeeds[2] <- sample(seq(30082), 1) - 1
            } else {
                if (rngSeeds[2] < 0 | rngSeeds[2] > 30081)
                    stop('rngSeeds[2] must be 0 <= seed 2 <= 30081')
            }
        } else stop('error in specifying rngSeeds')
    }
    rng <- rmarin(rngSeeds[1], rngSeeds[2])
    if (is.null(treatRepPerRep)) treatRepPerRep <- rep(1,numberOfTreatments)
    tvec <- rep(seq(numberOfTreatments), treatRepPerRep)
    ntpr <- sum(treatRepPerRep)
    ## expect nplots %% ntpr == 0
    nrep <- rowsInDesign*columnsInDesign/ntpr
    if (is.null(rowsInReplicate))
        rowsInReplicate <- rowsInDesign
    if (is.null(columnsInReplicate))
        columnsInReplicate <- columnsInDesign
    ##    extraPlots <- NULL
    if (rowsInDesign == rowsInReplicate){
        if (ntpr %% columnsInDesign  == 0){
            ## sets of columns form replicates
            dlo <- matrix(rep(seq(nrep), each=ntpr),
                          ncol=columnsInDesign,
                          byrow=TRUE)
        } else {
            svec <- rep(1,ntpr)
            for (i in seq(nrep)[-1]){
                svec <- c(svec,rep(0,columnsInDesign),rep(i,ntpr))}
            dlo <- matrix(svec,
                          ncol=columnsInDesign,
                          byrow=TRUE)
            ## extra rows needed??
            rtab <- table(apply(dlo,1,max))
            maxrb <- max(rtab)
            if (!all(rtab==maxrb)){
                rtemplate <- matrix(0,maxrb,columnsInDesign)
                seci <- 0
                dlo2 <- NULL
                for (i in seq(nrep)){
                    ri <- rtemplate
                    ri[seq(rtab[i]),] <- dlo[(seci+1):(seci+rtab[i]),]
                    seci <- seci + rtab[i]
                    dlo2 <- rbind(dlo2, ri)
                }
                dlo <- dlo2
            }
            idsgn <- dlo
            dvec <- NULL
            for ( i in seq(nrep)){
                ri <- ranmar(length(tvec), rng)
                dvec <- c(dvec, tvec[order(ri$rvec)])
                rng <- ri$rng
            }
            idsgn[dlo>0] <- dvec
            ##            extraPlots <- rep(0,columnsInDesign)
        }
        nrbr <- nrow(idsgn)
        ncbr <- columnsInReplicate
        nrpb <- maxrb
        ncpb <- columnsInReplicate
    } else if (columnsInDesign == columnsInReplicate){
        ## sets of rows form replicates
        if (ntpr %% rowsInDesign == 0){
            dlo <- matrix(rep(seq(nrep), each=ntpr),
                          rowsInDesign)
        } else {
            svec <- rep(1,ntpr)
            for (i in seq(nrep)[-1]){
                svec <- c(svec, rep(0, rowsInDesign), rep(i, ntpr))}
            dlo <- matrix(svec, rowsInDesign)
            ## extra columns needed?
            ctab <- table(apply(dlo,2,max))
            maxcb <- max(ctab)
            if (!all(ctab==maxcb)){
                ctemplate <- matrix(0, rowsInDesign, maxcb)
                seci <- 0
                dlo2 <- NULL
                for (i in seq(nrep)){
                    ci <- ctemplate
                    ci[,seq(ctab[i])] <- dlo[,(seci+1):(seci+ctab[i])]
                    seci <- seci + ctab[i]
                    dlo2 <- cbind(dlo2,ci)
                }
                dlo <- dlo2
            }
            idsgn <- t(dlo)
            dvec <- NULL
            for ( i in seq(nrep)){
                ri <- ranmar(length(tvec), rng)
                dvec <- c(dvec, tvec[order(ri$rvec)])
                rng <- ri$rng
            }
            idsgn[t(dlo)>0] <- dvec
            idsgn <- t(idsgn)
        }
        nrbr <- rowsInReplicate
        ncbr <- ncol(idsgn)
        nrpb <- rowsInReplicate
        ncpb <- maxcb
    } else {
        stop("Design already replicated in 2D")
    }
    d2d <- corDiGGer(numberOfTreatments,
                  nrow(idsgn), ncol(idsgn),
                  blockSequence = list(c(nrpb, ncpb)),
                  spatial=FALSE, rowColumn=FALSE,
                  treatRepPerRep = treatRepPerRep,
                  treatGroup = treatGroup,
                  maxInterchanges = maxInterchanges,
                  searchIntensity = searchIntensity,
                  aType = aType,
                  initialDesign = idsgn,
                  initialSwap = c(nrbr,ncbr),
                  runSearch = FALSE,
                  rngSeeds = rngSeeds,
                  rngState = rng)
    ## Block sizes can be very different
    ## reduce emphasis on intersection blocks
    ## this case only ??? because unequal reps become a
    ## problem sometimes
    if (getNumberOfObjectives(d2d, 1) == 2){
        setObjectiveWeight(d2d, 1, 1, 0.9)
        setObjectiveWeight(d2d, 1, 2, 0.1)
    }
    d2d <- run(d2d)
    ## compress design back to correct shape
    dsgn <- getDesign(d2d)
    dsgn <- matrix(dsgn[dsgn != 0], rowsInDesign)
    swap <- findblks(nrow(idsgn), ncol(idsgn),
                     nrpb, ncpb)
    swap <- matrix(swap[dlo!=0], rowsInDesign)
    dfin <- corDiGGer(numberOfTreatments,
                   rowsInDesign, columnsInDesign,
                   rowsInReplicate, columnsInReplicate,
                   blockSequence = NULL,
                   treatName = treatName,
                   treatNumber = treatNumber,
                   treatRepPerRep = treatRepPerRep,
                   treatGroup = treatGroup,
                   initialDesign = dsgn,
                   initialSwap = swap,
                   runSearch = runSearch,
                   rngSeeds = rngSeeds,
                   rngState = rng)
    dfin
}


