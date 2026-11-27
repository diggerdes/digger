## allow for unequal replication
## and incomplete factorial
## using a dataframe to list Treatments
## Modification needed to check when there are
## swaps available
## treatments data frame is re-ordered within the function so that
## factor 1 cycles slowest and last factor cycles fastest
## objective weight can be used to vary relative importance
## of full and intersection blocks
##
## ?? add MV capability to FX
## use a template design to specify where missing values are
## with initial swap codes to specify where replicates can go
##
## for 2 treatment initial factors use row-column no spatial
## for factors with levels >= block size use row-column
##
## design template used in all cases so rep dims set to design
## error calling DiGGer with blockSeq NULL - no reps
##                                    'default' requires blockSeq

## treatRepPerRep - template rep or full design?
## use dLT for general designLayoutTemplate but
## designLayoutTemplate retains its initial value

## try to extend for split plots
## mainPlotSizes = list(c(1,1)) or NULL for no splits
## at mainPlotSize c(1,1) no further splits considered
#' @export
facDiGGer <- function(
    factorNames=NULL,
    rowsInDesign=NULL,
    columnsInDesign=NULL,
    rowsInReplicate=NULL,
    columnsInReplicate=NULL,
    mainPlotSizes = NULL,
    treatDataFrame=NULL,
    treatRepColumn="Repeats",
    blockSequence=NULL,
    objectiveWeight=c(0.8,0.2),
    searchIntensity=100,
    chequerboard = FALSE,
    spatial=TRUE,
    rowColumn=TRUE,
    designLayoutTemplate=NULL,
    maxInterchanges=100000,
    rngSeeds = NULL, rngState = NULL){
    print('facDiGGer001')
    ## some checks
    if (is.null(rowsInDesign) | is.null(columnsInDesign))
        stop("Rows and columns in design must be provided")
    if (is.null(treatDataFrame))
        stop("see createFactorialDF for style of necessary data.frame")
    if (is.null(rowsInReplicate)) rowsInReplicate <- rowsInDesign
    if (is.null(columnsInReplicate)) columnsInReplicate <- columnsInDesign
    ## factorNames is a vector of column names in treatDataFrame
    nfac <- length(factorNames)
    if (nfac == 1) stop("Not a factorial, use corDiGGer")
    ## mPS to hold list of main plot sizes length nfac
    mPS <- vector(mode = 'list', length = nfac)
    if (is.null(mainPlotSizes)){
        for (i in seq(nfac)) mPS[[i]] <- c(1,1)
    } else {
        ## check that mainPlotSizes is a list
        if (!is.list(mainPlotSizes)){
            stop('mainPlotSizes if given must be a list of dimension pairs')
        } else {
            nmp <- length(mainPlotSizes)
            for (mpi in seq(nmp)){
                mPS[[mpi]] <- mainPlotSizes[[mpi]]
            }
            if (nmp < nfac){
                for (mpi in (nmp+1):nfac){
                    mPS[[mpi]] <- c(1,1)
                }
            }
        }
    }
    ## check RNG seeds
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
    ## unlikely that rngState would be supplied without rngSeeds
    if (is.null(rngState)){
        rng <- rmarin(rngSeeds[1], rngSeeds[2])
    } else {
        rng <- rngState
    }
    ## is the design set out in replicates
    nrep <- rowsInDesign*columnsInDesign/
        rowsInReplicate/columnsInReplicate
    ## get matrix of rep codes adjusted for main plot size
    repj <- findblks(rowsInDesign/mPS[[1]][1],
                     columnsInDesign/mPS[[1]][2],
                     rowsInReplicate/mPS[[1]][1],
                     columnsInReplicate/mPS[[1]][2])
    repNo <- unique(c(repj))
    idsgn <- NULL
    iswap <- NULL
    ## re-order treatment dataframe in factor distribution order
    TDF <- treatDataFrame
    TDF$Index <- seq(nrow(TDF))
    TDF$AllFactors <- TDF[[factorNames[1]]]
    for (fn in factorNames[-1]) TDF$AllFactors <- paste(TDF$AllFactors,
                                                        TDF[[fn]])
    TDF <- TDF[order(as.numeric(factor(TDF$AllFactors))),]
    treatDataFrame <- TDF
    ## first factor treatment levels and replication
    newF <- as.numeric(factor(treatDataFrame[[factorNames[1]]]))
    currentF <- newF
    tvec <- as.numeric(factor(rep(currentF,
                                  treatDataFrame[[treatRepColumn]])))
    ## adjust replication for split plot
    trep <- c(table(tvec))/mPS[[1]][1]/mPS[[1]][2]
    ntrt <- length(trep)
    tgrp <- c(tapply(newF,currentF,mean))

    ## missing value changes here
    if (is.null(designLayoutTemplate)){
        idsgn <- repj
        iswap <- repj
        nrblk <- nrep
    } else {
        idsgn <- designLayoutTemplate
        iswap <- designLayoutTemplate
        repj <- designLayoutTemplate
        rowsInReplicate <- rowsInDesign
        columnsInReplicate <- columnsInDesign
        ## are there missing values or just unequally shaped reps?
        rtab <- table(designLayoutTemplate)
        if (names(rtab)[1]=='0'){
            ## there are missing values
            nrblk <- length(rtab)-1
        } else {
            nrblk <- length(rtab)
        }
    }
    ## generate an initial design
    for (sblk in seq(nrblk)){
        ri <- ranmar(length(rep(seq(ntrt),trep)), rng)
        idsgn[iswap==sblk] <- rep(seq(ntrt),trep)[order(ri$rvec)]
        rng <- ri$rng
    }
    repNo <- seq(nrblk)
    ## where a design template is used and there are replicates
    ## the treatment replication per rep is adjusted to the
    ## treatment replication over the whole design
    if (!is.null(designLayoutTemplate)){
        trep <- trep*nrblk
    }
    rowsMPlot <- mPS[[1]][1]
    colsMPlot <- mPS[[1]][2]
    if (rowsInReplicate%%rowsMPlot != 0 |
        columnsInReplicate%%colsMPlot != 0)
        stop("Main plots must tile evenly in design")
    ## adjust design layout to main plot layout
    nr <- rowsInDesign/rowsMPlot
    nc <- columnsInDesign/colsMPlot
    nrr <- rowsInReplicate/rowsMPlot
    ncr <- columnsInReplicate/colsMPlot
    blSeqr <- blockSequence
    ## adjust block sequence for main plot layout
    if (is.list(blSeqr)){
        blSeqr <- lapply(blSeqr, function(x, rmp, cmp){
                             c(ceiling(x[1]/rmp),
                               ceiling(x[2]/cmp))},
                         rmp=rowsMPlot, cmp=colsMPlot)
    }
    lbs <- length(blSeqr)
    if (lbs > 1){
        for ( i in 2:lbs){
            delB <- NULL
            if (identical(blSeqr[[1]], blSeqr[[i]])){
                delB <- c(delB, i)
            }
        }
        if (!is.null(delB)){
            blSeqr <- blSeqr[-delB]
        }
    }

    ## it is possible that ntrt = rowsMPlot * colsMPlot
    ## drop from blocking sequence
    runS0 <- TRUE
    if (nr == 1 | nc == 1){
        rc0 <- FALSE
        runS0 <- FALSE
    }
    if (ntrt==2 & !chequerboard){
        dfi <- corDiGGer(ntrt,rowsInDesign=nr,
                         columnsInDesign=nc,
                         rowsInReplicate=nrr,
                         columnsInReplicate=ncr,
                         blockSequence = blSeqr,
                         spatial=FALSE,rowColumn=rowColumn,
                         treatRepPerRep=trep,
                         treatGroup=tgrp,
                         initialDesign=idsgn,initialSwap=iswap,
                         maxInterchanges = maxInterchanges,
                         rngSeeds = rngSeeds, rngState = rngState,
                         runSearch = runS0)
    } else {
        dfi <- corDiGGer(ntrt,rowsInDesign=nr,
                      columnsInDesign=nc,
                      rowsInReplicate=nrr,
                      columnsInReplicate=ncr,
                      blockSequence = blSeqr,
                      spatial=spatial,rowColumn=rowColumn,
                      treatRepPerRep=trep,
                      treatGroup=tgrp,
                      maxInterchanges = maxInterchanges,
                      initialDesign=idsgn,initialSwap=iswap,
                      rngSeeds = rngSeeds, rngState = rngState,
                      runSearch = runS0)
    }
    fni <- 1
    for (fn in factorNames[-1]){
        fni <- fni + 1
        rowsMPlot <- mPS[[fni]][1]
        colsMPlot <- mPS[[fni]][2]
        previousF <- currentF
        newF <- as.numeric(factor(treatDataFrame[[fn]]))

        currentF <- as.numeric(factor(interaction(newF, previousF)))
        tvec <- as.numeric(factor(rep(currentF,
                                      treatDataFrame[[treatRepColumn]])))
        trep <- c(table(tvec))/mPS[[fni]][1]/mPS[[fni]][2]
        ntrt <- length(trep)
        tgrp <- c(tapply(newF,currentF,mean))
        if (!runS0){
            dfimat <- getInitialDesign(dfi)
            runS0 <- TRUE
        } else {
            dfimat <- getDesign(dfi)
        }

        idsgn <- kronecker(dfimat,
                           matrix(1, mPS[[fni-1]][1]/rowsMPlot,
                                  mPS[[fni-1]][2]/colsMPlot))
        iswap <- idsgn
        nr <- rowsInDesign/rowsMPlot
        nc <- columnsInDesign/colsMPlot
        nrr <- rowsInReplicate/rowsMPlot
        ncr <- columnsInReplicate/colsMPlot
        blSeqr <- blockSequence
        if (is.list(blockSequence)){
            blSeqr <- lapply(blSeqr, function(x, rmp, cmp){
                                 c(ceiling(x[1]/rmp),
                                   ceiling(x[2]/cmp))},
                             rmp=rowsMPlot, cmp=colsMPlot)
            if (!identical(c(1,1),c(mPS[[fni-1]][1],mPS[[fni-1]][2]))){
                nBlS <- length(blSeqr)
                delB <- NULL
                for (i in seq(nBlS)){
                    if (blSeqr[[i]][1] >= mPS[[fni-1]][1]
                        &
                        blSeqr[[i]][2] >= mPS[[fni-1]][2]
                        &
                        blSeqr[[i]][1] != 1
                        &
                        blSeqr[[i]][2] != 1){
                        delB <- c(delB, i)
                    }
                }
                if (!is.null(delB)){
                    blSeqr <- blSeqr[-delB]
                    if (length(blSeqr) == 0) blSeqr <- NULL
                }
            }
        }
        repj <- findblks(nr, nc, nrr, ncr)
        if (!is.null(designLayoutTemplate)){
            for (blki in seq(nrblk)){
                iswap[designLayoutTemplate==blki] <-
                    iswap[designLayoutTemplate==blki] +
                        dfi$.ntrt*(blki-1)}
        } else {
            for (blki in seq(nrblk)){
                iswap[repj==blki] <-
                    iswap[repj==blki] + dfi$.ntrt*(blki-1)
            }
        }
        levF <- as.numeric(levels(factor(as.numeric(currentF))))
        ## divide by size of main block
        fillTrt <-
            tapply(as.numeric(factor(rep(currentF,
                                         treatDataFrame[[treatRepColumn]],
                                     levels=levF))),
                   as.numeric(factor(rep(previousF,
                                         treatDataFrame[[treatRepColumn]]))),
                   table)
        fillTrt <- lapply(fillTrt, function(x, r, c){
                              x/r/c}, r=rowsMPlot, c=colsMPlot)
        rng <- dfi$.rng
        noSwaps <- TRUE
        for (i in repNo){
            for (j in seq(length(table(previousF)))){
                ri <- ranmar(length(idsgn[iswap==(j +dfi$.ntrt*(i-1))]), ##& repj==i]),
                             rng)
                idsgn[iswap==(j +dfi$.ntrt*(i-1))] <- ##& repj==i] <-
                    rep(as.numeric(names(fillTrt[[j]])), fillTrt[[j]])[order(ri$rvec)]
                rng <- ri$rng
                if (length(table(iswap[iswap==(j+dfi$.ntrt*(i-1))])) <
                    length(table(tgrp))) noSwaps <- FALSE
            }
        }
        if (!is.null(designLayoutTemplate)) trep <- c(table(idsgn[idsgn!=0]))
        if (length(blSeqr) == 0) blSeqr <- NULL
        dfi <- corDiGGer(ntrt,rowsInDesign=nr,
                      columnsInDesign=nc,
                      rowsInReplicate=nrr,
                      columnsInReplicate=ncr,
                      blockSequence = blSeqr,
                      spatial=spatial,rowColumn=rowColumn,
                      treatRepPerRep=trep,
                      treatGroup=tgrp,
                      initialDesign=idsgn,initialSwap=iswap,
                      maxInterchanges = maxInterchanges,
                      rngSeeds = dfi$.iseeds,
                      rngState = rng,
                      runSearch = FALSE)
        nph <- getNumberOfSearchPhases(dfi)

        for (phsNo in seq(nph)){
            swapTab <- tapply(
                c(dfi$iswap),
                c(findblks(dfi$.nrbd, dfi$.ncbd,
                           dfi$.phase[[phsNo]]$.nrbs,
                           dfi$.phase[[phsNo]]$.ncbs)),
                table)
            if (max(unlist(swapTab)) == 1){
                if (nph == 1) {
                    stop("No swaps in last phase")
                } else {
                    deletePhase(dfi, phsNo)
                    nObj <- getNumberOfObjectives(dfi)
                    if (nObj==2){
                        setObjectiveWeight(dfi,1,1,objectiveWeight[1])
                        setObjectiveWeight(dfi,1,2,objectiveWeight[2])
                        setSearchIntensity(dfi,1,searchIntensity)
                    }
                }
            }
        }
        for (np in seq(getNumberOfSearchPhases(dfi))){
            setMaxInterchanges(dfi, np, maxInterchanges)
            setAType(dfi, np, "Agg")
        }
        dfi <- run(dfi)
    }
    for (fn in factorNames){
        dfi$dlist[[fn]] <- treatDataFrame[[fn]][dfi$dlist$TRT]
    }
    dfi
}
