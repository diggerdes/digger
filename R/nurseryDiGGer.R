#' @export
nurseryDiGGer <- function(
    numberOfTreatments,
    rowsInDesign,
    columnsInDesign,
    rowsInReplicate = NULL,
    columnsInReplicate = NULL,
    blockSequence = NULL,
    betweenRowCorrModel = 'AR',
    betweenRowCorr = 0.5,
    betweenColumnCorrModel = 'AR',
    betweenColumnCorr = 0.5,
    treatName = NULL,
    treatNumber = NULL,
    treatRepPerRep = NULL,
    treatGroup = NULL,
    maxInterchanges = 20000,
    checkGroup = NULL,   
    rngSeeds = NULL){
    if (is.null(checkGroup)) stop("Please specify the checkGroup code")
    if (is.null(rowsInReplicate)) rowsInReplicate <-
        rowsInDesign
    if (is.null(columnsInReplicate)) columnsInReplicate <-
        columnsInDesign
    repMultiplier <- rowsInDesign*columnsInDesign/
        rowsInReplicate/columnsInReplicate
    checkTrt <- seq(numberOfTreatments)[treatGroup == checkGroup]
    nCheck <- length(checkTrt)
    checkRep <- treatRepPerRep[treatGroup == checkGroup]*repMultiplier
    nCheckplots <- sum(checkRep)
    nUnrep <- rowsInDesign*columnsInDesign - nCheckplots
    tRep0 <- rep(c(1, checkRep), c(nUnrep, rep(1,nCheck)))
    tGrp0 <- rep(c(1,2), c(nUnrep, nCheck))
    blS <- blockSequence
    if (repMultiplier > 1){
        if (!identical(blS[[1]],
                       c(rowsInReplicate, columnsInReplicate))){
            blS <- vector(mode = 'list', length = 1 +
                              length(blockSequence))
            blS[[1]] <- c(rowsInReplicate, columnsInReplicate)
            blS[-1] <- blockSequence
        }
    }
    dUnrep <- prDiGGer(
        nUnrep + nCheck,
        rowsInDesign = rowsInDesign,
        columnsInDesign = columnsInDesign,
        blockSequence = blS,
        betweenRowCorrModel = betweenRowCorrModel,
        betweenRowCorr = betweenRowCorr,
        betweenColumnCorrModel = betweenColumnCorrModel,
        betweenColumnCorr = betweenColumnCorr,
        treatRepPerRep = tRep0, treatGroup = tGrp0,
        maxInterchanges = maxInterchanges,
        rngSeeds = rngSeeds, runSearch = TRUE)
    rng <- dUnrep$.rng
    rngSeeds <- getSeeds(dUnrep)
    swapFin <- getDesign(dUnrep)
    repMat <- findblks(rowsInDesign, columnsInDesign,
                       rowsInReplicate, columnsInReplicate)
    swapFin[swapFin <= nUnrep] <- repMat[swapFin <= nUnrep]
    m0fin <- swapFin
    m0fin[m0fin <= nUnrep] <- 0
    for (i in seq(nCheck)){
        m0fin[m0fin == nUnrep + i] <- checkTrt[i]
    }
    for (i in seq(rowsInDesign/rowsInReplicate)){
        for (j in seq(columnsInDesign/columnsInReplicate)){
            tmp <- m0fin[seq(rowsInReplicate) +
                             rowsInReplicate*(i-1),
                         seq(columnsInReplicate) +
                             columnsInReplicate*(j-1)]
            nsample <- length(tmp[tmp==0])
            ri <- ranmar(nsample, rng)
            rng <- ri$rng
            tmp[tmp == 0] <-
                rep(seq(numberOfTreatments)[treatGroup !=
                                                checkGroup],
                    rep(treatRepPerRep[treatGroup !=
                                           checkGroup]))[order(ri$rvec)]
            m0fin[seq(rowsInReplicate)+
                      rowsInReplicate*(i-1),
                  seq(columnsInReplicate)+columnsInReplicate*(j-1)] <-
                      tmp
        }
    }
    blS <- blockSequence
    if (is.list(blS)){
        if (identical(c(rowsInReplicate, columnsInReplicate),
                      blS[[1]])){
            blS <- blS[-1]
        }
    }
    if (length(blS) == 0) blS <- NULL
    dfin <- corDiGGer(numberOfTreatments, rowsInDesign,
                      columnsInDesign, rowsInReplicate,
                      columnsInReplicate,
                      blockSequence = blS,
                      treatName = treatName,
                      treatNumber = treatNumber,
                      treatRepPerRep = treatRepPerRep,
                      treatGroup = treatGroup,
                      initialDesign = m0fin,
                      initialSwap = swapFin,
                      runSearch = FALSE,
                      rngState = rng)
    phsn <- getNumberOfSearchPhases(dfin)
    objn <- getNumberOfObjectives(dfin, phsn)
    setCorrelation(dfin, phsn, objn, betweenRowCorrModel,
                   betweenRowCorr, betweenColumnCorrModel,
                   betweenColumnCorr, 1.0)
    setSeeds(dfin, rngSeeds[1], rngSeeds[2])
    dfin <- run(dfin)
    dfin
}
