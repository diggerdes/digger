## allow specification of 2 values for two stage searches
## maxInterchanges, searchIntensity, targetAValue
## rowsInBlock and columnsInBlock to allow nested
## blocks not confined to replicate specifications
##
## nested - logical, restricted to replicate spec?
##
## InitialDesign? InitialSwap ?
## aType?  runSearch?
#' @export
rcDiGGer <- function(numberOfTreatments,
                     rowsInDesign,
                     columnsInDesign,
                     rowsInReplicate = NULL,
                     columnsInReplicate = NULL,
                     twoPhase = TRUE,
                     nested = TRUE,
                     fixedBlocks = FALSE,
                     blockGammas = list(rGamma = 1, cGamma = 1),
                     aType = NULL,
                     targetAValue = 0,
                     maxInterchanges = 100000,
                     searchIntensity = c(0,100),
                     runSearch = TRUE,
                     rngSeeds = NULL,
                     rngState = NULL,
                     treatName = NULL,
                     treatNumber = NULL,
                     treatRepPerRep = NULL,
                     treatGroup = NULL,
                     initialDesign = NULL,
                     initialSwap = NULL
##                   optional arguments to DiGGer()
                     ){
    if (length(maxInterchanges) == 2){
        maxI1 <- maxInterchanges[1]
        maxI2 <- maxInterchanges[2]
    } else {
        maxI1 <- maxInterchanges
        maxI2 <- maxInterchanges
    }
    if (length(searchIntensity) == 2){
        srchI1 <- searchIntensity[1]
        srchI2 <- searchIntensity[2]
    } else {
        srchI1 <- searchIntensity
        srchI2 <- searchIntensity
    }
    if (length(targetAValue) == 1){
        targetAValue <- c(targetAValue, targetAValue)
    }
    drc <- DiGGer(numberOfTreatments = numberOfTreatments,
                  rowsInDesign = rowsInDesign,
                  columnsInDesign = columnsInDesign,
                  rowsInReplicate = rowsInReplicate,
                  columnsInReplicate = columnsInReplicate,
                  treatName = treatName, treatNumber = treatNumber,
                  treatRepPerRep = treatRepPerRep,
                  treatGroup = treatGroup,
                  initialDesign = initialDesign,
                  rngSeeds = rngSeeds, rngState=rngState)
    s0 <- getSeeds(drc)
    ## logic: nested checked and blocks within reps if TRUE
    ## else dimension pair gives
    ## rowsInBlock and columnsInBlock dimensions
    ## rowsInDesign %% rowsInBlock must = 0
    ## columnsInDesign %% columnsInBlock must = 0
    if (length(nested) == 2){
        rowsInBlock <- nested[1]
        columnsInBlock <- nested[2]
    } else {
        if (!is.logical(nested)){
            stop('TRUE/FALSE required for single value of nested.')
        }
        if (nested){
            if (drc$.nrbr == 1 | drc$.ncbr == 1){
                stop('rows and column blocks must have more than 1 unit')
            }
            rowsInBlock <- drc$.nrbr
            columnsInBlock <- drc$.ncbr
        } else {
            rowsInBlock <- rowsInDesign
            columnsInBlock <- columnsInDesign
        }
    }
    nrbv <- rowsInBlock
    ncbv <- columnsInBlock
    nmissing <- 0
    if (!is.null(initialDesign)){
        ttab <- table(initialDesign)
        if (names(ttab)[1] == '0'){
            nmissing <- ttab[1]
            nrbv <- rowsInDesign
            ncbv <- columnsInDesign
        }
    }
    if (fixedBlocks){
        cblock <- Block(rowsInBlock, 1, 0)
        rblock <- Block(1, columnsInBlock, 0)
    } else {
        cblock <- Block(rowsInBlock, 1, blockGammas$cGamma)
        rblock <- Block(1, columnsInBlock, blockGammas$rGamma)
    }
    corr0 <- Correlation(rowModel = 'ID', rowParameter = 0,
                         columnModel = 'ID', columnParameter = 0,
                         spatialVarianceRatio = 1)
    if (is.logical(twoPhase)){
        if (twoPhase){
            if (rowsInBlock < columnsInBlock){
                twoPhase <- "colThenRow"
            } else {
                twoPhase <-  "rowThenCol"
            }
        }
    }
    if (is.null(aType)){
        ttab <- table(treatRepPerRep)
        if (length(ttab) == 1){
            aType <- 'A++'
        } else {
            aType <- 'Agg'
        }
    }
    if (twoPhase == "rowThenCol"){
        nrbv1 <- 1
        ncbv1 <- columnsInBlock
        if (nmissing > 0){
            nrbv1 <- nrbv
            ncbv1 <- ncbv
        }
        addPhase(drc,
                 newphase = Phase(rowsInSwapBlock = drc$.nrbr,
                 columnsInSwapBlock = drc$.ncbr,
                 rowsInCorrelationBlock = nrbv1,
                 columnsInCorrelationBlock = ncbv1,
                 maxInterchanges=maxI1,
                 searchIntensity=srchI1,
                 objectives=list(Objective(numberOfBlocks = 1,
                     blocks=list(rblock), corr = corr0))))
        nrbv2 <- rowsInBlock
        ncbv2 <- columnsInBlock
        if (nmissing > 0){
            nrbv2 <- rowsInDesign
            ncbv2 <- columnsInDesign
        }
        addPhase(drc,
                 newphase = Phase(rowsInSwapBlock = 1,
                     columnsInSwapBlock = columnsInBlock,
                     rowsInCorrelationBlock = nrbv2,
                     columnsInCorrelationBlock = ncbv2,
                     maxInterchanges=maxI2,
                     searchIntensity=srchI2,
                     objectives=list(Objective(numberOfBlocks = 2,
                         blocks=list(rblock, cblock), corr = corr0))))
    } else if (twoPhase=="colThenRow"){
        nrbv1 <- rowsInBlock
        ncbv1 <- 1
        if (nmissing > 0){
            nrbv1 <- rowsInDesign
            ncbv1 <- columnsInDesign
        }
        addPhase(drc,
                 newphase = Phase(rowsInSwapBlock = drc$.nrbr,
                     columnsInSwapBlock = drc$.ncbr,
                     rowsInCorrelationBlock = nrbv1,
                     columnsInCorrelationBlock = ncbv1,
                     maxInterchanges = maxI1,
                     searchIntensity = srchI1,
                     objectives=list(Objective(numberOfBlocks = 1,
                         blocks=list(cblock), corr = corr0))))
        nrbv2 <- rowsInBlock
        ncbv2 <- columnsInBlock
        if (nmissing > 0){
            nrbv2 <- rowsInDesign
            ncbv2 <- columnsInDesign
        }
        addPhase(drc,
                 newphase = Phase(rowsInSwapBlock = rowsInBlock,
                     columnsInSwapBlock = 1,
                     rowsInCorrelationBlock = nrbv2,
                     columnsInCorrelationBlock = ncbv2,
                     maxInterchanges=maxI2,
                     searchIntensity=srchI2,
                     objectives=list(Objective(numberOfBlocks = 2,
                         blocks=list(rblock, cblock), corr = corr0))))
    } else { # not two phase
        nrbv2 <- rowsInBlock
        ncbv2 <- columnsInBlock
        if (nmissing > 0){
            nrbv2 <- rowsInDesign
            ncbv2 <- columnsInDesign
        }
        addPhase(drc,
                 newphase = Phase(rowsInSwapBlock = drc$.nrbr,
                 columnsInSwapBlock = drc$.ncbr,
                 rowsInCorrelationBlock = nrbv2,
                 columnsInCorrelationBlock = ncbv2,
                 maxInterchanges=maxI1,
                 searchIntensity=srchI1,
                 objectives=list(Objective(numberOfBlocks = 2,
                     blocks=list(rblock, cblock), corr = corr0))))
    }
    nphases <- getNumberOfSearchPhases(drc)
    for ( i in seq(nphases)) {
        setTargetAValue(drc, i, targetAValue[i])
    }
    if (runSearch){
        drc <- run(drc)
    }
    drc
}

