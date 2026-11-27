#' @export
ibDiGGer <- function(numberOfTreatments,
                     rowsInDesign,
                     columnsInDesign,
                     rowsInReplicate=NULL,
                     columnsInReplicate=NULL,
                     rowsInBlock,
                     columnsInBlock,
                     fixedBlocks=FALSE,
                     blockGamma=1.0,
                     aType = NULL,
                     targetAValue=0.0,
                     maxInterchanges=100000,
                     searchIntensity=100,
                     runSearch=TRUE,
                     rngSeeds=NULL,
                     rngState=NULL,
                     treatName = NULL,
                     treatNumber = NULL,
                     treatRepPerRep = NULL,
                     treatGroup = NULL,
                     initialDesign=NULL,
                     initialSwap=NULL){
    if (fixedBlocks) blockGamma <- 0.0
    if (is.null(treatRepPerRep)){
        treatRepPerRep <- rep(1, numberOfTreatments)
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
    if (is.null(aType)){
        ttab <- table(treatRepPerRep)
        if (length(ttab) == 1) aType <- 'A++' else aType <- 'Agg'
    }
    dib <- DiGGer(numberOfTreatments = numberOfTreatments,
                  rowsInDesign = rowsInDesign,
                  columnsInDesign = columnsInDesign,
                  rowsInReplicate = rowsInReplicate,
                  columnsInReplicate = columnsInReplicate,
                  treatName = treatName, treatNumber = treatNumber,
                  treatRepPerRep = treatRepPerRep,
                  treatGroup = treatGroup,
                  initialDesign = initialDesign,
                  rngSeeds = rngSeeds, rngState = rngState)
    addPhase(dib,
             newphase = Phase(rowsInSwapBlock = dib$.nrbr,
             columnsInSwapBlock = dib$.ncbr,
             rowsInCorrelationBlock = nrbv,
             columnsInCorrelationBlock = ncbv,
             maxInterchanges = maxInterchanges,
             searchIntensity = searchIntensity,
             aType = aType,
             targetAValue = targetAValue,
             objectives = list(Objective(numberOfBlocks = 1,
             blocks = list(Block(rowsInBlock, columnsInBlock,
             blockGamma)), corr = Correlation("ID", 0.0, "ID", 0.0, 1.0)))))
    if (runSearch) dib <- run(dib)
    dib
}


