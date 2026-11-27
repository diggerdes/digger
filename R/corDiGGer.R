## things that need tweaking after call
## Correlation parameters

## fix case where BlockIn2D=c(1,1) is needed
## default Agg where unequal replication

## phase parameters - recycle these
## maxInterchanges, searchIntensity, targetAValue
## use runSearch = FALSE and modifiers if other
## values needed

## default blocking acquires independentBlocks if Specified
#' @export
corDiGGer <- function(numberOfTreatments,
                      rowsInDesign,
                      columnsInDesign,
                      rowsInReplicate=NULL,
                      columnsInReplicate=NULL,
                      blockSequence=NULL,
                      independentBlocks=NULL,
                      maxInterchanges=100000,
                      searchIntensity=100,
                      aType=NULL,
                      targetAValue=0.0,
                      runSearch=TRUE,
                      rngSeeds=NULL,
                      rngState=NULL,
                      treatName = NULL,
                      treatNumber = NULL,
                      treatRepPerRep = NULL,
                      treatGroup = NULL,
                      spatial = TRUE,
                      rowColumn = TRUE,
                      nuggetVar = 0.1,
                      initialDesign=NULL,
                      initialSwap=NULL,
                      treatType="FIXED",
                      treatVarianceRatio=-1){
    if (is.null(numberOfTreatments))
        stop("Number of treatments must be given")
    if (is.null(rowsInReplicate)) rowsInReplicate <- rowsInDesign
    if (is.null(columnsInReplicate)) columnsInReplicate <- columnsInDesign
    ## ensure reps fit evenly in design
    if (rowsInDesign %% rowsInReplicate != 0)
        stop("Rows in design not a multiple of rows in replicate")
    if (columnsInDesign %% columnsInReplicate != 0)
        stop("Columns in design not a multiple of columns in replicate")
    ## are there missing plots?
    nmissing <- 0
    if (!is.null(initialDesign)){
        tID <- table(initialDesign)
        if (names(tID)[1] == "0") nmissing <- tID[1]
    }
    if (is.null(treatRepPerRep)) {
        treatRepPerRep <- rep(1, numberOfTreatments)
        equalRep <- TRUE
    } else {
        tr <- table(treatRepPerRep)
        if (length(tr) == 1) equalRep <- TRUE else equalRep <- FALSE
    }
    if ((rowsInReplicate*columnsInReplicate - nmissing) %%
        sum(treatRepPerRep) !=0)
        stop("replication of treatments not equal to replicate size")
    nrbs <- rowsInReplicate
    ncbs <- columnsInReplicate
    if (is.null(initialSwap)){
        iSwap <- findblks(rowsInDesign, columnsInDesign,
                          rowsInReplicate, columnsInReplicate)
    } else if (length(initialSwap)==2){
        nrbs <- initialSwap[1]
        ncbs <- initialSwap[2]
        iSwap <- findblks(rowsInDesign, columnsInDesign,
                          nrbs, ncbs)
    } else if (is.matrix(initialSwap)){
        iSwap <- initialSwap
    }
    if (is.null(aType) ) {
        if (equalRep) aType <- 'A++' else aType <- 'Agg'
    }
    dib <- DiGGer(numberOfTreatments = numberOfTreatments,
                  rowsInDesign = rowsInDesign,
                  columnsInDesign = columnsInDesign,
                  rowsInReplicate = rowsInReplicate,
                  columnsInReplicate = columnsInReplicate,
                  treatName = treatName, treatNumber = treatNumber,
                  treatRepPerRep = treatRepPerRep,
                  treatType = treatType,
                  treatVarianceRatio = treatVarianceRatio,
                  treatGroup = treatGroup,
                  initialDesign = initialDesign,
                  initialSwap = iSwap,
                  rngSeeds = rngSeeds,
                  rngState = rngState)
    ## independentBlocks must tile evenly within the design
    ## a vector of length 2 is expected
    if (!is.null(independentBlocks)){
        if (length(independentBlocks) != 2){
            stop("Dimension pair expected when independentBlocks are specified.")
        }
        nrbv <- independentBlocks[1]
        ncbv <- independentBlocks[2]
        if (rowsInDesign %% nrbv != 0 | columnsInDesign %% ncbv != 0){
            stop("Correlation blocks must tile evenly within the design.")
        }
        ## blockSeq 'default' becomes c(nrbv, ncbv) if a different size to reps
        if (blockSequence == 'default' & !identical(
            c(rowsInReplicate, columnsInReplicate), c(nrbv, ncbv))){
            blockSequence <- list(c(nrbv, ncbv))
        }
    } else {
        nrbv <- dib$.nrbd
        ncbv <- dib$.ncbd
    }
    ## default block sequence is NULL
    ## alternatives?
    ## TRUE or 'default'
    ## list of dimension pairs - gamma = 1 can be changed after this function
    ## max no of plots for 2 objectives is 750
    if (rowsInDesign*columnsInDesign > 750) nObj <- 1 else nObj <- 2
    r0 <- Correlation("ID", 0.0, "ID", 0.0, 1.0)
    targetNo <- 1
    ##    if (spatial == FALSE | length(spatial != 4)) finalPhase <- FALSE
    if (is.null(blockSequence)){
        ## if spatial==FALSE & rowColumn==FALSE there is no more to do
        if (spatial == FALSE & rowColumn == FALSE){
            runSearch <- FALSE
            finalPhase <- TRUE
        } else {
            finalPhase <- FALSE
        }
        ## addPhase or stop rcb
    } else if (paste(blockSequence,collapse="") == 'default'){
        ## default set of block sequences?
        ## should default become independentBlocks if specified?
        ## add an intermediate blocking phase
        nrep <- rowsInDesign*columnsInDesign/rowsInReplicate/
            columnsInReplicate
        ## rowRep TRUE if ncbd == ncbr
        rowRep <- columnsInDesign == columnsInReplicate
        ## ncRep number of reps across columns
        ncRep <- columnsInDesign/columnsInReplicate
        ## colRep TRUE if nrbd == nrbr
        colRep <- rowsInDesign == rowsInReplicate
        ## nrRep number of reps across row span
        nrRep <- rowsInDesign/rowsInReplicate
        if (nrep == 1)
            stop("Supply blocking sequence or use prep if no rep blocks")
        if (rowsInReplicate < rowsInDesign &
            columnsInReplicate < columnsInDesign)
            stop("Supply blocking sequence if reps already in 2D")
        ## evenTile will be TRUE if blocks tile evenly within the design
        evenTile <- TRUE
        if (rowRep) {
            nrpb <- rowsInReplicate
            if (columnsInDesign %% nrep == 0){
                print("Case 1: Replicates in 2 directions")
                ncpb <- columnsInDesign/nrep
            } else if (columnsInDesign %% (nrep+1) == 0){
                print("Case 2: Equal Blocks < reps")
                ncpb <- columnsInDesign/(nrep+1)
            } else if (ceiling(columnsInDesign/nrep)-1 ==
                       columnsInDesign %% ceiling(columnsInDesign/nrep)){
                print("Case 3: Unequal rep blocks")
                ncpb <- ceiling(columnsInDesign/nrep)
                evenTile <- FALSE
            } else if (columnsInDesign %% ceiling(columnsInDesign/(nrep+1)) ==
                       (ceiling(columnsInDesign/(nrep+1))-1)){
                print("Case 4: Unequal blocks < reps")
                ncpb <- ceiling(columnsInDesign/(nrep+1))
                evenTile <- FALSE
            } else if (columnsInDesign %% (nrep-1) == 0){
                print("Case 5: Equal Blocks > reps")
                ncpb <- columnsInDesign/(nrep-1)
            } else if (columnsInDesign %% ceiling(columnsInDesign/(nrep-1)) ==
                       ceiling(columnsInDesign/(nrep-1))-1){
                print("Case 6: Unequal Blocks > reps")
                ncpb <- ceiling(columnsInDesign/(nrep-1))
                evenTile=FALSE
            } else {
                print("Case 7: Two blocks")
                ncpb <- ceiling(columnsInDesign/2)
                if (columnsInDesign %% 2 != 0) evenTile=FALSE
            }
        } else {
            ## must be colRep
            ncpb <- columnsInReplicate
            if (rowsInDesign %% nrep == 0){
                print("Case 1: Replicates in 2 directions")
                nrpb <- rowsInDesign/nrep
            } else if (rowsInDesign %% (nrep+1) == 0){
                print("Case 2: Equal Blocks < reps")
                nrpb <- rowsInDesign/(nrep+1)
            } else if (ceiling(rowsInDesign/nrep)-1 ==
                       rowsInDesign %% ceiling(rowsInDesign/nrep)){
                print("Case 3: Unequal rep blocks")
                nrpb <- ceiling(rowsInDesign/nrep)
                evenTile <- FALSE
            } else if (rowsInDesign %% ceiling(rowsInDesign/(nrep+1)) ==
                       (ceiling(rowsInDesign/(nrep+1))-1)){
                print("Case 4: Unequal blocks < reps")
                nrpb <- ceiling(rowsInDesign/(nrep+1))
                evenTile <- FALSE
            } else if (rowsInDesign %% (nrep-1) == 0){
                print("Case 5: Equal Blocks > reps")
                nrpb <- rowsInDesign/(nrep-1)
            } else if (rowsInDesign %% ceiling(rowsInDesign/(nrep-1)) ==
                       ceiling(rowsInDesign/(nrep-1))-1){
                print("Case 6: Unequal Blocks > reps")
                nrpb <- ceiling(rowsInDesign/(nrep-1))
                evenTile=FALSE
            } else {
                print("Case 7: Two blocks")
                nrpb <- ceiling(rowsInDesign/2)
                if (rowsInDesign %% 2 != 0) evenTile=FALSE
            }
        }
        blockSequence <- list(c(nrpb,ncpb))
    } else { ##expect a list of blocks
        ## check here?
        if (!is.list(blockSequence))
            stop('Invalid list specification of block sequence')
        prList <- table(sapply(blockSequence,length))
        if (!identical(names(prList), '2'))
            stop('blockSequence must be a list of dimension pairs')
    }
    if (identical(blockSequence[[1]], c(rowsInReplicate, columnsInReplicate))){
        ## blockSequence may be equivalent to rep if this is size of independent
        ## blocks
        blockSequence <- blockSequence[-1]
        if (length(blockSequence) == 0) blockSequence <- NULL
    }
    if (!is.null(blockSequence)){
        for (i in seq(length(blockSequence))){
            ## add min( nrbv, ncbv here ####### ??????
            rbi <- min(blockSequence[[i]][1], nrbv)
            cbi <- min(blockSequence[[i]][2], ncbv)
            b121 <- Block(rbi, cbi, 1.0)
            ## check if b111 identical to b121
            if (identical(c(rbi, cbi),
                          c(rbi, min(columnsInDesign, ncbv)))){
                b111 <- NULL
            } else if (identical(c(rbi, min(columnsInDesign, ncbv)),
                                 c(rowsInDesign, columnsInDesign))){
                ## check different from design
                b111 <- NULL
            } else if (identical(c(rbi, min(columnsInDesign, ncbv)),
                                 c(rowsInReplicate, columnsInReplicate))){
                b111 <- NULL
            } else {
                b111 <- Block(rbi, min(columnsInDesign, ncbv), 1.0)
            }
            ## check if b112 identical to b121
            if (identical(c(rbi, cbi),
                          c(min(rowsInDesign, nrbv), cbi))){
                b112 <- NULL
            } else if (identical(c(min(rowsInDesign, nrbv), cbi),
                                 c(rowsInDesign, columnsInDesign))){
                ## check different from design
                b112 <- NULL
            } else if (identical(c(min(rowsInDesign, nrbv), cbi),
                                 c(rowsInReplicate, columnsInReplicate))){
                b112 <- NULL
            } else {
                b112 <- b112 <- Block(min(rowsInDesign, nrbv), cbi, 1.0)
            }
            ## some blocks may be redundant
            ## b111 or b112 == design or == b121
            ## b111 == b112 == NULL but b121 not 1,1
            corrFin1 <- Correlation("AR", 0.2, "AR", 0.2, 1.0)
            rcObj <- FALSE
            ## case where min(nrbs, rbi) == 1 & min(ncbs, cbi) == 1
            if (min(rbi, nrbs) == 1 & min(cbi, ncbs) == 1){
                ## row column design
                ## spatial? DesignSize?
                rcObj <- TRUE
                finalPhase <- TRUE
                ## special case b111, b112 both NULL b121 not 1,1
            }
            if (nObj == 1){
                ## Big design - one objective
                if (rcObj){
                    if (!spatial) corrFin1 <- r0
                    o11 <- Objective(numberOfBlocks=2,
                                     blocks=list(b111,b112),
                                     corr = corrFin1)
                    olist <- list(o11)
                } else {
                    ## Big design
                    ## not row column
                    b113 <- Block(rbi, cbi, 0.1)
                    ## list non-null block
                    blist <- Filter(Negate(is.null),list(b111, b112, b113))
                    nblks <- length(blist)
                    o11 <- Objective(numberOfBlocks=nblks,
                                     blocks=blist,
                                     corr = r0)
                    olist <- list(o11)
                }
            } else {
                ## smaller 2 objective design added b121 to rcObj filter
                if (rcObj){
                    if (identical(c(b121$.nrpb, b121$.ncpb),c(1,1))){
                        b121 <- NULL
                    }
                    blist <- Filter(Negate(is.null), list(b111, b112, b121))
                    nblks <- length(blist)
                    if (spatial){
                        o11 <- Objective(weight = 0.8,
                                         numberOfBlocks = nblks,
                                         blocks = blist,
                                         corr = r0)
                        o12 <- Objective(weight = 0.2,
                                         corr = Correlation())
                        olist <- list(o11, o12)
                    } else {
                        o11 <- Objective(weight = 1.0,
                                         numberOfBlocks = nblks,
                                         blocks = blist,
                                         corr = r0)
                        olist <- list(o11)
                    }
                } else {
                    blist <- Filter(Negate(is.null), list(b111, b112))
                    if (length(blist) != 0){
                        nblks <- length(blist)
                        o11 <- Objective(weight = 0.8,
                                         numberOfBlocks = nblks,
                                         blocks = blist,
                                         corr = r0)
                        o12 <- Objective(weight = 0.2,
                                         numberOfBlocks = 1,
                                         blocks = list(b121),
                                         corr = r0)
                        olist <- list(o11, o12)
                    } else {
                        o11 <- Objective(weight = 1.0,
                                         numberOfBlocks = 1,
                                         blocks = list(b121),
                                         corr = r0)
                        olist <- list(o11)
                    }
                }
            }
            ## add phase here for each block in list
            addPhase(dib,
                     newphase=Phase(rowsInSwapBlock=nrbs,
                         columnsInSwapBlock=ncbs,
                         rowsInCorrelationBlock=nrbv,
                         columnsInCorrelationBlock=ncbv,
                         aType=aType,
                         targetAValue=targetAValue[targetNo],
                         maxInterchanges=maxInterchanges[targetNo],
                         searchIntensity=searchIntensity,
                         numberOfObjectives=length(olist), ##nObj,
                         objectives=olist)
                     )
            nrbs <- min(c(nrbs, rbi))
            ncbs <- min(c(ncbs, cbi))
        }
        if (!spatial & !rowColumn) finalPhase <- TRUE else finalPhase <- FALSE
        if (nrbs==1 & ncbs==1) finalPhase=TRUE
        ## can catch case where
    }
    if (!spatial & !rowColumn) finalPhase <- TRUE else finalPhase <- FALSE
    if (nrbs==1 & ncbs==1) finalPhase <- TRUE
    if (!finalPhase){
        if (!spatial) corrFinal <- r0 else corrFinal <- Correlation()
        if (rowColumn){
            addPhase(dib,
                     newphase = Phase(rowsInSwapBlock = nrbs,
                         columnsInSwapBlock = ncbs,
                         rowsInCorrelationBlock = nrbv,
                         columnsInCorrelationBlock = ncbv,
                         aType = aType,
                         targetAValue = targetAValue,
                         maxInterchanges = maxInterchanges,
                         searchIntensity = searchIntensity,
                         numberOfObjectives = 1,
                         objectives = list(Objective(numberOfBlocks=3,
                             blocks = list(Block(1, min(columnsInDesign, ncbv),
                                 1.0),
                                 Block(min(rowsInDesign, nrbv), 1, 1.0),
                                 Block()), corr = corrFinal))))
        } else {
            addPhase(dib,
                     newphase = Phase(rowsInSwapBlock = nrbs,
                         columnsInSwapBlock = ncbs,
                         rowsInCorrelationBlock = nrbv,
                         columnsInCorrelationBlock = ncbv,
                         aType = aType,
                         targetAValue = targetAValue,
                         maxInterchanges = maxInterchanges,
                         searchIntensity = searchIntensity,
                         numberOfObjectives = 1,
                         objectives = list(Objective(corr=corrFinal))))
        }
    }
    if (runSearch) dib <- run(dib)
    dib
}



