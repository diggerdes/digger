#' @export
subOpt <- function(dobj,rowsInSubBlock,columnsInSubBlock){
    sbrow <- dobj$.phase[[1]]$.nrbs
    sbcol <- dobj$.phase[[1]]$.ncbs
    m0 <- getInitialDesign(dobj)
    rngSd <- dobj$.iseeds
    rngSt <- dobj$.rng
    ## how many row and column blocks of sub-blocks?
    nRsect <- ceiling(dobj$.nrbd/rowsInSubBlock)
    nCsect <- ceiling(dobj$.ncbd/columnsInSubBlock)
    for (i in seq(nRsect)){
        for (j in seq(nCsect)){
            row.index <-
                seq(dobj$.nrbd)[ceiling(seq(dobj$.nrbd)/rowsInSubBlock)==i]
            col.index <-
                seq(dobj$.ncbd)[ceiling(seq(dobj$.ncbd)/columnsInSubBlock)==j]
            ## get the submatrix of original treatment numbers
            mij <- matrix(m0[row.index,col.index],length(row.index))
            subdim <- dim(mij)
            ## get the sup matrix of original replication levels
            rij <- matrix(dobj$treatment$Repeats[mij],subdim[1])
            ## create an unreplicated sub-design with 1s in position
            ## of replicated treatments in full design
            xij <- rij
            xij[rij==1] <- seq(xij[rij==1])+1
            xij[rij>1] <- 1
            ## get replication info of this dummy sub-design
            tij <- c(table(xij))
            if (max(tij)>1){
            ## now optimise the positions of replicated treatments in dummy dsgn
                sij <- matrix(dobj$iswap[row.index,col.index],length(row.index))
                dij <- corDiGGer(length(tij),subdim[1],subdim[2],
                              treatRepPerRep=tij,
                              initialDesign=xij,
                                 initialSwap=sij,
                                 rngSeeds = rngSd, rngState = rngSt)
            ## replace treatments in the optimised dummy with original treatment numbers
                mijo <- getDesign(dij)
                mijn <- mijo
            ## need to keep appropriate treatments within swapblocks
            ## this may be unnecessary!!!
                for (k in unique(c(sij))){
                    mijn[mijo==1&sij==k] <- mij[xij==1&sij==k]
                    mijn[mijo>1&sij==k] <- mij[xij!=1&sij==k]
                    m0[row.index,col.index] <- mijn
                }
            }
            rngSd <- dij$.iseeds
            rngSt <- dij$.rng
        }
    }
    dobj$dlist <- data.frame(UNIT=seq(dobj$.nrbd*dobj$.ncbd),
                             ID=dobj$treatment$ID[m0],
                             ENTRY=dobj$treatment$ENTRY[m0],
                             ROW=c(row(m0)),
                             RANGE=c(col(m0)),
                             REP=rep(1,dobj$.nrbd*dobj$.ncbd),
                             TRT=c(m0))
    list(dlist=dobj$dlist,
         dmat=m0)
}
