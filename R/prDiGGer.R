## prDiGGer
## TargetGroup should be 1 or 2 and is the group with unreplicated entries
## The function creates a block design of reduced size for the
## replicated entries and then augments the design with unreplicated entries
## to give the full-size design
## The smallest block in the block sequence - the target block - is
## spatially re-arranged,
## for overall correlation betweenRowCorr, betweenColumnCorr
## splitOpt option added for designs bigger than 1500 plots
## when runSearch = TRUE, calls subOpt
#' @export
prDiGGer <- function(numberOfTreatments,
                     rowsInDesign,
                     columnsInDesign,
                     blockSequence = NULL,
                     betweenRowCorrModel="AR",
                     betweenRowCorr=0.5,
                     betweenColumnCorrModel="AR",
                     betweenColumnCorr=0.5,
                     treatName = NULL,
                     treatNumber = NULL,
                     treatRepPerRep = NULL,
                     treatGroup = NULL,
                     maxInterchanges = 20000,
                     targetGroup=1,
                     runSearch = FALSE,
                     splitOpt = NULL,
                     rngSeeds=NULL
                     ){
    ## checks

    if (is.na(rowsInDesign)) stop("rowsInDesign must be given")
    if (is.na(columnsInDesign)) stop("columnsInDesign must be given")
    if (is.na(numberOfTreatments)) stop("numberOfTreatments must be given")
    if (is.null(treatRepPerRep)) stop("treatRepPerRep must be given")
    if (sum(treatRepPerRep) != rowsInDesign*columnsInDesign)
        stop("Treatment repeats do not equal number of plots in design")
    if (is.null(blockSequence)){
        stop("Blocking sequence must be specified for prDiGGer")
    } else {
        mbs <- matrix(unlist(blockSequence), ncol=2, byrow=TRUE)
        rowsInBlockSequence = mbs[,1]
        columnsInBlockSequence = mbs[,2]
    }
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
    ## calculate the number of replicated plots
    nrp <- sum(treatRepPerRep[treatRepPerRep>1])
    ## target blocks are the smallest blocks in the blocking sequence
    ## how many target blocks?
    nrtb <- rev(rowsInBlockSequence)[1]     ## no.of.rows in a target block
    nctb <- rev(columnsInBlockSequence)[1]  ## no.of.cols in a target block
    ntrb <- ceiling(rowsInDesign/nrtb)      ## no.of target blocks in a column
    ntcb <- ceiling(columnsInDesign/nctb)   ## no.of target blocks in a row
    ntb <- ntrb*ntcb                        ## no.of target blocks
    ## a target block will have replicated entries augmented by unreplicated
    ## how many plots in the target block are occupied by replicated trts?
    reptb <- ceiling(nrp/ntb)
    ## first optimise placement of rep'd treatments into blocks
    ## reducing the size of blocks to be each reptb in size
    nrrd <- reptb*ntrb                      ## rows in reduced rep'd design
    ncrd <- ntcb                            ## cols in reduced rep'd design
    ## dummy plots may be needed to complete the rep'd design
    ndummy <- nrrd*ncrd - nrp
    ## there may be 3 treatment types in the reduced design
    ## checks, tests, dummy - how many of each?
    nttr <- treatRepPerRep[treatRepPerRep>1 &
                               treatGroup==targetGroup] ## no.of reps of each rep'd test treatment
    ntt <- length(nttr)                    ## no.of test treatments that are rep'd
    nttp <- sum(nttr)                      ## no.of plots with rep'd test treatments
    nctr <- treatRepPerRep[treatRepPerRep>1&treatGroup!=targetGroup] ## no.of reps of each rep'd check treatment
    nct <- length(nctr)                    ## no.of check treatments that are rep'd
    nctp <- sum(nctr)                      ## no.of plots with rep'd check treatments
    ntrep0 <- c(nttp,nctp,ndummy)          ## no.treats of each type in rep'd design
    rtrep <- ntrep0[ntrep0>0]              ## no.of reps of treatment types present
    ntype <- length(rtrep)                 ## no.of treatment types present
    ## use the same blocking sequence in reduced design as in full design
    bsr <- lapply(blockSequence,function(x, n1, r1, n2, c1)
        {c(ceiling(n1/ceiling(r1/x[1])), ceiling(n2/ceiling(c1/x[2])))},
                  n1=nrrd, r1=rowsInDesign, n2=ncrd, c1=columnsInDesign)
    ribsr <- ceiling(nrrd/ceiling(rowsInDesign/rowsInBlockSequence))    ## ribs reduced
    cibsr <- ceiling(ncrd/ceiling(columnsInDesign/columnsInBlockSequence)) ## cibs reduced
    ## allocate treatment types to blocks if more than one treatment type
    mrt <- matrix(1,nrrd,ncrd)            ## matrix of treatment types if ntype==1
    nblkf <- length(ribsr) ## 161215
#    if (ndummy>0 & ntype>2){         ## 290818
#      rtgrp <- c(rep(1, ntype-1),2)
#      raType <- 'A11'
#    } else {
#      rtgrp <- NULL
#      raType <- 'A++'
#    }

    if (ntype > 1){
        dtt <- corDiGGer(ntype, nrrd, ncrd, treatRepPerRep=rtrep,
#                         treatGroup = rtgrp,
                         blockSequence = bsr,
                         spatial = FALSE, rowColumn = FALSE,
                         maxInterchanges = maxInterchanges,
                         rngSeeds=rngSeeds, rngState=rng,
                         runSearch = FALSE, aType = 'A++')
#        for (iphs in seq(length(dtt$ddphase))){ ##290818
#          setAType(dtt, iphs, raType)
#        }
        dtt <- run(dtt)
        mrt <- getDesign(dtt)
        rng <- dtt$.rng
    } else {
        ## ntype == 1 options
    }

    ## treatment types are distributed to blocks in the design
    srt <- mrt
    if (ndummy > 0) mrt[srt == ntype] <- 0
    ## number of replicated test treatments ntt
    if (ntt>0){
        ri <- ranmar(length(rep(seq(ntt),nttr)), rng)
        mrt[srt==1] <- rep(seq(ntt),nttr)[order(ri$rvec)]  ## first design numbers are rep'd tests
        rng <- ri$rng
        if (nct>0){
            ri <- ranmar(length(rep(seq(nct),nctr)), rng)
            mrt[srt==2] <- rep(seq(nct),nctr)[order(ri$rvec)]+ntt ##2nd design no.s checks
            rng <- ri$rng
        }
    } else {
        ri <- ranmar(length(rep(seq(nct),nctr)), rng)
        mrt[srt==1] <- rep(seq(nct),nctr)[order(ri$rvec)]
        rng <- ri$rng
    }
    ## now call DiGGer to optimise replicated entries in reduced design
    trepr <- c(table(mrt[mrt!=0]))
    rtrt <- ntt+nct
    if (rtrt == 1){
        mrto <- mrt  ## ??
    } else {
        drt <- corDiGGer(rtrt, nrrd, ncrd, treatRepPerRep=trepr,
                         initialDesign = mrt, initialSwap = srt,
                         blockSequence = bsr,
                         spatial = FALSE, rowColumn = FALSE,
                         rngState=rng)
##        for (i in seq(nblkf)){
##            phsi <- getPhase(dtt, i)
##            addPhase(drt, phsi)
##        }
##        drt <- run(drt)
        mrto <- getDesign(drt)
        rngS <- drt$.rng
    }
    mrto[mrto == 0] <- rtrt + 1
    trtno <- c(seq(treatRepPerRep)[treatRepPerRep>1&treatGroup==1],
               seq(treatRepPerRep)[treatRepPerRep>1&treatGroup!=1],
               0)
    mrtf <- matrix(trtno[mrto],nrrd)
    # substitute the reduced design back into the full design
    mfull <- matrix(0,rowsInDesign, columnsInDesign)
    fblockid <- findblks(rowsInDesign, columnsInDesign, nrtb, nctb)
    tblockid <- findblks(nrrd, ncrd, reptb, 1)
    for (i in seq(ntrb*ntcb)){
        tmp <- mfull[fblockid==i]
        tmp[seq(reptb)] <- mrtf[tblockid==i]
        mfull[fblockid==i] <- tmp
    }
    ## allocate a randomisation of the unreplicated lines
    utrt <- seq(treatRepPerRep)[treatRepPerRep==1]
    ri <- ranmar(length(utrt), rng)
    mfull[mfull==0] <- utrt[order(ri$rvec)]
    rng <- ri$rng
    # randomise within target blocks
    for (i in seq(ntrb*ntcb)){
        ri <- ranmar(length(mfull[fblockid==i]), rng)
        mfull[fblockid==i] <- mfull[fblockid==i][order(ri$rvec)]
        rng <- ri$rng
    }
    # set up the DiGGer search over the full design
    dfull <- DiGGer(numberOfTreatments,
                    rowsInDesign, columnsInDesign,
                    treatRepPerRep = treatRepPerRep,
                    treatGroup = treatGroup,
                    treatName = treatName,
                    treatNumber = treatNumber,
                    initialDesign = mfull,
                    initialSwap = c(nrtb, nctb),
                    rngState=rng)
    c1 <- Correlation(betweenRowCorrModel,
                      betweenRowCorr,
                      betweenColumnCorrModel,
                      betweenColumnCorr,
                      1.0)
    addPhase(dfull,
             newphase=Phase(rowsInSwapBlock=nrtb,
             columnsInSwapBlock=nctb,
             rowsInCorrelationBlock=rowsInDesign,
             columnsInCorrelationBlock=columnsInDesign,
             maxInterchanges=maxInterchanges,
             objectives=list(Objective(numberOfBlocks=3,
             blocks=list(Block(1,columnsInDesign,1.0),
             Block(rowsInDesign,1,1.0), Block()),
             corr=c1))))
    if (targetGroup == 1) setAType(dfull, 1, "A11")
    if (targetGroup == 2) setAType(dfull, 1, "A22")
    setSeeds(dfull, rngSeeds[1], rngSeeds[2])
    if (runSearch){
        if (is.null(splitOpt)){
            dfull <- run(dfull)
        } else {
            if (length(splitOpt) != 2) {
                print("#######################################")
		print("# Dimension pair expected in splitOpt #")
                print("# Final search has not yet been run   #")
                print("#######################################")
            } else {
                if (rowsInDesign %% splitOpt[1] != 0 |
                    columnsInDesign %% splitOpt[2] != 0) {
                    print("#######################################")
                    print("# splitOpt blocks must tile evenly    #")
                    print("# Final search has not yet been run   #")
                    print("#######################################")
                } else {
                    dfull <- subOpt(dfull, splitOpt[1], splitOpt[2])
                }
            }
        }
    } else {
        print("#####################################")
        print("# Final search has not yet been run #")
        print("#####################################")
    }
    dfull
}


