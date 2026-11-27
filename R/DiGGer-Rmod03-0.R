#' @export
setConstructorS3("DiGGer",
                 function(numberOfTreatments = 18,
                          rowsInDesign = 18,
                          columnsInDesign = 3,
                          rowsInReplicate = NULL,
                          columnsInReplicate = NULL,
                          treatName = NULL,
                          treatNumber = NULL,
                          treatRepPerRep = NULL,
                          treatGroup = NULL,
                          treatType = "FIXED",
                          treatVarianceRatio = -1,
                          initialDesign = NULL,
                          initialSwap = NULL,
                          rngSeeds = NULL,
                          rngState = NULL){
## This is what is needed to set up
##    - the RNG
##    - an initial design
##    - treatment dataframe
##    - fieldbook list (RCBD or CRD)
## copy in 'GenerateInitialDesign' and save as DiGGer object
                     nmissing <- 0
                     if (!is.numeric(numberOfTreatments) |
                                     length(numberOfTreatments) != 1)
                         stop('numberOfTreatments must be an integer')
                     if (is.null(treatName)) {
                         treatName <- paste('V', seq(numberOfTreatments), sep = "")
                     } else {
                         if (length(treatName) != numberOfTreatments)
                             stop('Length of treatName not equal to numberOfTreatments.')
                     }
                     ## check that treatNumber supplied
                     if (is.null(treatNumber)) {
                         treatNumber <- seq(numberOfTreatments)
                     } else {
                         if (length(treatNumber) != numberOfTreatments)
                             stop('Length of treatNumber not equal to numberOfTreatments.')
                     }
                     ## check that trep supplied
                     if (is.null(treatRepPerRep)){
                         treatRepPerRep <- rep(1, numberOfTreatments)
                     } else if (length(treatRepPerRep) == 1){
                         treatRepPerRep <-
                             rep(treatRepPerRep, numberOfTreatments)
                     } else {
                         if (length(treatRepPerRep) != numberOfTreatments)
                             stop('treatRepPerRep not specified for each treatment.')
                     }
                     ## check that treatGroup supplied, default equal to trep
                     if (is.null(treatGroup)){
                         treatGroup <-
                             as.numeric(factor(treatRepPerRep))
                     } else {
                         if (length(treatGroup) != numberOfTreatments)
                             stop('treatGroup not specified for each treatment.')
                     }
                     treatment <- data.frame(ID = treatName,
                                             ENTRY = treatNumber,
                                             Repeats = treatRepPerRep,
                                             Group = treatGroup, stringsAsFactors=FALSE)
                     if (is.null(rowsInReplicate))
                         rowsInReplicate <- rowsInDesign
                     if (is.null(columnsInReplicate))
                         columnsInReplicate <- columnsInDesign
                     if (rowsInDesign * columnsInDesign > 1500){
                         print('###   Design too large   ###')
                         print('### more than 1500 plots ###')
                     }
                     if (rowsInDesign %% rowsInReplicate != 0)
                         stop('rowsInDesign must be a multiple of rowsInReplicate')
                     if (columnsInDesign %% columnsInReplicate != 0)
                         stop('columnsInDesign must be a multiple of columnsInReplicate')
                     if (numberOfTreatments >= 1500){
                         print('### Too many treatments   ###')
                         print('### max. 1500             ###')
                     }
                     if (length(table(treatGroup)) > 200 )
                         stop ('there must be no more than 200 groups')
                     if (is.null(rngState)){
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
                     } else {
                         rng <- rngState
                     }
                     if (!is.null(initialDesign)){
                         ## check on missing values
                         nmissing <- length(initialDesign[initialDesign==0])
                         if (((rowsInReplicate * columnsInReplicate) - nmissing) %% sum(treatRepPerRep) != 0)
                             stop('units per rep must be a multiple of treatRepPerRep')

                         if (length(initialDesign) !=
                             rowsInDesign * columnsInDesign)
                             stop('initialDesign must have rowsInDesign*columnsInDesign values')
                         itab <- table(initialDesign)
                         if (nmissing > 0)
                             itab <- itab[-1]
                         if (length(table(itab / treatRepPerRep)) != 1)
                             stop('initialDesign mis-match with treatRepPerRep')
                         if (any(dim(initialDesign) != c(rowsInDesign, columnsInDesign)))
                             stop('initialDesign is not a rowsInDesign by columnsInDesign matrix')
                     } else {
                         d0 <- generateInitialDesign(numberOfTreatments, rowsInDesign, columnsInDesign,
                                      rowsInReplicate, columnsInReplicate, treatRepPerRep, rngState = rng)
                         initialDesign <- d0$initialDesign
                         rng <- d0$rngState
                         ##
                         if ((rowsInReplicate * columnsInReplicate) %% sum(treatRepPerRep) != 0)
                             stop('units per rep must be a multiple of treatRepPerRep')
                     }
                     if (!is.null(initialSwap)){
                         if (length(initialSwap) == 2){
                             initialSwap <- findblks(rowsInDesign,
                                                     columnsInDesign,
                                                     initialSwap[1],
                                                     initialSwap[2])
                         } else if (length(initialSwap) !=
                                    rowsInDesign * columnsInDesign)
                             stop('initialSwap must have rowsInDesign * columnsInDesign values')
                         if (any(dim(initialSwap) !=
                                 c(rowsInDesign, columnsInDesign)))
                             stop('initialSwap is not a rowsInDesign by columnsInDesign matrix')
                         if (is.null(initialDesign))
                             stop('initialDesign must be present if initialSwap is supplied')
                     } else {
                         initialSwap <- findblks(rowsInDesign, columnsInDesign,
                                                 rowsInReplicate, columnsInReplicate)
                     }
                     ides <- initialDesign
                     if (nmissing > 0){
                         ides[ides == 0] <- numberOfTreatments + 1
                         treatment[numberOfTreatments+1,] <- c('BLANK',0,0,0)
                     }
                     dlist <- data.frame(UNIT = seq(along=ides),
                                         ID = treatment$ID[c(ides)],
                                         ENTRY = treatment$ENTRY[c(ides)],
                                         Repeats = treatment$Repeats[c(ides)],
                                         GrpCode = treatment$Group[c(ides)],
                                         Initial = c(ides),
                                         REP = c(findblks(rowsInDesign, columnsInDesign,
                                         rowsInReplicate, columnsInReplicate)),
                                         ROW = rep(seq(rowsInDesign), columnsInDesign),
                                         COL = rep(seq(columnsInDesign),
                                         each = rowsInDesign))
                     ddphase <- vector(length=0,mode='list')
                     extend(Object(),"DiGGer",
                            .iseeds=rngSeeds,
                            .ntrt=numberOfTreatments,
                            .tgamma=treatVarianceRatio,
                            .nrbd=rowsInDesign,
                            .ncbd=columnsInDesign,
                            .nrbr=rowsInReplicate,
                            .ncbr=columnsInReplicate,
                            .nphase=0,
                            .phase=list(),
                            .rng=rng,
                            .dlist=dlist,
                            idsgn=initialDesign,
                            iswap=initialSwap,
                            treatment=treatment,
                            ddphase=ddphase,
                            errcode=0
                            )
                 })
##############################################################
#' @export
setMethodS3("print","DiGGer",function(this,option="search",
                                      file=NULL,...){
  ### Print options for DiGGer:
  ### search - to screen - search scheme summary
  ###        - to file   - DiGGer .in file, .din .swp .trt .sum
  ###
  ###
  if (is.null(file)){
    if (option == "search" | option == "all"){
      cat('INITIALISE:\n')
      cat(sprintf('Seeds %i %i\n',this$.iseeds[1],this$.iseeds[2]))
      if (this$.tgamma<=0){
        cat(sprintf('Treatments %i Fixed\n',this$.ntrt))
      }else{
        cat(sprintf('Treatments %i Random TGamma %f\n',this$.ntrt,
                    this$.tgamma))
      }
      cat(sprintf('Layout, Dsgn %i x %i, Rep %i x %i\n',
                  this$.nrbd,this$.ncbd,this$.nrbr,this$.ncbr))
      if (this$.nphase > 0){
          for (i in seq(this$.nphase)){
#        this$.phase[[i]]$.phaseid <- paste(i)
              print(this$.phase[[i]],phaseid=paste(i))
          }
      }
      if (this$.nrbr*this$.ncbr<this$.nrbd*this$.ncbd){
          bstring <- "REP"
      } else {
          bstring <- ""
      }
      if (this$.nphase > 0){
          for (i in seq(this$.nphase)){
              if (!is.null(this$ddphase[[i]])){
                  cat("\nDiGGer Search Result\n====================\n\n")
                  pi <- this$.phase[[i]]
                  cat(sprintf("After %8i  interchanges\n",
                              this$ddphase[[i]]$lastImprovement))
                  cat(sprintf("   of %8i:\n\n",pi$.maxint))
                  cat(sprintf("%19s AMeasure    Weight\n",pi$.atype))
                  nobj <- pi$.nobj
                  cat(sprintf("      Phase %i :%13.6f\n",
                              i,this$ddphase[[i]]$aMeasures[nobj+1]))
                  for (j in seq(pi$.nobj)){
                      pioj <- this$.phase[[i]]$.objve[[j]]
                      cat(sprintf("  Objective %i%i:%13.6f %9.6f\n",
                                  i,j,this$ddphase[[i]]$aMeasures[j],
                                  pioj$.weight))
                      nblk <- pioj$.nblk
                      if (nblk>0){
                          for (k in seq(nblk)){
                              blkid <- paste("B",i,j,k,sep="")
      ### check whether this block factor == ROW or RANGE
                              piojbk <- getBlock(this,i,j,k)
                              if (piojbk$.nrpb==this$.nrbd&piojbk$.ncpb==1)
                                  blkid <- "RANGE"
                              if (piojbk$.nrpb==1&piojbk$.ncpb==this$.ncbd)
                                  blkid <- "ROW"
                              if (piojbk$.nrpb==1&piojbk$.ncpb==1)
                                  blkid <- "ERROR"
##                              if (this$.nphase>i){
                              if (bstring==""){
                                  bstring <- blkid
                              } else {
                                  bstring <- paste(bstring,blkid,sep="+")
                              }
##                              }
                          }
                      }
                  }
                  cat("\n\n")
              }
          }
      }else {
          cat("\nDiGGer initialised, Search not set\n\n")
      }
      if (this$.nphase > 0){
          if (this$errcode==0&is.null(this$ddphase[[1]])){
              cat("\nSearch not yet run.\n\n")
          } else if (this$errcode>0){
              getError(this)
          } else {
              cat(sprintf("  Random Model: random=~%s\n\n",bstring))
              getError(this)
          }
      }
      if (option=="all"){
        tmp <- list(idsgn=this$idsgn,
                    iswap=this$iswap,
                    treatment=this$treatment,
##                    add.row=this$add.row,
##                    add.col=this$add.col
                    )
        print(tmp)
      }
    } else if (option=="idsgn"){
      print(this$idsgn)
    } else if (option=="iswap"){
      print(this$iswap)
    } else if (option=="treatment"){
      print(this$treatment)
    } else if (option=="summary"){
      summary(this)
    } else if (option=="list"){
      ### adjust treatment info for BLANK
      trt <- rbind(this$treatment,c("BLANK",0,0,0))
      nphase <- this$.nphase
      if (!is.null(this$ddphase[[nphase]]$design)){
          dsgn <- this$ddphase[[nphase]]$design
          dsgn[dsgn==0] <- this$.ntrt+1
          rmat <- findblks(this$.nrbd,this$.ncbd,this$.nrbr,this$.ncbr)
          blocklst <- getBlock(this,allblocks=TRUE)
      ### get rid of row col error blocks for listing
          tstu <- cbind(seq(dim(blocklst)[1]),c(row(dsgn)),
                        c(col(dsgn)),c(rmat))
          for (bi in seq(4)){
              if (dim(blocklst)[2]>0){
                  tvec <- tstu[,bi]
                  drop <- seq(dim(blocklst)[2])[apply(blocklst,2,
                                                      function(x,tst){
                                                          all(x==tst)},tvec)]
                  if (length(drop)>0) {
                      bid <- dimnames(blocklst)[[2]][-drop]
                      blocklst <- cbind(blocklst[,-drop])
                      dimnames(blocklst) <- list(NULL,bid)
                  }
              }
          }
##          if (this$add.col){
##              dsgn <- dsgn[,-1]
##              rmat <- rmat[,-1]
##              blocklst <- blocklst[-seq(this$.nrbd),]
##          }
##          if (this$add.row){
##              dsgn <- dsgn[-1,]
##              rmat <- rmat[-1,]
##              blocklst <- blocklst[-seq(1,dim(blocklst)[1],
##                                        this$.nrbd),]
##          }
          dlist <- data.frame(UNIT=seq(dsgn),ID=trt$ID[dsgn],
                              ENTRY=trt$ENTRY[dsgn],
                              ROW=c(row(dsgn)),RANGE=c(col(dsgn)),
                              REP=c(rmat),TRT=c(dsgn))
          if (dim(blocklst)[2]>0) dlist <- cbind(dlist,blocklst)
          dlist
      } else{
          cat("Run DiGGer search before using 'list' option to 'print'.\n")
      }
    } else {
      cat("Unknown print option use 'search','idsgn','iswap','treatment', 'summary' or 'all'.\n")
    }
  } else { #print to file
    filebasename <- strsplit(file,'[.]')[[1]][1]
#    filebasename <- strsplit(file,'[.]in')[[1]][1]
    if (option=='search'){
      infile <- paste(filebasename,".in",sep="")
      printDiGGer(this,infile)
    } else if (option=="idsgn"){
      dinfile <- paste(filebasename,".din",sep="")
      write.matrix(this$idsgn,dinfile)
    } else if (option=="iswap"){
      swpfile <- paste(filebasename,".swp",sep="")
      write.matrix(this$iswap,swpfile)
    } else if (option=="treatment") {
      trtfile <- paste(filebasename,".trt",sep="")
      tmp <- this$treatment
      names(tmp)[1] <- "#Name"
      write.matrix(format(tmp,justify="left"),trtfile)
    } else if (option=="summary") {
      sumfile <- paste(filebasename,".sum",sep="")
      sink(sumfile)
      summary(this)
      sink()
    } else if (option=="list"){
      lstfile <- paste(filebasename,".lst",sep="")
### adjust treatment info for BLANK
      trt <- rbind(this$treatment,c("BLANK",0,0,0))
      nphase <- this$.nphase
      if (!is.null(this$ddphase[[nphase]]$design)){
          dsgn <- this$ddphase[[nphase]]$design
          if (!is.null(dsgn)){
              dsgn[dsgn==0] <- this$.ntrt+1
              rmat <- findblks(this$.nrbd,this$.ncbd,this$.nrbr,this$.ncbr)
              blocklst <- getBlock(this,allblocks=TRUE)
### get rid of row col error blocks for listing
              tstu <- cbind(seq(dim(blocklst)[1]),c(row(dsgn)),
                            c(col(dsgn)),c(rmat))
              for (bi in seq(4)){
                  if (dim(blocklst)[2]>0){
                      tvec <- tstu[,bi]
                      drop <- seq(dim(blocklst)[2])[apply(blocklst,2,
                                                          function(x,tst){
                                                              all(x==tst)},tvec)]
                      if (length(drop)>0) blocklst <- cbind(blocklst[,-drop])
                  }
              }
##               if (this$add.col){
##                   dsgn <- dsgn[,-1]
##                   rmat <- rmat[,-1]
##                   blocklst <- blocklst[-seq(this$.nrbd),]
##               }
##               if (this$add.row){
##                   dsgn <- dsgn[-1,]
##                   rmat <- rmat[-1,]
##                   blocklst <- blocklst[-seq(1,dim(blocklst)[1],
##                                             this$.nrbd),]
##               }
              dlist <- data.frame(UNIT=seq(dsgn),ID=trt$ID[dsgn],
                                  ENTRY=trt[dsgn],
                                  ROW=c(row(dsgn)),RANGE=c(col(dsgn)),
                                  REP=c(rmat),TRT=c(dsgn))
              if (dim(blocklst)[2]>0) dlist <- cbind(dlist,blocklst)
              write.matrix(format(dlist,justify="left"),lstfile)
          } else {
              cat("Run DiGGer search before using 'list' option to 'print'.\n")
          }
      }
    } else if (option=="all"){
      print(this,option="search",file=file)
      print(this,option="iswap",file=file)
      print(this,option="idsgn",file=file)
      print(this,option="treatment",file=file)
      print(this,option="list",file=file)
      print(this,option="summary",file=file)
    } else {
      print("Unknown print option\n use 'search', 'idsgn', 'iswap', 'treatment', 'list', 'summary' or 'all'\n")
    }
  }
})
##############################################################
##############################################################
#' @export
setMethodS3("setCorrelation","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,
                     rowModel="AR",rowParameter=0.5,
                     columnModel="AR",columnParameter=0.5,
                     spatialVarianceRatio=1.0,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              setCorrelation(pioj,rowModel=rowModel,
                             rowParameter=rowParameter,
                             columnModel=columnModel,
                             columnParameter=columnParameter,
                             spatialVarianceRatio=spatialVarianceRatio)
         })
##############################################################
#' @export
setMethodS3("getCorrelation","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              getCorrelation(pioj,...)
         })
##############################################################
#' @export
setMethodS3("getBlock","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,blockNo=1,
                     allBlocks=FALSE, ...){
              if (!allBlocks){
                pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
                getBlock(pioj,blockNo,...)
              } else {
                blk <- list()
                total.blocks <- 0
                for (i in seq(this$.nphase)){
                  for (j in seq(this$.phase[[i]]$.nobj)){
                    pioj <- this$.phase[[i]]$.objve[[j]]
                    if (pioj$.nblk>0){
                      total.blocks <- total.blocks+1
                      for (k in seq(pioj$.nblk)){
                        blkid <- paste(i,j,k,sep="")
                        piojbk <- pioj$.blk[[k]]
                        mat0 <- findblks(this$.nrbd,this$.ncbd,
                                         piojbk$.nrpb,piojbk$.ncpb)
                        blk[[paste("B",blkid,sep="")]] <- c(mat0)
                      }
                    }
                  }
                }
                if (total.blocks>0){
                  sapply(blk,cbind)
                } else {
                  cbind(seq(this$.nrbd*this$.ncbd))
                }
              }
            })
##############################################################
#' @export
setMethodS3("setBlock","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,blockNo=1,
                     rowsInBlock=1,columnsInBlock=1,
                     blockVarianceRatio=0.1,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              setBlock(pioj,blockNo,rowsInBlock,columnsInBlock,
                       blockVarianceRatio)
            })
##############################################################
#' @export
setMethodS3("addBlock","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,newBlock=Block(),...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              addBlock(pioj,newBlock)
            })
##############################################################
#' @export
setMethodS3("deleteBlock","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,blockNo=1,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              deleteBlock(pioj,blockNo)
            })
##############################################################
#' @export
setMethodS3("getSeeds","DiGGer",function(this,...){
  this$.iseeds
})
##############################################################
#' @export
setMethodS3("setSeeds","DiGGer",function(this,s1=-1,s2=-1,...){
  if (s1<0|s1>31328) s1 <- -1
  if (s2<0|s2>30081) s2 <- -1
  this$.iseeds <- c(s1,s2)
})
##############################################################
#' @export
setMethodS3("getNumberOfTreatments","DiGGer",function(this,...){
  this$.ntrt
})
##############################################################
#' @export
setMethodS3("getTreatVarianceRatio","DiGGer",function(this,...){
  this$.tgamma
})
##############################################################
#' @export
setMethodS3("setTreatVarianceRatio","DiGGer",
            function(this,treatVarianceRatio=-1,...){
  this$.tgamma <- treatVarianceRatio
})
##############################################################
#' @export
setMethodS3("getDesignLayout","DiGGer",function(this,...){
  out <- c(this$.nrbd,this$.ncbd)
  names(out) <- c("rowsInDesign","columnsInDesign")
  out
})
##############################################################
#' @export
setMethodS3("getReplicateLayout","DiGGer",function(this,...){
  out <- c(this$.nrbr,this$.ncbr)
  names(out) <- c("rowsInReplicate","columnsInReplicate")
  out
})
##############################################################
#' @export
setMethodS3("getNumberOfSearchPhases","DiGGer",function(this,...){
  this$.nphase
})
##############################################################
#' @export
setMethodS3("getPhase","DiGGer",function(this,phaseNo=1,...){
  this$.phase[[phaseNo]]
})
##############################################################
#' @export
setMethodS3("setPhase","DiGGer",
            function(this,phaseNo=1,...){
  if (phaseNo>this$.nphase){
    cat("Use addPhase to add a new phase to a search\n")
  } else if(phaseNo<1){
    cat(sprintf("Phase %i does not exist\n"))
  } else {
    this$.phase[[phaseNo]] <- Phase()
  }
})
##############################################################
#' @export
setMethodS3("addPhase","DiGGer",function(this,newphase=Phase(),...){
  phaseNo <- this$.nphase+1
  this$.nphase <- phaseNo
  this$ddphase <- vector(length=phaseNo,mode="list")
  this$.phase[[phaseNo]] <- newphase
})
##############################################################
#' @export
setMethodS3("deletePhase","DiGGer",function(this,phaseNo=1,...){
  if (this$.nphase==1){
    cat("Cannot delete the only search phase,\n use setPhase to modify it\n")
  } else {
    this$.nphase <- this$.nphase-1
    this$.phase <- this$.phase[-phaseNo]
  }
})
##############################################################
#' @export
setMethodS3("getObjective","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              pioj$.objectiveid <- paste(phaseNo,objectiveNo,sep="")
              pioj
            })
##############################################################
#' @export
setMethodS3("setObjective","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,...){
              pi <- this$.phase[[phaseNo]]
              setObjective(pi,objectiveNo,...)
            })
##############################################################
#' @export
setMethodS3("addObjective","DiGGer",
            function(this,phaseNo=1,newObjective=Objective(),...){
              pi <- this$.phase[[phaseNo]]
              newObjective$.objectiveid <-
                paste(phaseNo,this$.phase[[phaseNo]]$.nobj+1,
                      sep="")
              addObjective(pi,newObjective,...)
            })
##############################################################
#' @export
setMethodS3("deleteObjective","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,...){
              pi <- this$.phase[[phaseNo]]
              deleteObjective(pi,objectiveNo)
            })
##############################################################
#' @export
setMethodS3("getSwapBlock","DiGGer",
            function(this,phaseNo=1,...){
              pi <- this$.phase[[phaseNo]]
              getSwapBlock(pi)
            })
##############################################################
#' @export
setMethodS3("setSwapBlock","DiGGer",
            function(this,phaseNo=1,rowsInSwapBlock,
                     columnsInSwapBlock,...){
              setSwapBlock(this$.phase[[phaseNo]],
                           rowsInSwapBlock,
                           columnsInSwapBlock,...)
            })
##############################################################
#' @export
setMethodS3("getCorrelationBlock","DiGGer",
            function(this,phaseNo=1,...){
              pi <- this$.phase[[phaseNo]]
              getCorrelationBlock(pi)
            })
##############################################################
#' @export
setMethodS3("setCorrelationBlock","DiGGer",
            function(this,phaseNo=1,rowsInCorrelationBlock,
                     columnsInCorrelationBlock,...){
              pi <- this$.phase[[phaseNo]]
              setCorrelationBlock(pi,rowsInCorrelationBlock,
                                  columnsInCorrelationBlock)
            })
##############################################################
#' @export
setMethodS3("getAType","DiGGer",function(this,phaseNo=1,...){
  pi <- this$.phase[[phaseNo]]
  pi$.atype
})
##############################################################
#' @export
setMethodS3("setAType","DiGGer",function(this,phaseNo=1,
                                         aType="A++",...){
  pi <- this$.phase[[phaseNo]]
  setAType(pi,aType)
})
##############################################################
#' @export
setMethodS3("getTargetAValue","DiGGer",
            function(this,phaseNo=1,...){
              pi <- this$.phase[[phaseNo]]
              pi$.targa
            })
##############################################################
#' @export
setMethodS3("setTargetAValue","DiGGer",
            function(this,phaseNo=1,targetAValue=0.0,...){
              pi <- this$.phase[[phaseNo]]
              setTargetAValue(pi,targetAValue)
            })
##############################################################
#' @export
setMethodS3("getMaxInterchanges","DiGGer",
            function(this,phaseNo=1,...){
              pi <- this$.phase[[phaseNo]]
              pi$.maxint
            })
##############################################################
#' @export
setMethodS3("setMaxInterchanges","DiGGer",
            function(this,phaseNo=1,
                     maxInterchanges=100000,...){
              pi <- this$.phase[[phaseNo]]
              setMaxInterchanges(pi,maxInterchanges)
            })
##############################################################
#' @export
setMethodS3("getSearchIntensity","DiGGer",
            function(this,phaseNo=1,...){
              pi <- this$.phase[[phaseNo]]
              pi$.srchint
            })
##############################################################
#' @export
setMethodS3("setSearchIntensity","DiGGer",
            function(this,phaseNo=1,searchIntensity=100,...){
              pi <- this$.phase[[phaseNo]]
              setSearchIntensity(pi,searchIntensity)
            })
##############################################################
#' @export
setMethodS3("getNumberOfObjectives","DiGGer",
            function(this,phaseNo=1,...){
              pi <- this$.phase[[phaseNo]]
              pi$.nobj
            })
##############################################################
#' @export
setMethodS3("getNumberOfBlocks","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              getNumberOfBlocks(pioj)
            })
##############################################################
#' @export
setMethodS3("getObjectiveWeight","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              pioj$.weight
            })
##############################################################
#' @export
setMethodS3("setObjectiveWeight","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,
                     objectiveWeight=1.0,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              setObjectiveWeight(pioj,objectiveWeight)
            })
##############################################################
#' @export
setMethodS3("getLinearCovariate","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              pioj$.lincov
})
####################################################################
#' @export
setMethodS3("setLinearCovariate","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,
                     linearCovariate="NONE",...){
              pioj <- this$.phase[[phaseNo]]$.objve[[objectiveNo]]
              setLinearCovariate(pioj,linearCovariate)
            })
####################################################################
#' @export
setMethodS3("summary","DiGGer",function(this,...){
    print(this,...)
})
#  if (is.null(this$ddphase[[1]])){
#      print(this)
#      if (this$errcode==0){
#          cat("\nSearch not yet run:\n\n")
#      } else {
#          getError(this)
#      }
#  } else {
#    print(this)
#    cat("\n\n")
#    if (this$.nrbr*this$.ncbr<this$.nrbd*this$.ncbd){
#      bstring <- "REP"
#    } else {
#      bstring <- ""
#    }
#    cat("\nDiGGer Search Result\n====================\n\n")
#    for (i in seq(this$.nphase)){
#      pi <- this$.phase[[i]]
#      cat(sprintf("After %8i  interchanges\n",
#                  this$ddphase[[i]]$lastImprovement))
#      cat(sprintf("   of %8i:\n\n",pi$.maxint))
#      cat(sprintf("%19s AMeasure    Weight\n",pi$.atype))
#      nobj <- pi$.nobj
#      cat(sprintf("      Phase %i :%13.6f\n",
#                  i,this$ddphase[[i]]$aMeasures[nobj+1]))
#      for (j in seq(pi$.nobj)){
#        pioj <- this$.phase[[i]]$.objve[[j]]
#        cat(sprintf("  Objective %i%i:%13.6f %9.6f\n",
#                    i,j,this$ddphase[[i]]$aMeasures[j],
#                    pioj$.weight))
#        nblk <- pioj$.nblk
#        for (k in seq(nblk)){
#          blkid <- paste("B",i,j,k,sep="")
#          ### check whether this block factor == ROW or RANGE
#          piojbk <- getBlock(this,i,j,k)
#          if (piojbk$.nrpb==this$.nrbd&piojbk$.ncpb==1)
#            blkid <- "RANGE"
#          if (piojbk$.nrpb==1&piojbk$.ncpb==this$.ncbd)
#            blkid <- "ROW"
#          if (this$.nphase>i){
#            if (bstring==""){
#              bstring <- blkid
#            } else {
#              bstring <- paste(bstring,blkid,sep="+")
#            }
#          }
#        }
#      }
#      cat("\n\n")
#    }
#    cat(sprintf("  Random Model: random=~%s\n\n",bstring))
#    getError(this)
#  }
#})
####################################################################
#' @export
setMethodS3("plot","DiGGer",
            function(this,option="design",bwidth=3,bcolour=4,
                     new=TRUE,...){
  if (length(this$ddphase) ==0){
    ### plot the initial design
    dsgn <- this$idsgn
    br <- this$.nrbr
    bc <- this$.ncbr
    ttag <- "Initial Design"
  } else {
    ### plot the final design
    nphase <- this$.nphase
    pi <- this$.phase[[nphase]]
    dsgn <- this$ddphase[[nphase]]$design
    br <- pi$.nrbs
    bc <- pi$.ncbs
    ttag <- "Final Design"
  }
  desPlot(dsgn,bdef=cbind(br,bc),bwd=bwidth,bcol=bcolour,
           new=new,...)
  title(ttag)
})
####################################################################
#' @export
setMethodS3("getDesign","DiGGer",function(this,...){
    i <- this$.nphase
    if (is.null(this$ddphase[[i]])){
        if (i!=1){
            cat("Use getIntermediateDesign when search has failed\n")
        } else {
            cat("Use getInitialDesign when the search has not run\n")
        }
    } else {
        d0 <- this$ddphase[[i]]$design
##        if (this$add.row){d0 <- d0[-1,]}
##        if (this$add.col){d0 <- d0[,-1]}
        d0
    }
})
####################################################################
#' @export
setMethodS3("getIntermediateDesign","DiGGer",
            function(this,phaseNo=1,...){
                if (this$.nphase<phaseNo){
                    cat("Invalid search phase\n")
                } else if (is.null(this$ddphase[[phaseNo]])){
                    cat(sprintf("Search phase %i failed\n",phaseNo))
                } else {
                    this$ddphase[[phaseNo]]$design
                }
})
####################################################################
#' @export
setMethodS3("getInitialDesign","DiGGer",function(this,...){
  this$idsgn
})
####################################################################
#' @export
setMethodS3("setInitialDesign","DiGGer",function(this,design=NULL,...){
  if (is.null(design)){
    rowsInDesign <- this$.nrbd
    columnsInDesign <- this$.ncbd
    rowsInReplicate <- this$.nrbd
    columnsInReplicate <- this$.ncbd
##    if (this$add.row){
##      rowsInDesign <- rowsInReplicate <- rowsInDesign-1
##    }
##     if (this$add.col){
##       columnsInDesign <- columnsInReplicate <- columnsInDesign-1
##     }
    initialDesign <- getidsgn(this$.ntrt,this$treatment$Repeats,
                              rowsInDesign,columnsInDesign,
                              rowsInReplicate,columnsInReplicate)
##     if (this$add.row){
##       initialDesign <- rbind(rep(0,columnsInDesign),
##                              initialDesign)
##     }
##     if (this$add.col){
##       initialDesign <- cbind(rep(0,dim(initialDesign)[1]),
##                              initialDesign)
##     }
    this$idsgn <- initialDesign
  } else {
    ### checks needed here
    this$idsgn <- design
  }
  this
})
####################################################################
#setMethodS3("setInitialDesign","DiGGer",function(this,idsgn=NULL,...){
#  if (is.null(idsgn)){
#    ### use info from search object to set initial design
#    ### if search already run should it now be cleared?
#  } else {
#    ### use info from search object to check validity of supplied design
#  }
#})
####################################################################
#' @export
setMethodS3("getConcurrence","DiGGer",
            function(this,phaseNo=1,objectiveNo=1,blockNo=1,
                     type="Treatment-Block",...){
              if (is.null(this$ddphase[[1]])){
                cat("Run search first\n")
              } else {
                dsgn <- c(getDesign(this))
                bk <- getBlock(this,phaseNo,objectiveNo,blockNo)
                blst <- c(findblks(this$.nrbd,this$.ncbd,
                                   bk$.nrpb,bk$.ncpb))
                bmat <- table(dsgn,blst)
                if (type=="Treatment-Block"){
                  Zi <- bmat%*%t(bmat)
                } else if (type=="Block-Treatment"){
                  Zi <- t(bmat)%*%bmat
                }
                print(bk)
                cat(sprintf("\n%s\n",type))
                table(Zi[lower.tri(Zi)])
                t1 <- table(Zi[lower.tri(Zi)])
                t2 <- rbind(as.numeric(names(t1)), c(t1))
                rownames(t2) <- c('Number of Concurrences',
                                   'Number of Treatment Pairs')
                colnames(t2) <- rep('',ncol(t2))
                t2
              }
            })
#######################################################################
###################################################################
## newStart - re-run a completely new search
## newPath - keep the initial design from the original search but
##           re-initialise the RNG to get a new search path
## continue - extend the current search - search history is lost
## possible problem with re-running if there are missing plots
##  - newStart - need to assume no missing plots
#######################################################################
#' @export
setMethodS3("run","DiGGer",
            function(this,newStart=FALSE,newPath=FALSE,
                     err=errcodes,continue=FALSE, ...){
                n <- 1500
                n2 <- 10
                n1 <- 100
                nu <- 97
                swap <- px <- trep <- tgrp <- rep(0,n)
    if (!is.null(this$ddphase[[this$.nphase]])){
        if (!newStart & !newPath & !continue)
            stop("Set newStart|newPath|continue=TRUE to re-run search")
        if (newStart){
            this$.iseeds <- c(sample(seq(31329), 1) - 1,
                          sample(seq(30082), 1) - 1)
            rng <- rmarin(this$.iseeds[1], this$.iseeds[2])
            d0 <- generateInitialDesign(this$.ntrt, this$.nrbd, this$.ncbd,
                         this$.nrbr, this$.ncbr,
                         this$treatment$Repeats, rngState = rng )
            this$idsgn <- d0$idsgn
            this$.rng <- d0$rng
            this$.dlist <-
                data.frame(UNIT = seq(along=c(this$idsgn)),
                           ID = this$treatment$ID[c(this$idsgn)],
                           ENTRY = this$treatment$ENTRY[c(this$idsgn)],
                           Repeats = this$treatment$Repeats[c(this$idsgn)],
                           GrpCode = this$treatment$Group[c(this$idsgn)],
                           Initial = c(this$idsgn),
                           REP = c(findblks(this$.nrbd, this$.ncbd,
                           this$.nrbr, this$.ncbr)),
                           ROW = rep(seq(this$.nrbd), this$.ncbd),
                           COL = rep(seq(this$.ncbd),
                           each = this$.nrbd))
        }
        if (newPath){
            this$.iseeds <- c(sample(seq(31329), 1) - 1,
                              sample(seq(30082), 1) - 1)
            this$.rng <- rmarin(this$.iseeds[1],this$.iseeds[2])
        }
        if (continue){
            px[seq(this$idsgn)] <- c(getDesign(this))
##            pfin <- getNumberOfSearchPhases(this)
##            totInt <- getMaxInterchanges(this, pfin)
        }
    }
    searchvec <- getdvec(this)
    this$errcode <- errcode <- 0
    swap[seq(this$iswap)] <- this$iswap
##   if (newStart){
##     rowsInDesign <- this$.nrbd
##     columnsInDesign <- this$.ncbd
##     rowsInReplicate <- this$.nrbd
##     columnsInReplicate <- this$.ncbd
##     if (this$add.row){
##       rowsInDesign <- rowsInReplicate <- rowsInDesign-1
##     }
##     if (this$add.col){
##       columnsInDesign <- columnsInReplicate <- columnsInDesign-1
##     }
##    initialDesign <- getidsgn(this$.ntrt,this$treatment$Repeats,
##                              rowsInDesign,columnsInDesign,
##                              rowsInReplicate,columnsInReplicate)
##    if (this$add.row){
##      initialDesign <- rbind(rep(0,columnsInDesign),
##                             initialDesign)
##    }
##    if (this$add.col){
##      initialDesign <- cbind(rep(0,dim(initialDesign)[1]),
##                             initialDesign)
##    }
##    this$idsgn <- initialDesign
##  }
    if (!continue) px[seq(this$idsgn)] <- c(this$idsgn)
    trep <- this$treatment$Repeats
    tgrp <- this$treatment$Group
    swap <- this$iswap
    nphase <- this$.nphase
    if (continue) phasevec <- this$.nphase
    else phasevec <- seq(nphase)
    for (i in phasevec){
        imat <- matrix(px[seq(searchvec$ivecin[2]*searchvec$ivecin[[3]])],
                       searchvec$ivecin[2])
        if (i>1){
##      s1 <- s2 <- -1
##      searchvec$ivecin[seq(5)] <- c(s1,s2,0,-1,-1)
      # fix the swap block problem
            oldswap <- swap[seq(this$iswap)]
            blkdims <- getSwapBlock(this,phaseNo=i)
            blkswap <- findblks(this$.nrbd,this$.ncbd,   #!!!! may be problem if row/col added !!!
                                blkdims[1],blkdims[2]) # nrbd, ncbd, nrpb,ncpb
            newswap <- as.numeric(interaction(factor(oldswap),factor(blkswap)))
#      print(matrix(newswap,this$.nrbd))
            swap[seq(this$iswap)] <- newswap
        }
        avals <- rep(0,n2)
        maxint <- searchvec$ivecin[searchvec$iphase[i]+1]
        if (errcode==0){
            ddsgn <- .Fortran("digger",
                              ivecin=as.integer(searchvec$ivecin),
                              dvecin=as.double(searchvec$dvecin),
                              n1=as.integer(n1),
                              iphase=as.integer(searchvec$iphase),
                              dphase=as.integer(searchvec$dphase),
                              px=as.integer(px),
                              swpcode=as.integer(swap),
                              n=as.integer(n),
                              errcode=as.integer(errcode),
                              avals=as.double(avals),
                              n2=as.integer(n2),
                              jphase=as.integer(i),
                              trep=as.integer(trep),
                              tgrp=as.integer(tgrp),
                              u=as.double(this$.rng$u),
                              nu=as.integer(nu),
                              cv=as.double(this$.rng$cv),
                              cd=as.double(this$.rng$cd),
                              cm=as.double(this$.rng$cm),
                              i97=as.integer(this$.rng$i97),
                              j97=as.integer(this$.rng$j97)
#                        PACKAGE="DiGGer"
                              )
            this$errcode <- ddsgn$errcode
            this$.rng$cv <- ddsgn$cv
            this$.rng$cd <- ddsgn$cd
            this$.rng$cm <- ddsgn$cm
            this$.rng$u <- ddsgn$u
            this$.rng$i97 <- ddsgn$i97
            this$.rng$j97 <- ddsgn$j97
            if(ddsgn$errcode!=0){
          cat('###################################################')
          cat(sprintf('%s\n',err[this$errcode]))
          cat('###################################################\n')
          stop(cat(sprintf("Error code %i on exit from DiGGer \n",
                      ddsgn$errcode)))
      } else {
          lastint <- ddsgn$ivecin[searchvec$iphase[i]+6]
          print(ddsgn$avals)
##        this$ddphase[[i]]$seeds <- ddsgn$ivecin[c(1,2,4,5)]
          dmat <- matrix(ddsgn$px[seq(ddsgn$ivecin[2]*ddsgn$ivecin[3])],
                         ddsgn$ivecin[2])
          this$ddphase[[i]]$design <- dmat
          this$ddphase[[i]]$aMeasures <-
              ddsgn$avals[seq(this$.phase[[i]]$.nobj+1)]
          this$ddphase[[i]]$lastImprovement <- lastint
##          if (i==this$.nphase) this$dlist <- print(this,option="list")
          px <- ddsgn$px
      }
        }
    }
    this
})
###################################################################
#' @export
setMethodS3("getError","DiGGer",function(this,err=errcodes,...){
            if (!is.null(this$errcode)){
              if (this$errcode==0){
                cat("No runtime error\n")
              } else {
                cat('###################################################')
                cat(sprintf('%s\n',err[this$errcode]))
                cat('###################################################\n')
              }
            } else {
              cat("Search not yet run\n")
            }
})
###################################################################
#' @export
errcodes <- c(
      #ERRVALUE(1) =
              paste('\n#  Error 001: Treatment/Layout mismatch',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Number of pl',
                    'ots in a replicate not a multiple  #\n#  ',
                    'of the number of treatments.             ',
                    '      #',sep=""),
      #ERRVALUE(2) =
              paste('\n#  Error 002: Number of treatments out ',
                    'of range   #\n#--------------------------',
                    '-----------------------#\n#  There must b',
                    'e at least 2 treatments and        #\n#  ',
                    'fewer than 1500 to allow some replication',
                    '      #',sep=""),
      #ERRVALUE(3) =
              paste('\n#  Error 003: Treatment file format err',
                    'or         #\n#--------------------------',
                    '-----------------------#\n#  The .trt fil',
                    'e should have 4 space or TAB sep-  #\n#  ',
                    '-arated columns: Trt name, no., rep. & gr',
                    'oup   #',sep=""),
      #ERRVALUE(4) =
              paste('\n#  Error 004: A-type specification erro',
                    'r          #\n#--------------------------',
                    '-----------------------#\n#  Code for eff',
                    'icincy measure (A-type) must be    #\n#  ',
                    'one of A++, Agg, A22, A11, A1+, Aa2 or Aa',
                    'a     #',sep=""),
      #ERRVALUE(5) =
              paste('\n#  Error 005: A-type specification erro',
                    'r          #\n#--------------------------',
                    '-----------------------#\n#  A-types othe',
                    'r than A++ require more than 1     #\n#  ',
                    'treatment group in the treatment file.   ',
                    '      #',sep=""),
      #ERRVALUE(6) =
              paste('\n#  Error 006: A-type specification erro',
                    'r          #\n#--------------------------',
                    '-----------------------#\n#  There must b',
                    'e more than 1 Group 2 treatment    #\n#  ',
                    'when the A-type is coded as A22          ',
                    '      #',sep=""),
      #ERRVALUE(7) =
              paste('\n#  Error 007: A-type specification erro',
                    'r          #\n#--------------------------',
                    '-----------------------#\n#  There must b',
                    'e more than 1 Group 1 treatment    #\n#  ',
                    'when the A-type is coded as A11          ',
                    '      #',sep=""),
      #ERRVALUE(8) =
              paste('\n#  Error 008: Experiment size error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  There must b',
                    'e fewer than 1500 plots            #',
                    sep=""),
      #ERRVALUE(9) =
              paste('\n#  Error 009: Experiment size error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  No room for ',
                    'replication of treatments          #',
                    sep=""),
      #ERRVALUE(10) =
              paste('\n#  Warning 010: Replicate size mismatch',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Replicate mu',
                    'st fit within design dimensions    #\n#  ',
                    'Replicate size reset to match experiment ',
                    'size. #',sep=""),
      #ERRVALUE(11) =
              paste('\n#  Error 011: Replicate size error     ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Replicate to',
                    'o small for number of treatments   #',
                    sep=""),
      #ERRVALUE(12) =
              paste('\n#  Error 012: Replicate size error     ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Replicates d',
                    'o not fit evenly in design         #',
                    sep=""),
      #ERRVALUE(13) =
              paste('\n#  Error 013: Replicate size error     ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Replicate si',
                    'ze does not match treatment        #\n#  ',
                    'replication and initial design not read  ',
                    '      #',sep=""),
      #ERRVALUE(14) =
              paste('\n#  Error 014: Swap block size error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  No swaps are',
                    ' possible.                         #\n#  ',
                    'Check swap block dimensions.             ',
                    '      #',sep=""),
      #ERRVALUE(15) =
              paste('\n#  Warning 015: Swap block size mismatc',
                    'h          #\n#--------------------------',
                    '-----------------------#\n#  Swap blocks ',
                    'do not fit in within a replicate   #\n#  ',
                    'Swap blocks reset to be within replicates',
                    '      #',sep=""),
      #ERRVALUE(16) =
              paste('\n#  Warning 016: Correlation block size ',
                    'mismatch   #\n#--------------------------',
                    '-----------------------#\n#  Correlation ',
                    'blocks do not fit in the design    #\n#  ',
                    'Correlation blocks reset to match the des',
                    'ign   #',sep=""),
      #ERRVALUE(17) =
              paste('\n#  Error 017: Correlation block size er',
                    'ror        #\n#--------------------------',
                    '-----------------------#\n#  Correlation ',
                    'blocks do not fit evenly in design #',
                    sep=""),
      #ERRVALUE(18) =
              paste('\n#  Error 018: Correlation block size er',
                    'ror        #\n#--------------------------',
                    '-----------------------#\n#  Invalid corr',
                    'elation block dimensions           #',
                    sep=""),
      #ERRVALUE(19) =
              paste('\n#  Error 019: Input design file error  ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Starting des',
                    'ign .din file does not exist       #',
                    sep=""),
      #ERRVALUE(20) =
              paste('\n#  Error 020: Input design file error  ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error on rea',
                    'ding from .din file                #',
                    sep=""),
      #ERRVALUE(21) =
              paste('\n#  Error 021: Swap code file error     ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error on rea',
                    'ding from .swp file                #',
                    sep=""),
      #ERRVALUE(22) =
              paste('\n#  Error 051: Input file error         ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  GENERATE or ',
                    'READ needed for input design code  #',
                    sep=""),
      #ERRVALUE(23) =
              paste('\n#  Error 023: Input file read error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error in Cor',
                    'relation or Swap block dimensions  #',
                    sep=""),
      #ERRVALUE(24) =
              paste('\n#  Error 024: Treatment replication err',
                    'or         #\n#--------------------------',
                    '-----------------------#\n#  Non-missing ',
                    'plots not a multiple of treatment  #\n#  ',
                    'replication in the .trt file             ',
                    '      #',sep=""),
      #ERRVALUE(25) =
              paste('\n#  Error 025: Input file read error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error on RNG',
                    ' seed line                         #',
                    sep=""),
      #ERRVALUE(26) =
              paste('\n#  Error 026: Input file read error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error on tre',
                    'atment information line            #',
                    sep=""),
      #ERRVALUE(27) =
              paste('\n#  Error 027: Treatment file read error',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error in .tr',
                    't file                             #',
                    sep=""),
      #ERRVALUE(28) =
              paste('\n#  Error 028: Input file read error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error in num',
                    'ber of objectives in .in file      #\n#  ',
                    'There must be between 1 and 9 objectives.',
                    '      #',sep=""),
      #ERRVALUE(29) =
              paste('\n#  Error 029: Input file read error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error in num',
                    'ber of blocking factors coded      #',
                    sep=""),
      #ERRVALUE(30) =
              paste('\n#  Error 030: Block specification error',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Too many fix',
                    'ed effects (max 100)               #',
                    sep=""),
      #ERRVALUE(31) =
              paste('\n#  Error 031: Correlation matrix too la',
                    'rge        #\n#--------------------------',
                    '-----------------------#\n#  Reduce corre',
                    'lation block size or               #\n#  ',
                    'number of objectives                     ',
                    '      #',sep=""),
      #ERRVALUE(32) =
              paste('\n#  Warning 032: Truncation of blocks   ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Blocks exten',
                    'ding outside Correlation Blocks    #\n#  ',
                    'will be truncated                        ',
                    '      #',sep=""),
      #ERRVALUE(33) =
              paste('\n#  Error 033: Input file read error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error readin',
                    'g block specifications from        #\n#  ',
                    '.in file                                 ',
                    '      #',sep=""),
      #ERRVALUE(34) =
              paste('\n#  Error 034: Input file read error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error readin',
                    'g linear covariate code [ NONE,    #\n#  ',
                    'ROW, COLUMN BOTH] from .in file          ',
                    '      #',sep=""),
      #ERRVALUE(35) =
              paste('\n#  Error 035: Linear covariate error    ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Too many fixed ',
                   'effects (max 100)               #',
                   sep=""),
      #ERRVALUE(36) =
              paste('\n#  Error 036: Input file read error     ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Error reading s',
                   'patial model code               #\n#  AR (',
                   '-1,1), MA [-0.5,0.5], ID []               ',
                   ' #',sep=""),
      #ERRVALUE(37) =
              paste('\n#  Error 037: Input file read error     ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Error reading s',
                   'patial parameters for           #\n#  AR (',
                   '-1,1) or MA [-0.5,0.5]                   #',
                   sep=""),
      #ERRVALUE(38) =
              paste('\n#  Error 038: Input file read error     ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Error reading o',
                   'bjective weight                 #',
                   sep=""),
      #ERRVALUE(39) =
              paste('\n#  Error 039: Input file error          ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Error reading s',
                   'patial variance ratio, not > 0. #',
                   sep=""),
      #ERRVALUE(40) =
              paste('\n#  Error 040: Input file error          ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Target A-value ',
                   'or Max. interchange error       #',
                   sep=""),
      #ERRVALUE(41) =
              paste('\n#  Error 041: Input file error          ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Search intensit',
                   'y must be in the [0,100] range  #',
                   sep=""),
      #ERRVALUE(42) =
              paste('\n#  Error 042: Input file error          ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  DiGGer control ',
                   'must be N(New phase) or E(End)  #',
                   sep=""),
      #ERRVALUE(43) =
              paste('\n#  Error 043: Treatment information erro',
                   'r         #\n#----------------------------',
                   '---------------------#\n#  Replication in ',
                   '.trt file does not match        #\n#  the ',
                   'starting design in .din                   ',
                   ' #',sep=""),
      #ERRVALUE(44) =
              paste('\n#  Error 044: Treatment swap list error ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  There are no tr',
                   'eatment swaps possible          #',
                   sep=""),
      #ERRVALUE(45) =
              paste('\n#  Error 045: Input file error          ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Number of exper',
                   'iments must be 1 in this        #\n#  DiGG',
                   'er version                                ',
                   ' #',sep=""),
      #ERRVALUE(46) =
              paste('\n#  Error 046: Treatment swap list error ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  There are too m',
                   'any possible treatment swaps    #\n#  (max',
                   '. 600000). Reduce swap block size?        ',
                   ' #',sep=""),
      #ERRVALUE(47) =
              paste('\n#  Error 047: Too many objectives       ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  The information',
                   ' matrix is too large            #\n#  Redu',
                   'ce the number of objectives               ',
                   ' #',sep=""),
      #ERRVALUE(48) =
              paste('\n#  Error 048: Treatment swap error      ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  No valid treatm',
                   'ent swaps were found            #',
                   sep=""),
      #ERRVALUE(49) =
              paste('\n#  Error 049: Input file error          ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Error on the ex',
                   'periment layout line            #',
                   sep=""),
      #ERRVALUE(50) =
              paste('\n#  Error 050: Input file error          ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  RANDOM treatmen',
                   'ts need treatment gamma         #',
                   sep=""),
      #ERRVALUE(51) =
              paste('\n#  Error 051: Input design file error   ',
                   '          #\n#----------------------------',
                   '---------------------#\n#  Treatment numbe',
                   'r is out of range [0,NTRT]      #',
                   sep=""),
      #ERRVALUE(52) =
              paste('\n#  Error 052: Correlation block error  ',
                    '           #\n#---------------------------',
                    '----------------------#\n#  Correlation bl',
                    'ock cannot be smaller than the   #\n#  ful',
                    'l design when there are missing plots     ',
                    '  #',sep=""),
      #ERRVALUE(53) =
              paste('\n#  Error 053: Input swap file error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  The swap .sw',
                    'p file does not exist              #',
                    sep=""),
      #ERRVALUE(54) =
              paste('\n#  Error 054: Treatment group error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Too many tre',
                    'atment groups (max. 200)           #',
                    sep=""),
      #ERRVALUE(55) =
              paste('\n#  Error 055: File read error error    ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Input file d',
                    'oes not exist                      #',
                    sep=""),
      #ERRVALUE(56) =
              paste('\n#  Error 056: Input file error         ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error in the',
                    ' number of treatments              #',
                    sep=""),
      #ERRVALUE(57) =
              paste('\n#  Error 057: Input file error         ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error in the',
                    ' experiment dimensions             #',
                    sep=""),
      #ERRVALUE(58) =
              paste('\n#  Error 058: Input file error         ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error in the',
                    ' replicate dimensions              #',
                    sep=""),
      #ERRVALUE(59) =
              paste('\n#  Error 059: Input file error         ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error readin',
                    'g treatment information            #',
                    sep=""),
      #ERRVALUE(60) =
              paste('\n#  Error 060: Input file error         ',
                    '           #\n#--------------------------',
                    '-----------------------#\n#  Error readin',
                    'g block in 2D indicator            #',
                    sep=""))
#### Block.r ########################################################
#' @export
setConstructorS3("Block",function(rowsInBlock=1,columnsInBlock=1,
                                  blockVarianceRatio=0.1){
  extend(Object(),"Block",
         .nrpb=rowsInBlock,
         .ncpb=columnsInBlock,
         .gamma=blockVarianceRatio
  )
})
#' @export
setMethodS3("print","Block",function(this,blockid="",
                                     type="description",
                                     rowsInDesign=NULL,
                                     columnsInDesign=NULL,...){
  if (type=="description"){
    if (this$.nrpb==1){
      rowtag <- 'Row'
    } else {
      rowtag <- 'Rows'
    }
    if (this$.ncpb==1){
      coltag <- 'Column'
    } else {
      coltag <- 'Columns'
    }
    if (this$.gamma<=0){
      cat(sprintf('B%s FIXED BLOCK: %i %s by %i %s\n',
                  blockid,this$.nrpb,rowtag,this$.ncpb,coltag))
    } else {
      cat(sprintf('B%s RANDOM BLOCK: %i %s by %i %s, VarianceRatio %f\n',
                  blockid,this$.nrpb,rowtag,this$.ncpb,coltag,
                  this$.gamma))
    }
  } else if(type=="list"){
    if (is.null(rowsInDesign)|is.null(columnsInDesign)){
      cat("Error: Rows and columns in design needed to\n       for listing\n")
    } else if(this$.nrpb>rowsInDesign|this$.ncpb>columnsInDesign){
      cat("Error: Block dimension larger than design\n")
    } else {
      mat0 <- findblks(rowsInDesign,columnsInDesign,
                       this$.nrpb,this$.ncpb)
      blist <- cbind(c(mat0))
      dimnames(blist) <- list(NULL,blockid)
      blist
    }
  }
})
#### Correlation.r ##################################################
#' @export
setConstructorS3("Correlation",
                 function(rowModel="AR",rowParameter=0.5,
                          columnModel="AR",columnParameter=0.5,
                          spatialVarianceRatio=1.0){
  rmod <- toupper(rowModel)
  rhor <- rowParameter
  cmod <- toupper(columnModel)
  rhoc <- columnParameter
  gamma <- spatialVarianceRatio
  if (is.na(match(rmod,c("ID","AR","MA")))){
    throw("Unknown Row correlation model use ID, AR or MA")}
  if (abs(rhor)>=1) throw("Row parameter out of bounds")
  if (abs(rhor)>0.5 & rmod=="MA") {
    throw("Row MA parameter out of bounds")}
  if (rmod=="ID"&rhor!=0.0){
    rhor <- 0.0
    print('Warning: Row Parameter reset to 0.0 as Row Model is ID')
  }
  if (rmod!="ID"&rhor==0.0){
    rmod <- "ID"
    print('Warning: Row Model reset to ID as parameter is 0.0')
  }
  if (is.na(match(cmod,c("ID","AR","MA")))){
    throw("Unknown Column correlation model use ID, AR or MA")}
  if (abs(rhoc)>=1) throw("Column parameter out of bounds")
  if (abs(rhoc)>0.5 & cmod=="MA") {
    throw("Column MA parameter out of bounds")}
  if (cmod=="ID"&rhoc!=0.0){
    rhoc <- 0.0
    print('Warning: Column Parameter reset to 0.0 as Column Model is ID')
  }
  if (cmod!="ID"&rhoc==0.0){
    cmod <- "ID"
    print('Warning: Column Model reset to ID as parameter is 0.0')
  }
  if (gamma<=0.) throw("Spatial Variance Ratio must be > 0")
  extend(Object(),"Correlation",
  .rmod=rmod,
  .rhor=rhor,
  .cmod=cmod,
  .rhoc=rhoc,
  .gamma=gamma
  )
})
#' @export
setMethodS3("print","Correlation",function(this,...){
  cat(sprintf('SPATIAL, Row %s(%3.2f) Col %s(%3.2f) Gamma %f\n',
          this$.rmod,this$.rhor,this$.cmod,this$.rhoc,this$.gamma))
})
#### Phase.r ########################################################
#Constructor for phase
#' @export
setConstructorS3("Phase",function(rowsInSwapBlock=1,
                                  columnsInSwapBlock=1,
                                  rowsInCorrelationBlock=1,
                                  columnsInCorrelationBlock=1,
                                  aType='A++',
                                  targetAValue=0.0,
                                  maxInterchanges=100000,
                                  searchIntensity=100,
                                  numberOfObjectives=1,
                                  objectives=list(Objective())
                                  ){
  extend(Object(),"Phase",
         .nrbs=rowsInSwapBlock,
         .ncbs=columnsInSwapBlock,
         .nrbv=rowsInCorrelationBlock,
         .ncbv=columnsInCorrelationBlock,
         .atype=aType,
         .targa=targetAValue,
         .maxint=maxInterchanges,
         .srchint=searchIntensity,
         .nobj=numberOfObjectives,
         .objve=objectives
         )
})
#Method printPhase
#' @export
setMethodS3("print","Phase",function(this,phaseid="",...){

  cat(sprintf('P%s PHASE: Swap %i x %i, Corr %i x %i\n',
              phaseid,this$.nrbs,this$.ncbs,this$.nrbv,
              this$.ncbv))
  cat(sprintf('          aType %s, Target %f, MaxInt %i\n',
                this$.atype,this$.targa,this$.maxint))
  cat(sprintf('          Intensity %f\n',this$.srchint))
  for (j in seq(this$.nobj)){
    ij <- paste(phaseid,j,sep="") #phaseid
    print(this$.objve[[j]],objectiveid=ij,offset='  ')
  }
})
#Method getObjective
#' @export
setMethodS3("getObjective","Phase",function(this,objectiveNo=1,...){
  if (objectiveNo<=this$.nobj){
    this$.objve[[objectiveNo]]
  } else {
    cat(sprintf('There are fewer than %i objectives\n',objectiveNo))
  }
})
#Method setObjective
#' @export
setMethodS3("setObjective","Phase",
            function(this,objectiveNo,
                     weight=1.00,
                     linearCovariate="NONE",
                     blocks=NULL,
                     corr=Correlation(),...){
              i <- objectiveNo
              if (is.null(blocks)){
                numberOfBlocks <- 0
              } else {
                numberOfBlocks <- length(blocks)
              }
              if (i>this$.nobj|i<1){
                cat(sprintf('Objective %i out of range\n',i))
              } else {
                this$.objve[[objectiveNo]] <-
                  Objective(weight,linearCovariate,
                            numberOfBlocks,blocks,corr)

              }
            })
#Method addObjective
#' @export
setMethodS3("addObjective","Phase",
            function(this,newObjective=Objective(
                     weight=1.00,
                     linearCovariate="NONE",
                     numberOfBlocks=0,
                     blocks=NULL,
                     corr=Correlation(),...),...){
              this$.nobj <- this$.nobj+1
              this$.objve[[this$.nobj]] <- newObjective
            })
#Method deleteObjective
#' @export
setMethodS3("deleteObjective","Phase",function(this,objectiveNo=1,...){
  if (this$.nobj==1){
    cat(sprintf('Error: Only objective cannot be deleted,\n use setObjective to modify\n'))
  } else if (objectiveNo>this$.nobj){
    cat(sprintf('Error: Objective %i out of range', objectiveNo))
  } else {
    this$.nobj <- this$.nobj-1
    this$.objve <- this$.objve[-objectiveNo]
  }
})
#Method getSwapBlock
#' @export
setMethodS3("getSwapBlock","Phase",function(this,...){
  nr <- this$.nrbs
  nc <- this$.ncbs
  rowtag <- "rows"
  if (nr==1) rowtag <- "row"
  coltag <- "columns"
  if (nc==1) coltag <- "column"
  cat(sprintf("%i %s by %i %s\n",this$.nrbs,rowtag,this$.ncbs,coltag))
  c(nr,nc)
})
#Method setSwapBlock
#' @export
setMethodS3("setSwapBlock","Phase",
            function(this,rowsInSwapBlock,columnsInSwapBlock,...){
              if (rowsInSwapBlock==1&columnsInSwapBlock==1){
                throw("Cannot reduce swap blocks to 1x1")
              }
              this$.nrbs <- rowsInSwapBlock
              this$.ncbs <- columnsInSwapBlock
            })
#Method getCorrelationBlock
#' @export
setMethodS3("getCorrelationBlock","Phase",function(this,...){
  nr <- this$.nrbv
  nc <- this$.ncbv
  rowtag <- "rows"
  if (nr==1) rowtag <- "row"
  coltag <- "columns"
  if (nc==1) coltag <- "column"
  cat(sprintf("%i %s by %i %s\n",this$.nrbv,rowtag,
              this$.ncbv,coltag))
})
#Method setCorrelationBlock
#' @export
setMethodS3("setCorrelationBlock","Phase",
            function(this,rowsInCorrelationBlock,
                     columnsInCorrelationBlock,...){
              if (rowsInCorrelationBlock==1
                  & columnsInCorrelationBlock==1){
                throw("Cannot reduce correlation blocks to 1x1")
              }
              this$.nrbv <- rowsInCorrelationBlock
              this$.ncbv <- columnsInCorrelationBlock
            })


##############################################################
#' @export
setMethodS3("getAType","Phase",function(this,...){
  this$.atype
})
##############################################################
#' @export
setMethodS3("setAType","Phase",function(this,aType="A++",...){
  txt1 <- paste(toupper(substr(aType,1,1)),
                tolower(substr(aType,2,3)),sep="")
  amatch <- match(txt1,c("A++","Agg","A22","A11","A1+",
                         "Aa2","Aaa"))
  if (!is.na(amatch)){
    this$.atype <- txt1
  } else {
    throw("Error in A-value code")
  }
})
##############################################################
#' @export
setMethodS3("getTargetAValue","Phase",
            function(this,...){
              this$.targa
            })
##############################################################
#' @export
setMethodS3("setTargetAValue","Phase",
            function(this,targetAValue=0.0,...){
              this$.targa <- targetAValue
            })
##############################################################
#' @export
setMethodS3("getMaxInterchanges","Phase",
            function(this,...){
              this$.maxint
            })
##############################################################
#' @export
setMethodS3("setMaxInterchanges","Phase",
            function(this,maxInterchanges=100000,...){
              this$.maxint <- maxInterchanges
            })
##############################################################
#' @export
setMethodS3("getSearchIntensity","Phase",
            function(this,...){
              this$.srchint
            })
##############################################################
#' @export
setMethodS3("setSearchIntensity","Phase",
            function(this,searchIntensity=100.0,...){
              this$.srchint <- searchIntensity
            })
##############################################################
#' @export
setMethodS3("getNumberOfObjectives","Phase",
            function(this,...){
              this$.nobj
            })
##############################################################
#' @export
setMethodS3("getCorrelation","Phase",
            function(this,objectiveNo=1,...){
              oj <- this$.objve[[objectiveNo]]
              oj$.corri
            })
##############################################################
#' @export
setMethodS3("setCorrelation","Phase",
            function(this,objectiveNo=1,
                     rowModel="AR",rowParameter=0.5,
                     columnModel="AR",columnParameter=0.5,
                     spatialVarianceRatio=1.0,...){
              oj <- this$.objve[[objectiveNo]]
              setCorrelation(oj,rowModel,rowParameter,
                             columnModel,columnParameter,
                             spatialVarianceRatio)
            })
##############################################################
#' @export
setMethodS3("getNumberOfBlocks","Phase",
            function(this,objectiveNo=1,...){
              oj <- this$.objve[[objectiveNo]]
              getNumberOfBlocks(oj)
            })
##############################################################
#' @export
setMethodS3("getBlock","Phase",
            function(this,objectiveNo=1,
                     blockNo=1,...){
              oj <- this$.objve[[objectiveNo]]
              getBlock(oj,blockNo)
            })
##############################################################
#' @export
setMethodS3("setBlock","Phase",
            function(this,objectiveNo=1,
                     blockNo=1,rowsInBlock=1,columnsInBlock=1,
                     blockVarianceRatio=0.1,...){
              oj <- this$.objve[[objectiveNo]]
              setBlock(oj,blockNo,rowsInBlock,columnsInBlock,
                       blockVarianceRatio)
            })
##############################################################
#' @export
setMethodS3("addBlock","Phase",
            function(this,objectiveNo=1,
                     newBlock=Block(),...){
              oj <- this$.objve[[objectiveNo]]
              addBlock(oj,newBlock)
            })
##############################################################
#' @export
setMethodS3("deleteBlock","Phase",
            function(this,objectiveNo=1,
                     blockNo=1,...){
              oj <- this$.objve[[objectiveNo]]
              deleteBlock(oj,blockNo)
            })
##############################################################
#' @export
setMethodS3("getObjectiveWeight","Phase",
            function(this,objectiveNo=1,...){
              oj <- this$.objve[[objectiveNo]]
              oj$.weight
            })
##############################################################
#' @export
setMethodS3("setObjectiveWeight","Phase",
            function(this,objectiveNo=1,
                     objectiveWeight=1.0,...){
              oj <- this$.objve[[objectiveNo]]
              setObjectiveWeight(oj,objectiveWeight)
            })
##############################################################
#' @export
setMethodS3("getLinearCovariate","Phase",
            function(this,objectiveNo=1,...){
              oj <- this$.objve[[objectiveNo]]
              oj$.lincov
})
####################################################################
#' @export
setMethodS3("setLinearCovariate","Phase",
            function(this,objectiveNo=1,
                     linearCovariate="NONE",...){
              oj <- this$.objve[[objectiveNo]]
              setLinearCovariate(oj,linearCovariate)
            })
#### Objective.r ###################################################
#' @export
setConstructorS3("Objective",
                 function(weight=1.0,linearCovariate="NONE",
                          numberOfBlocks=0,blocks=NULL,#list(NULL),
                          corr=Correlation()){
                   extend(Object(),"Objective",
                          .weight=weight,
                          .lincov=linearCovariate,
                          .nblk=numberOfBlocks,
                          .blk=blocks,
                          .corri=corr
                          )
                 })
####################################################################
#' @export
setMethodS3("print","Objective",function(this,objectiveid="",
                                         offset='',...){
  cat(sprintf('%sO%s OBJECTIVE: Weight %f\n',offset,objectiveid,
              this$.weight))
  cat(sprintf('%s               Linear Covariate %s\n',offset,
              this$.lincov))
  cat(sprintf('%s               ',offset));print(this$.corri)
  if (this$.nblk>0){
    for (k in seq(this$.nblk)){
      ijk <- paste(objectiveid,k,sep="")
      cat(sprintf('%s               ',offset))
      print(this$.blk[[k]],ijk)
    }
  } else {
    cat(sprintf('%s               NO BLOCKS\n',offset))
  }
})
####################################################################
#' @export
setMethodS3("getCorrelation","Objective",
            function(this,...){
              this$.corri
            })
####################################################################
#' @export
setMethodS3("setCorrelation","Objective",
            function(this,rowModel="AR",rowParameter=0.5,
                     columnModel="AR",columnParameter=0.5,
                     spatialVarianceRatio=1.00,...){
              this$.corri <- Correlation(rowModel,
                                         rowParameter,
                                         columnModel,
                                         columnParameter,
                                         spatialVarianceRatio
                                         )
            })
####################################################################
#' @export
setMethodS3("getNumberOfBlocks","Objective",function(this,...){
  this$.nblk
})
####################################################################
#' @export
setMethodS3("getBlock","Objective",function(this,blockNo=1,...){
  this$.blk[[blockNo]]
})
####################################################################
#' @export
setMethodS3("setBlock","Objective",
            function(this,blockNo=1,rowsInBlock=1,columnsInBlock=1,
                     blockVarianceRatio=0.1,...){
  if (!is.null(this$.blk[[blockNo]])){
    this$.blk[[blockNo]]$.nrpb <- rowsInBlock
    this$.blk[[blockNo]]$.ncpb <- columnsInBlock
    this$.blk[[blockNo]]$.gamma <- blockVarianceRatio
  } else {
    print('Warning: Use addBlock to add a new block to an objective')
  }
})
####################################################################
#' @export
setMethodS3("addBlock","Objective",function(this,newBlock=Block(),...){
  this$.nblk <- this$.nblk+1
  if (this$.nblk==1){
    this$.blk <- list(newBlock)
  } else {
    this$.blk[[this$.nblk]] <- newBlock
  }
})
####################################################################
#' @export
setMethodS3("deleteBlock","Objective",function(this,blockNo=1,...){
  if (this$.nblk>0&blockNo<=this$.nblk){
    this$.nblk <- this$.nblk-1
    this$.blk <- this$.blk[-blockNo]
  } else {
    cat(sprintf('Warning: Block %i does not exist\n',blockNo))
  }
})
####################################################################
#' @export
setMethodS3("getObjectiveWeight","Objective",function(this,...){
  this$.weight
})
####################################################################
#' @export
setMethodS3("setObjectiveWeight","Objective",
            function(this,objectiveWeight=1,...){
  this$.weight <- objectiveWeight
})
####################################################################
#' @export
setMethodS3("getLinearCovariate","Objective",function(this,...){
  this$.lincov
})
####################################################################
#' @export
setMethodS3("setLinearCovariate","Objective",
            function(this,linearCovariate="NONE",...){
              LCcode <- switch(substr(toupper(linearCovariate),1,1),
                               "N"="NONE",
                               "R"="ROWS",
                               "C"="COLUMNS",
                               "B"="BOTH",
                               throw("Error in linearCovariate code,\n please use 'NONE', 'ROWS', 'COLUMNS' or 'BOTH'")
                               )
              this$.lincov <- LCcode
})
#### functions.r ###################################################
#' @export
nocomment <- function(infile){
  comment <- TRUE
  while (comment){
    txt <- readLines(infile,n=1)
    txt1 <- strsplit(txt,"#")[[1]][1]
    txt1 <- sub('[[:space:]]*','',txt1)
    if (txt1==""|is.na(txt1)) {
      comment <- TRUE #print("comment line")
    }else{
      comment <- FALSE
    }
  }
  txt2 <- strsplit(sub('[[:space:]]*','',txt1),'[[:space:]]+')[[1]]
  txt2
}
#' @export
findblks <- function(nrbd,ncbd,nrpb,ncpb){
  mat0 <- matrix(0,nrbd,ncbd)
  rblk <- ceiling(row(mat0)/nrpb)
  cblk <- ceiling(col(mat0)/ncpb)
  nrblk <- max(rblk)
  blkid <- rblk+nrblk*(cblk-1)
  blkid
}
#' @export
getidsgn <- function(ntrt,trep=NULL,nrbd,ncbd,nrbr,ncbr){
  blkid <- findblks(nrbd,ncbd,nrbr,ncbr)
  idsgn <- matrix(blkid,nrbd)
  nrep <- max(blkid)
  if (is.null(trep)) trep <- rep(1,ntrt)
  if ((nrbr*ncbr)%%sum(trep)!=0)
    stop("treatment replication does not match replicate size")
  rrep <- nrbr*ncbr/sum(trep)
  tvec <- rep(seq(ntrt),trep*rrep)
  for (i in seq(nrep)){
    idsgn[blkid==i] <- sample(tvec)
  }
  idsgn
}
# Modify readSearch
#' @export
getdvec <- function(s1){
                 # s1 is a digger design object
  ii <- 0
  jj <- 0
  ivecin <- rep(0,100)
  dvecin <- rep(0.,100)
  iphasel <- rep(0,10)
  dphasel <- rep(0,10)
  ivecin[1] <- s1$.ntrt
  dvecin[1] <- s1$.tgamma
  ivecin[2] <- s1$.nrbd
  ivecin[3] <- s1$.ncbd
  ivecin[4] <- s1$.nrbr
  ivecin[5] <- s1$.ncbr
#  if (substr(toupper(s1$.dsgn),1,1)=="G"){
#    ivecin[11] <- 0
#  } else {
    ivecin[6] <- 2
#  }
  ii <- 6
  jj <- 1
  iphasel[1] <- 6
  dphasel[1] <- 1
               # first phase starts at ivecin[12], dvecin[2]
  istart <- 6
  dstart <- 1
  for (i in seq(s1$.nphase)){
    ivecin[ii+1] <- s1$.phase[[i]]$.nrbs
    ivecin[ii+2] <- s1$.phase[[i]]$.ncbs
    ivecin[ii+3] <- s1$.phase[[i]]$.nrbv
    ivecin[ii+4] <- s1$.phase[[i]]$.ncbv
    ivecin[ii+5] <- amethod(s1$.phase[[i]]$.atype)
    ivecin[ii+6] <- s1$.phase[[i]]$.maxint
    ivecin[ii+7] <- s1$.phase[[i]]$.nobj
    dvecin[jj+1] <- s1$.phase[[i]]$.targa
    dvecin[jj+2] <- s1$.phase[[i]]$.srchint
    ii <- ii+7
    jj <- jj+2
    dostart <- dstart+1
    iblk <- 0
    dblk <- 0
    for (j in seq(s1$.phase[[i]]$.nobj)){
      ivecin[ii+1] <- s1$.phase[[i]]$.objve[[j]]$.nblk
      ii <- ii+1
      dvecin[jj+1] <- s1$.phase[[i]]$.objve[[j]]$.weight
      jj <- jj+1
      if (s1$.phase[[i]]$.objve[[j]]$.nblk){
        for (k in seq(s1$.phase[[i]]$.objve[[j]]$.nblk)){
          ivecin[ii+1] <- s1$.phase[[i]]$.objve[[j]]$.blk[[k]]$.nrpb
          ivecin[ii+2] <- s1$.phase[[i]]$.objve[[j]]$.blk[[k]]$.ncpb
          ii <- ii+2
          dvecin[jj+1] <- s1$.phase[[i]]$.objve[[j]]$.blk[[k]]$.gamma
          jj <- jj+1
        }
      }
      lcode <- substr(toupper(s1$.phase[[i]]$.objve[[j]]$.lincov),1,1)
      ivecin[ii+1] <- switch(lcode,"N"=0,"R"=1,"C"=2,"B"=3,
                             stop("Unknown linear covariate code"))
      ivecin[ii+2] <- rmodel(s1$.phase[[i]]$.objve[[j]]$.corri$.rmod)
      ivecin[ii+3] <- rmodel(s1$.phase[[i]]$.objve[[j]]$.corri$.cmod)
      ii <- ii+3
      dvecin[jj+1] <- s1$.phase[[i]]$.objve[[j]]$.corri$.rhor
      dvecin[jj+2] <- s1$.phase[[i]]$.objve[[j]]$.corri$.rhoc
      dvecin[jj+3] <- s1$.phase[[i]]$.objve[[j]]$.corri$.gamma
      jj <- jj+3
    }
    iphasel[i+1] <- ii
    dphasel[i+1] <- jj
  }
  list(ivecin=ivecin,dvecin=dvecin,iphase=iphasel,dphase=dphasel)
}
#' @export
amethod <- function(atype){
  switch(toupper(atype),
         "A++"=0,
         AGG  =1,
         A22  =3,
         A11  =4,
         "A1+"=5,
         AA2  =6,
         AAA  =7,
         stop("Unknown A value type")
       )
}
#' @export
rmodel <- function(rmod){
  switch(toupper(rmod),
         ID=0,
         AR=1,
         MA=2,
         stop("Unknown correlation model")
         )
}
#' @export
desPlot <- function(dsgn,trts=NULL,rprop=1,cprop=1,
		      label=TRUE,plotchar=NULL,plotbndry=TRUE,
		      chtdiv=2,bdef=NULL,bcol=1,bwd=2,rotate=FALSE,
                      new=TRUE,cstr="Range",rstr="Row",rlab=TRUE,
                      clab=TRUE,
		      ...){
#		      density=20,angle=45,col=par("col"),
  charot <- 0
#  par(mar=c(2,4,4,2)+0.1)
#  par(oma=c(3,3,3,3))
#  par(mar=c(2,4,4,2)+0.1)
  if (rotate){
    dc <- dim(dsgn)[2]
    dsgn <- dsgn[,rev(seq(dc))]
    dsgn <- t(dsgn)
    if (!is.null(bdef)){
      bdef <- bdef[,c(2,1)]
      if (length(bdef==2)){
	bdef <- rbind(bdef)
      }
    }
    tmpstr <- cstr
    cstr <- rstr
    rstr <- tmpstr
    charot <- 90
    tmplog <- clab
    clab <- rlab
    rlab <- tmplog
  }
  drow <- -1*as.vector(row(dsgn))
  drange <- as.vector(col(dsgn))
  dtrt <- as.vector(dsgn)
  nr <- -min(drow); nc <- max(drange)
  csival <- min(par()$fin/c(nc,nr))/chtdiv
  if (rotate){csival <- min(par()$fin/c(nr,nc))/chtdiv}
  cexval <- csival/par()$csi
  if (new){
    plot(range(drange)+c(-1,1),range(drow)+c(-1,1),type="n",axes=FALSE,
	 xlab="",ylab="")
    if (rotate){
      if (rlab){
	mtext(paste(rev(seq(nr))),side=2,line=0,at=-seq(nr),cex=cexval,adj=1,las=1)}
      mtext(rstr,side=2,line=1,at=-nr/2-1/2,adj=0.5)    #side=2,line=1)
      mtext(cstr,side=3,line=1,at=nc/2+1/2,adj=0.5)              #side=3,line=2.2)
      if (clab) {
	mtext(paste(seq(nc)),side=3,line=0,at=seq(nc),cex=cexval)}
    }else{
      if (rlab){
	mtext(paste(seq(nr)),side=2,line=0,at=-seq(nr),cex=cexval,adj=1,las=1)}
 #     text(+0.5-5*par()$cxy[1],-nr/2-1/2,rstr,adj=0.5,srt=90)    #side=2,line=1)
      mtext(rstr,side=2,line=1,at=-nr/2-1/2,adj=0.5)    #side=2,line=1)
      mtext(cstr,side=3,line=1,at=nc/2+1/2,adj=0.5)              #side=3,line=2.2)
      if (clab){
      mtext(paste(seq(nc)),side=3,line=0,at=seq(nc),cex=cexval)}
    }
  }
  for (i in trts){
    x <- drange[dtrt==i]
    y <- drow[dtrt==i]
    for (j in seq(x)){
      xo <- x[j]+c(0.5,0.5,-0.5,-0.5,0.5)*cprop
      yo <- y[j]+c(-0.5,0.5,0.5,-0.5,-0.5)*rprop
      if (plotbndry){
	polygon(xo,yo,...)
      }
      if (label){
	if (!is.null(plotchar)){
	  points(x,y,pch=plotchar)
	}else{
	  text(x,y,labels=i,
	       srt=charot,adj=0.5,cex=cexval/0.7)
	}
      }
    }
  }
  if (is.null(trts)){
    if (label){
      if (!is.null(plotchar)){
	points(drange,drow,pch=plotchar)
      }else{
	text(drange,drow,labels=dtrt,
	     srt=charot,adj=0.5,cex=cexval/0.7)
      }
    }
  }
# plot the block boundaries if defined
  if (!is.null(bdef)){
    dims <- dim(bdef)
    xi <- c(-0.5,-0.5 ,0.5, 0.5,-0.5)
    yi <- c (0.5,-0.5,-0.5, 0.5, 0.5)
    for (i in seq(dims[1])){
      nri <- bdef[i,1]
      nci <- bdef[i,2]
      for (j in seq(ceiling(nr/nri))){
        for (k in seq(ceiling(nc/nci))){
	  xoff <- nci*(k-1)
	  yoff <- nri*(j-1)
          ncimod <- nci
          nrimod <- nri
          if (xoff+nci>nc){ncimod <- nc-xoff}
          if (yoff+nri>nr){nrimod <- nr-yoff}
	  lines(xi+xoff+c(1,1,ncimod,ncimod,1),
		yi-yoff-c(1,nrimod,nrimod,1,1),lwd=bwd,col=bcol)
	}
      }
    }
  }
  invisible()
}
#' @export
getDups <- function(zz){
  zt <- table(zz)
  zn <- names(zt)[zt > 1]
  as.numeric(zn)
}

#' @export
indi <- function(vec1,maxt=NA){
# indicator function for design matrix
# modified to allow 0 rows corresponding to 0 values
  vec1 <- as.vector(vec1)
  if (is.na(maxt)){maxt <- max(vec1)}
  mat0 <- matrix(0, length(vec1), maxt)
  for (i in seq(vec1)){
    if (vec1[i]>0) mat0[i,vec1[i]] <- 1
  }
  mat0
}

#' @export
ppage <- function(x){
  page(x,method="print")
}
#' @export
formatstr <- function(instr,fillstr,tagstr,filename=file){
  prstr <- strsplit(instr,'#')[[1]][1]
  len1 <- nchar(prstr)
  fill <- strtrim(fillstr,30-len1)
  prstr <- paste(prstr,fill,tagstr,sep="")
  cat(prstr,file=filename,append=TRUE)
  invisible()
}






