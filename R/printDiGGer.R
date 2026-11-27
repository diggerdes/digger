#' @export
setMethodS3("printDiGGer","DiGGer",function(this,file="dsgn.in",...){
  hashstr <- '###############################'
  blnkstr <- '                              '
  extrastr <- ' Target A-measure, Max. interchanges to test'
  cat('# Initialise Design ###########\n',file=file)
  rngstr <- '# RNG seeds [-1 -1 [-1 -1]]                  \n'
  trtstr <- '# No. treatments, [F-fixed/R-random [gamma]] \n'
  lyostr <- '# Layout: Design r c, Replicate r c          \n'
  dinstr <- '# G-GENERATE/R-READ 1st design [S-SWAP file] \n'
  swcstr <- '# Swap r c, Correlation r c                  \n'
  avastr <- '# A-type                                     \n'
  constr <- '# Target A-measure, Max. interchanges to test\n'
  intstr <- '# Search intensity, (low) 0 - 100 (high)     \n'
  nobstr <- '# Number of objectives                       \n'
  obwstr <- '# Objective weight                           \n'
  nblstr <- '#  No. of block factors                      \n'
  blkstr <- '#  Block r c gamma                           \n'
  lcvstr <- '#  None/Row/Column/Both Linear trend code    \n'
  rcostr <- '#  Correlation between rows: Model [par.]    \n'
  ccostr <- '#  Correlation between columns: Model [par.] \n'
  spgstr <- '#  Spatial gamma                             \n'
  if (all(this$.iseeds==-1)){
    str1 <- 'SEEDS#'
  } else {
    str1 <- sprintf('SEEDS %i %i#',this$.iseeds[1],this$.iseeds[2])
  }
  formatstr(str1,blnkstr,rngstr,filename=file)
  if (this$.tgamma<=0){
    str1 <- sprintf("%i FIXED#",this$.ntrt)
  } else {
    str1 <- sprintf("%i RANDOM %f#",this$.ntrt,this$.tgamma)
  }
  formatstr(str1,blnkstr,trtstr,filename=file)
  str1 <- sprintf("%i %i  %i %i#",this$.nrbd,this$.ncbd,
                  this$.nrbr,this$.ncbr)
  formatstr(str1,blnkstr,lyostr,filename=file)
#t need to check that only codes accepted in a DiGGer object
#t are GENERATE, READ and SWAP
  str1 <- 'READ SWAP #'
#  if (all(this$.dsgn==0)){
#    str1 <- 'GENERATE#'
#  } else if (all(this$.swap==1)){
#    str1 <- 'READ#'
#  } else {
#    str1 <- 'READ SWAP#'
#  }
  formatstr(str1,blnkstr,dinstr,filename=file)
  cat('\n',file=file,append=TRUE)
  for (i in seq(this$.nphase)){
    cat('# Search Phase Settings #######\n',file=file,append=TRUE)
    phs <- this$.phase[[i]]
    str1 <- sprintf("  %i %i   %i %i#",phs$.nrbs,phs$.ncbs,
                    phs$.nrbv,phs$.ncbv)
    formatstr(str1,blnkstr,swcstr,filename=file)
    str1 <- sprintf("  %s#",phs$.atype)
    formatstr(str1,blnkstr,avastr,filename=file)
    str1 <- sprintf("  %f %i#",phs$.targa,phs$.maxint)
    formatstr(str1,blnkstr,constr,filename=file)
    str1 <- sprintf("  %f#",phs$.srchint)
    formatstr(str1,blnkstr,intstr,filename=file)
    str1 <- sprintf("  %i#",phs$.nobj)
    formatstr(str1,blnkstr,nobstr,filename=file)
    for (j in seq(phs$.nobj)){
      obj <- this$.phase[[i]]$.objve[[j]]
      cat('#   Objective Specifications ##\n',file=file,append=TRUE)
      str1 <- sprintf("    %f#",obj$.weight)
      formatstr(str1,blnkstr,obwstr,filename=file)
      str1 <- sprintf("    %i#",obj$.nblk)
      formatstr(str1,blnkstr,nblstr,filename=file)
      if (obj$.nblk>0){
        for (k in seq(obj$.nblk)){
          blkk <- obj$.blk[[k]]
          str1 <- sprintf("     %5.0f %4.0f  %f#",blkk$.nrpb,
                          blkk$.ncpb,blkk$.gamma)
          formatstr(str1,blnkstr,blkstr,filename=file)
        }
      }
      str1 <- sprintf("    %s#",obj$.lincov)
      formatstr(str1,blnkstr,lcvstr,filename=file)
      if (obj$.corri$.rmod=="ID"){  #0){
        str1 <- '    ID#'
#t      } else if (obj$.corri$.rmod==1){
#t        str1 <- sprintf('    AR %f#',obj$.corri$.rhor)
      } else {
#t        str1 <- sprintf('    MA %f#',obj$.corri$.rhor)
        str1 <- sprintf('    %s %f#',obj$.corri$.rmod,obj$.corri$.rhor)
      }
      formatstr(str1,blnkstr,rcostr,filename=file)
      if (obj$.corri$.cmod=="ID"){    #0){
        str1 <- '    ID#'
#t      } else if (obj$.corri$.cmod==1){
#t        str1 <- sprintf('    AR %f#',obj$.corri$.rhoc)
      } else {
#t        str1 <- sprintf('    MA %f#',obj$.corri$.rhoc)
        str1 <- sprintf('    %s %f#',obj$.corri$.cmod,obj$.corri$.rhoc)
      }
      formatstr(str1,blnkstr,ccostr,filename=file)
      str1 <- sprintf('    %f#',obj$.corri$.gamma)
      formatstr(str1,blnkstr,spgstr,filename=file)
    }
    cat('\n',file=file,append=TRUE)
    cat('# DiGGer control ##############\n',file=file,append=TRUE)
    if (i==this$.nphase){
      cat('END                           #\n',file=file,append=TRUE)
    } else {
      cat('NEW PHASE                     #\n',file=file,append=TRUE)
    }
    cat('\n',file=file,append=TRUE)
  }
})
