#' @export
desTab <- function (designMat, rowsInBlock, columnsInBlock, groupCode=NULL){
  ## dsgn must contain design numbers if a groupcode
  ## is given based on the treatment df of a DiGGer call
  nrd <- nrow(designMat)
  ncd <- ncol(designMat)
  bmat <- findblks(nrd, ncd, rowsInBlock, columnsInBlock)
  ## change dsgn to numeric
  ndsgn <- matrix(as.numeric(factor(designMat)),nrd)
  if (!is.null(groupCode)){
    ndsgn <- matrix(groupCode[ndsgn], nrd)
  }
  btab <- tapply(ndsgn, bmat, table)
  ftab <- lapply(btab, table)
  flev <-
    sort(unique(c(unlist(sapply(ftab,
                                function(x){as.numeric(names(x))})))))
  ftab2 <- lapply(btab,function(x,flev){table(c(x,flev))},flev)
  mtab <- matrix(unlist(ftab2),length(flev))-1
  row.names(mtab) <- paste('freq',flev,sep="_")
  colnames(mtab) <- paste('B',seq(max(bmat)),sep='')
  mtab
}
