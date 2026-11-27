#' @export
generateInitialDesign <- function(numberOfTreatments,
                                  rowsInDesign,
                                  columnsInDesign,
                                  rowsInReplicate=NULL,
                                  columnsInReplicate=NULL,
                                  treatRepPerRep=NULL,
                                  rngSeeds=NULL,
                                  rngState=NULL){
    if (is.null(numberOfTreatments))
        stop("Number of treatments must be given")
    if (is.null(rowsInReplicate)) rowsInReplicate <- rowsInDesign
    if (is.null(columnsInReplicate)) columnsInReplicate <- columnsInDesign
    ## ensure reps fit evenly in design
    if (rowsInDesign %% rowsInReplicate != 0)
        stop("Rows in design not a multiple of rows in replicate")
    if (columnsInDesign %% columnsInReplicate != 0)
        stop("Columns in design not a multiple of columns in replicate")
    if (is.null(treatRepPerRep)) {
        treatRepPerRep <- rep(1, numberOfTreatments)
        equalRep <- TRUE
    } else {
        tr <- table(treatRepPerRep)
        if (length(tr) == 1) equalRep <- TRUE else equalRep <- FALSE
    }
    if ((rowsInReplicate*columnsInReplicate) %%
        sum(treatRepPerRep) !=0)
        stop("replication of treatments not equal to replicate size")
    tbase <- rep(seq(treatRepPerRep),treatRepPerRep)
    idsgn <- findblks(rowsInDesign, columnsInDesign,
                      rowsInReplicate, columnsInReplicate)
    irep <- idsgn
    ntrep <- rowsInReplicate*columnsInReplicate/sum(treatRepPerRep)
    nrep <- rowsInDesign*columnsInDesign/rowsInReplicate/columnsInReplicate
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
    for (i in seq(nrep)){
        ri <- ranmar(rowsInReplicate*columnsInReplicate,rng)
        idsgn[irep==i] <- rep(tbase,ntrep)[order(ri$rvec)]
        rng <- ri$rng
    }
    list(initialDesign=idsgn,rngState=ri$rng)
}
