#' sortSummary function
#'
#' function to sort summaries. 
#'
#' @param smry summary output from oneYearOneLocSummary, oneYearOverLocSummary, or multiYearSummary
#' @param traits list of traits to provide LSD from mean to 
#' @param decreasing should sort be done by decreasing values?
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
sortSummary <- function(smry, trait = NULL, sortOrder = NULL, decreasing = TRUE, returnOrder = FALSE, ...){
	N <- grep("mean", smry$Line, ignore.case = TRUE) - 1
	dat <- smry[1:N,]
	stat <- smry[{N+1}:nrow(smry),]
	if(decreasing) sign <- -1 else sign <- 1
	if(!is.null(trait)){
		rowOrd <- order(sign* dat[[names(dat)[grep(trait, names(dat))][1]]])
	} else if (!is.null(sortOrder)){
		rowOrd <- sortOrder
	} else {
		warning("no trait or sortOrder provided to sort on... Returning unsorted summary.") 
		rowOrd <- 1:nrow(dat)
	}
	# datsort <- dat[order(sign* dat[[names(dat)[grep(trait, names(dat))][1]]]), ]
	if(returnOrder){
		return(rowOrd)
	} else {
		datsort <- dat[rowOrd, ]
		dataSorted <- rbind(datsort, stat)
		return(dataSorted)
	}
}
