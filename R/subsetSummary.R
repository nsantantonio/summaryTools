#' subsetSummary function
#'
#' function to subset summaries. 
#'
#' @param smry summary output from oneYearOneLocSummary, oneYearOverLocSummary, or multiYearSummary
#' @param subsetLines character vector of which lines should be returned. Default is NULL
#' @param keep logical vector of which records should be kept. Default is NULL
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
subsetSummary <- function(smry, subsetLines	= NULL, keep = NULL, ignoreStats = TRUE, ...){
	N <- grep("mean", smry$Line, ignore.case = TRUE) - 1
	dat <- smry[1:N,]
	stat <- smry[{N+1}:nrow(smry),]
	if(!is.null(keep)){
		if(ignoreStats) keep <- keep[1:N]
		if(length(keep) != N) stop("logical vector must be of length N, not including mean, CV, LSD, etc, if stats included use ignoreStats = TRUE")
		dat <- dat[keep, ]
	} else if(!is.null(subsetLines)){
		dat <- dat[dat$Line %in% subsetLines]
	} else {
		warning("Nothing selected to subset returning summary as is...")
	}
	dataSubset <- rbind(dat, stat)
	return(dataSubset)
}


