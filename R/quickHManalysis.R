#' quickHManalysis function
#'
#' function to do a quick analysis of harvest master data
#'
#' @param harvMasterFiles character vector of paths to harvrest master files
#' @param sqft numeric vector with sqft for all trial blocks or a vector of length trials blocks with names of havrest master files
#' @param maxBlkNo inetger. maximum number of blocks, any trials with plot numbers that start with an integer larger than this will assume to have only a single block
#' @param exportData logical. Should the raw cleaned data be exported?
#' @param sortBy checater vector indicating how the summaries should be sorted. SHould be either the name of a trait, leaving null sorts by entry
#' @return list of summaries for each trial.
#' @details [fill in details here]
#' @examples # none
#' @export
quickHManalysis <- function(harvMasterFiles, sortBy = NULL, sqft = 45, maxBlkNo = 4, exportData = TRUE){
	# harvMasterFiles <- hmL; sqft = 45; maxBlkNo = 4; sortBy = NULL
	# if(!is.list(harvMasterFiles)) harvMasterFiles <- list(harvMasterFiles)
	if(length(sqft) == 1) {
		sqft <- rep(sqft, length(harvMasterFiles))
		names(sqft) <- gsub(".*\\/", "", harvMasterFiles)
	}
	cleanDatL <- list()
	cnt <- 1
	sqftL <- list()
	for(i in harvMasterFiles){
		# i = harvMasterFiles[[1]]
		blk <- gsub(".*\\/|\\.csv$|.*HarvMaster_", "", i)
		hmBlki <- read.csv(i) # cant handle fill plots... or something else????
		cleanDatL[[cnt]] <- cleanHarvM(hmBlki, blockName = blk, keepCols = c("Line", "Entry", "Range", "Row"))
		sqftL[[cnt]] <- rep(sqft[[gsub(".*\\/", "", i)]], length(cleanDatL[[cnt]]))
		names(sqftL[[cnt]]) <- names(cleanDatL[[cnt]])
		cnt <- cnt+1
	}
	sqft <- unlist(sqftL)
	cleanDat <- unlist(cleanDatL, recursive = FALSE)
	names(cleanDat)
	combL <- list()
	for(i in names(cleanDat)[duplicated(names(cleanDat))]){
		combL[[i]] <- do.call(rbind, cleanDat[names(cleanDat) %in% i])
	}
	cleanDat <- c(cleanDat[!names(cleanDat) %in% names(cleanDat)[duplicated(names(cleanDat))]], combL)
	for(i in names(cleanDat)){
		cleanDat[[i]]$Range <- cleanDat[[i]]$Range - min(cleanDat[[i]]$Range) + 1
		cleanDat[[i]]$Row <- cleanDat[[i]]$Row - min(cleanDat[[i]]$Row) + 1
		cleanDat[[i]]$GrainYield <- gramsToYield(g = cleanDat[[i]]$netWeight, moisture = cleanDat[[i]]$Moisture, sqft = sqft[i])
		plotNo <- gsub(".*\\_", "", cleanDat[[i]]$plot_name)
		blockNo <- as.integer(substr(plotNo, 1, 1))
		cleanDat[[i]]$Plot <- as.integer(plotNo)
		if (max(blockNo) <= maxBlkNo & length(unique(blockNo)) <= maxBlkNo){
			cleanDat[[i]]$Block <- factor(blockNo, levels = sort(unique(blockNo)))
		}  else {
			message(paste0("Assuming one block for trial:", i))
			cleanDat[[i]]$Block <- factor(1L, levels = 1L)
		}
		cleanDat[[i]] <- cleanDat[[i]][order(cleanDat[[i]][["Plot"]]),]

	}

	summaryL <- list()
	unrepSummaryL <- list()
	for(i in names(cleanDat)){
		lineInfo <- c("Line", "Entry")
		addEntry <- cleanDat[[i]][!duplicated(cleanDat[[i]][["Line"]]), lineInfo]
		smry <- oneYearOneLocSummary(cleanDat[[i]], traits = c("GrainYield", "TestWeight"), addInfo = dfInfo(addEntry, by = "Line"), sortHiLo = sortBy)
		if(length(smry)) {
			summaryL[[i]] <- smry
		# } else {
			# unrepSummaryL[[i]] <- cleanDat[[i]]
		}
	}	
	# if(length(unrepSummaryL)) returnL <- list(summary = summaryL, unrep = unrepSummaryL) else returnL <- summaryL
	returnL <- list(summary = summaryL)
	if(exportData) returnL <- c(returnL, list(data = cleanDat))
	return(returnL)
}