#' oneYearOneLocSummary function
#'
#' function to analyze trial data and return a trial summary with lines treated as fixed (BLUE) and random (BLUP). LSD and CV is returned with the BLUEs and a broad-sense heritability and the error standard deviation are returned with the BLUPs.
#'
#' @param dF data.frame of trial data. Variables "Trial", "Line", "Entry", "Block", "plot_name" must be included. plot_name is must be of the form Test_Year_Location.
#' @param traits character vector of traits to analyze.  
#' @param sortHiLo Trait by which to sort summary high to low. Leave NULL to sort by entry. Default is NULL
#' @param sortLoHi Trait by which to sort summary low to high. Leave NULL to sort by entry. Default is NULL
#' @param allowDupEnt logical. Should duplicated entries be allowed? Useful for the same line from different seed sources. default is TRUE
#' @param unitSep character. separator for units. Typically this is either a space, parenthesis, or in line with T3, a pipe. default is "|"
#' @param verbose logical. Default is TRUE
#' @param fixed [value]. Default is NULL
#' @param random [value]. Default is NULL
#' @param printFit logical. Should the model fit be printed to stdout? Default is FALSE
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
oneYearOneLocSummary <- function(dF, traits, sortHiLo = NULL, sortLoHi = NULL, allowDupEnt = TRUE, unitSep = "|", verbose = FALSE, fixed = NULL, random = NULL, printFit = FALSE, ...){
	# dF = sil[vars]; traits = qtraits; addInfo = dfInfo(addEntry, by = "Line"); sortHiLo = sortby; sortLoHi = NULL; unitSep = "|"; allowDupEnt = TRUE
	# dF = sil[vars]; traits = qtraits
	if(!all(c("Trial", "Line",  "Block", "plot_name") %in% names(dF))) stop("input data.frame must have columns 'Trial', 'Line', 'Block' and 'plot_name'") # need to update this! got distrcted and didnt finish
	traits <- gsub("\\s*\\(.*|\\s*\n|\\|.*", "", traits)
	# trtCols <- grep(paste(traits, collapse = "|"), names(dF))
	trtCols <- sapply(traits, function(x) grep(paste0("^", x), names(dF)))
	trtCols <- unlist(trtCols[sapply(trtCols, length) > 0])
	if(is.null(trtCols)) stop("traits provided are not in the data.frame!")

	numtrait <- sapply(dF[trtCols], is.numeric)
	charTrtCols <- trtCols[!numtrait]
	trtCols <- trtCols[numtrait]
	
	traits <- traits[traits %in% names(trtCols)]
	traitNames <- names(dF)[trtCols]


	# names(dF)[names(dF) %in% traitNames] <- gsub("\n.*", "", names(dF)[names(dF) %in% traitNames])
	names(dF)[names(dF) %in% traitNames] <- trimws(gsub("\n.*|\\(.*|\\|.*", "", names(dF)[names(dF) %in% traitNames]))

	trtnu <- cleanTraitNames(traitNames)

	printTrait <- NULL

	trials <- unique(dF$Trial)
	
	estL <- list()
	for(j in trials){
		# j <- trials[3]
		dfj <- dF[dF$Trial == j,]

		lineVar <- names(dfj)[grep("^line", names(dfj), ignore.case = TRUE)] 
		if(lineVar != "Line") names(dfj)[names(dfj) == lineVar] <- "Line"


		if(any(grepl("^ent", names(dfj)))) {
			entVar <- names(dfj)[grep("^ent", names(dfj), ignore.case = TRUE)]
			lineEnt <- unique(dfj[c(lineVar, entVar)])
			lineEnt <- lineEnt[order(lineEnt[[entVar]]),]

			if(any(duplicated(lineEnt[[lineVar]])) & !allowDupEnt){
				message(paste0("Duplicate entries found in ", unique(dfj$Trial), "! Each duplicate entry will be treated as a separate line. Use allowDupEnt = TRUE to ignore\n"))
				dupEnt <- lineEnt[[lineVar]][duplicated(lineEnt[[lineVar]])]
				isDup <- lineEnt[[lineVar]] %in% dupEnt
				lineEnt[[lineVar]][isDup] <- paste0(lineEnt[[lineVar]][isDup], "_Entry", lineEnt[[entVar]][isDup])
			}
			dfj$Line <- factor(dfj$Line, levels = unique(lineEnt$Line))
		} else {
			dfj$Line <- factor(dfj$Line, levels = unique(dfj$Line))
		}
		# entVar <- names(dfj)[grep("^ent", names(dfj), ignore.case = TRUE)]
		# if(entVar != "Entry") names(df)[names(df) == entVar] <- "Entry"
		# lineEnt <- unique(dfj[c("Line", "Entry")])
		# lineEnt <- lineEnt[order(lineEnt[["Entry"]]),]

		naLine <- is.na(dF$Line)

		if(any(!is.na(dfj[charTrtCols]))){
			lineEntNotes <- compileNotes(dfj, charTrtCols)
			addNotes <- TRUE
		} else {
			addNotes <- FALSE
		}

		if(any(table(dfj$Line) > 1) & any(!is.na(dfj[trtCols]))){

			if(any(naLine)){
				nadF <- dfj[naLine, "plot_name"]
				dfj <- dfj[!naLine, ]
				message("The following plots did not have a value for 'Line', and were removed from the data set:")
				print(nadF)
			}

			# if(any(duplicated(lineEnt[["Line"]])) & !allowDupEnt){
			# 	message(paste0("Duplicate entries found in ", j, "! Each duplicate entry will be treated as a separate line. Use allowDupEnt = TRUE to ignore\n"))
			# 	dupEnt <- lineEnt[["Line"]][duplicated(lineEnt[["Line"]])]
			# 	isDup <- lineEnt[["Line"]] %in% dupEnt
			# 	lineEnt[["Line"]][isDup] <- paste0(lineEnt[["Line"]][isDup], "_Entry", lineEnt[["Entry"]][isDup])
			# }

			# dfj$Line <- factor(dfj$Line, levels = unique(lineEnt$Line))
			dfj$Trial <- factor(dfj$Trial, levels = unique(dfj$Trial))
			dfj$Block <- factor(dfj$Block, levels = unique(dfj$Block))

			BLUP <- list()
			BLUE <- list()

			sortHiLoTrt <- NULL
			sortLoHiTrt <- NULL
			for(i in traits){
				# i = traits[[5]]
				dfij <- whichTrials(dfj, i)
				dfij <- dfij[!is.na(dfij[[i]]),] # added after last years analysis to deal with traits measured in one loc, one block. 
				if(nrow(dfij) == 0){
					message(paste0("No records for trial: ", j, " trait: ", i, ". Skipping to next trait..."))
					next
				} else {
					message(paste0("Running analyses for trial: ", j, " trait: ", i))
				}

				whichNameUnit <- which(traits == i)
				# whichNameUnit <- grep(i, traitNames)
				traitNameUnit <- trimws(paste(sapply(trtnu, "[[", whichNameUnit), collapse = unitSep))
				if(!is.null(sortHiLo)){
					if(length(grep(sortHiLo, i, ignore.case = TRUE))) {
						sortHiLoTrt <- traitNameUnit
					}
				} else if(!is.null(sortLoHi)){
					if(length(grep(sortLoHi, i, ignore.case = TRUE))) {
						sortLoHiTrt <- traitNameUnit
					}
				}
				if(sum(table(dfij$Line) > 1) > 1){

					if(length(unique(dfij$Trial)) == 1 & length(unique(dfij$Block)) == 1){
						fixFormi <- paste0("~ Line", fixed)
						mixFormi <- paste0("~ (1|Line)", random)
					} else if(length(unique(dfij$Trial)) == 1){
						fixFormi <- paste0("~ Block + Line", fixed)
						# mixFormi <- "~ (1|Block) + (1|Line)"
						mixFormi <- paste0("~ Block + (1|Line)", random) # Block is fixed here since there usually isnt more than 2 or 3 blocks per, fixed)
					} else {
						fixFormi <- paste0("~ Trial + Trial:Block + Line", fixed)
						mixFormi <- paste0("~ Trial + (1|Trial:Block) + (1|Line)", random)
					}

					form <- formula(paste0("`", i, "`", fixFormi))
					if(printFit){
						fixedFit <- lm(form, data = dfij)
						print(summary(fixedFit))
					}

					BLUE[[traitNameUnit]] <- fitlsmeans(form, "Line", data = dfij)

					rform <- formula(paste0("`", i, "`", mixFormi))
					BLUP[[traitNameUnit]] <- fitBlupH2(rform, "Line", addMu = TRUE, data = dfij)

				} else {
					unr <- dfij[[i]]
					names(unr) <- dfij[["Line"]]
					LineLev <- levels(dfj[["Line"]])
					unr[LineLev[!LineLev %in% names(unr)]] <- NA
					unr <- unr[LineLev]	
					BLUE[[traitNameUnit]] <- list(BLUE = unr, mean = mean(unr), CV = NA, LSD = NA)
					BLUP[[traitNameUnit]] <- list(BLUP = unr, mean = mean(unr), h2 = NA, sigma = NA)
					message(paste0(i, " is unreplicated (only scored in one environment and/or rep). Returning raw phenotypes"))
				}
				
			}

			if (length(BLUE)){			
				# lsmeansTable <- makeBLUtab(BLUE, sortHiLo = sortHiLo, sortLoHi = sortLoHi, addInfo = dfInfo(addEntry, by = "Line"))
				# blupTable <- makeBLUtab(BLUP, sortHiLo = sortHiLo, sortLoHi = sortLoHi, addInfo = dfInfo(addEntry, by = "Line"))
				lsmeansTable <- makeBLUtab(BLUE, sortHiLo = sortHiLoTrt, sortLoHi = sortLoHiTrt, ...)
				blupTable <- makeBLUtab(BLUP, sortHiLo = sortHiLoTrt, sortLoHi = sortLoHiTrt, ...)
				names(lsmeansTable)[names(lsmeansTable) == "effect"] <- "Line"
				names(blupTable)[names(blupTable) == "effect"] <- "Line"
				if(addNotes){
					lsmeansTable <- mergeNotes(lsmeansTable, lineEntNotes)
					blupTable <- mergeNotes(blupTable, lineEntNotes)
				}
				if (is.null(sortHiLoTrt) & is.null(sortLoHiTrt) & "Entry" %in% names(lsmeansTable)) {
					# I am a little surprised the stats at bottom dont mess this up. may need to make more robust. 
					lsmeansTable <- lsmeansTable[order(lsmeansTable[["Entry"]]),]
					blupTable <- blupTable[order(blupTable[["Entry"]]),]
				# use of mergeNotes should fix this need to resort afterward.
				# } else if (!is.null(sortByTrt) & addNotes) {
				# 	if(!is.null(sortHiLo)) neg <- -1 else neg <- 1
				# 	lsmeansTable <- lsmeansTable[order(neg * lsmeansTable[[sortByTrt]]),]
				# 	blupTable <- blupTable[order(neg * lsmeansTable[[sortByTrt]]),]
				}
				estL[[j]] <- list(BLUE = lsmeansTable, BLUP = blupTable)
			} else {
				message(paste0(unique(dfj$Trial), " has no numeric phenotypes. Returning nothing"))
			}
		} else {
			message(paste0(unique(dfj$Trial), " is an unreplicated trial. Returning nothing"))
		}
	}
	return(estL)
}