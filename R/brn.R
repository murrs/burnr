#' Title
#'
#' @param qnames
#' @param years
#' @param man
#' @param dataLocation
#' @param weightVars
#'
#' @returns
#'
#' @details
#'
#' @export
#'
#' @examples
#'

brn <- function(qnames, years, man, dataLocation, weightVars = NULL){
  if(is.numeric(years)){
    qmd.qn.yr <- lapply(qnames, subsetQMDByNameAndYears,
                        years = years, qmd = qmd)[[1]]
  }
  else if(is.list(years)){
    if(length(years) != length(qnames)){
      stop("years must a be a list with the same number of elements as qnames")
    }
    #TODO list input for years
  }
  else{stop("years must be a numeric vector or a list.")}
  dnames <- lapply(qmd.qn.yr, dnamesFromQMD.qn)
  rnames <- lapply(qmd.qn.yr, rnamesFromQMD.qn)
  questionTypes <- lapply(qmd.qn.yr, questionTypesFromQMD.qn)

  surveyResponses <- read_census_responses(dataLocation, years,
                                           colSelect = rnames,
                                           weightVar = weightVars)
  #For now I am creating the column select vector.  In the future rname needs
  #  to refer to the actual name in the data set.  Pre 2022 the names don't
  #  have a format that unifies select multiple quesiton options from a single
  #  question.


  out <- list(qnames = qnames,
              years = years,
              questionTypes = questionTypes,
              surveyResponses = surveyResponses)
  class(out) <- "brn"
  return(out)
}


read_census_responses <- function(dataLocation, years, colSelect = NULL, weightVar = NULL, ...){
  censusFiles <- list.files(dataLocation, recursive = TRUE)
  availableYears <- as.numeric(stringr::str_extract(censusFiles, "(?<=(year\\=))([0-9]{4})"))
  censusFilesKeep <- censusFiles[availableYears %in% years]
  fullPaths <- paste0(dataLocation, "/", censusFilesKeep)
  #TODO implement the ... for additional arguments passed to read_parquet() with match.args and do.call for read_parquet
  if(is.null(colSelect)){
    out <- lapply(fullPaths, arrow::read_parquet)
  }
  else{
    if(length(colSelect) != length(fullPaths)){
      stop("The number of years requested does not match the length of the list for columns.  Check to make sure the years are correct.")
    }
    if(is.null(weightVar)){
      sapply(fullPaths, guess_weight_var)
    }
    else{
      if(length(colSelect) != length(weightVar)){
        stop("Length of colSelect should be the same as the length of weightVar.  Each dataset needs a weight variable requested.  Set weightVar=NULL to automatically select the weight varaiable.")
      }
      colSelect <- lapply(1:length(colSelect),
                          function(j, colSelect, weightVar){
                            c(colSelect[[j]], weightVar[j])
                          },
                          colSelect = colSelect, weightVar = weightVar)
    }
    out <- lapply(1:length(fullPaths), function(i){read_parquet(file = fullPaths[i], col_select = colSelect[[i]])})
  }
  out <- lapply(out, as.data.table)
  names(out) <- paste0("year", years)
  return(out)
}

guess_weight_var <- function(path){
  censusColNames <- arrow::open_dataset(sources = path)$schema$names
  out <- censusColNames[censusColNames %in% c("weight", "weightbmorg",
                                              "weightbmorg1", "weightbfarrival",
                                              "weights")][1]
  if(is.null(out)){
    out <- censusColNames[grepl("(weight)|(wt)", tolower(censusColNames))][1]
    if(is.null(out)){
      stop("No weight variable found.  Check to validity of data file.")
    }
  }
  return(out)
}

subsetQMDByNameAndYears <- function(qname, years, qmd){
  qnames.all <- sapply(qmd[[1]], getElement, name = "qname")
  qmd.qname <- qmd[[1]][qnames.all == qname]
  allYears <- lapply(qmd.qname, function(x){
    sapply(getElement(x, name = "years"), getElement, name = "year")
  })
  qmd.qname.years <- lapply(1:length(qname),
                            function(i, qmd.qname, allYears, years){
                              selectQMDYears(qmd.qname[i], allYears[i], years)
                            }, qmd.qname = qmd.qname, allYears = allYears,
                            years = years)
  names(qmd.qname.years) <- qname
  return(qmd.qname.years)
}

selectQMDYears <- function(qmd, yearsAvailable, yearsKeep){
  qmd$years <- qmd[[1]]$years[yearsAvailable %in% yearsKeep]
  return(qmd)
}

dnamesFromQMD.qn <- function(qmd.qn){
  out <- lapply(qmd.qn[[1]]$years, getElement, "qname")
  names(out) <- paste0("y", sapply(qmd.qn[[1]]$years, getElement, "year"))
  return(out)
}

rnamesFromQMD.qn <- function(qmd.qn){
  out <- lapply(qmd.qn[[1]]$years, rnamesFromQMD.qn.yr)
  names(out) <- paste0("y", sapply(qmd.qn[[1]]$years, getElement, "year"))
  return(out)
}

rnamesFromQMD.qn.yr <- function(qmd.qn.yr){
  sapply(qmd.qn.yr$responses, getElement, name = "rname")
}

questionTypesFromQMD.qn <- function(qmd.qn){
  out <- sapply(qmd.qn[[1]]$years, getElement, "questionType")
  names(out) <- paste0("y", sapply(qmd.qn[[1]]$years, getElement, "year") )
  return(out)
}
