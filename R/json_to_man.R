json_to_man <- function(json){
  qname <- json$qname[[1]]
  years <- lapply(json$years, json_years_to_man_years)

}
