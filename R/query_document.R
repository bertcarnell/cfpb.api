# Copyright 2021 Robert Carnell

#' Get a CFPB Complaint by ID
#'
#' API docs:  https://cfpb.github.io/ccdb5-api/
#'
#' @param id (integer or character) the complaint ID to retrieve
#'
#' @return A list with the complaint details
#' @export
#'
#' @importFrom httr modify_url GET content
#' @importFrom jsonlite fromJSON
#'
#' @examples
#' \dontrun{
#'   query_document(id = "1234567")
#' }
query_document <- function(id)
{
  cfpb_query_path <- httr::modify_url(
    url = get_cfpb_url(),
    path = get_cfpb_url_path(as.character(id))
  )
  res <- httr::GET(cfpb_query_path)

  if (res$status_code == get_success_code())
  {
    text_res <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"))
    return(text_res)
  } else if (res$status_code == get_invalid_status_value())
  {
    cat(cfpb_query_path, "\n")
    stop(paste("Invalid status value.  HTTP return code:", res$status_code))
  } else
  {
    cat(cfpb_query_path, "\n")
    stop(paste("HTTP return code:", res$status_code))
  }
}
