## Query construction function to reduce code-reuse

cqc_query_construction <- function(query) {
  subscription_key <- getOption("cqc.subscription.key")

  if (is.null(subscription_key)) {
    stop("CQC Subscription Key not set. The API will reject your request")
  } else if (!grepl("&", query)) {
    #do nothing
  }

  query2 <- paste0(
    baseurl, query
  )



  # Make the GET request
  x <- httr::GET(query2, add_headers(`Ocp-Apim-Subscription-Key` = subscription_key))


  if (httr::status_code(x) != "200") {
      # Log the error message and URL or any other useful information
      error_text <- httr::content(x, "text", encoding = "UTF-8")
      error_message <- paste("Request returned error code:", httr::status_code(x), error_text)
      request_url <- query2  # or use x$url if available

      if (!exists("cqcr_errors", envir = .GlobalEnv)) {
        assign("cqcr_errors", data.frame(
          error_message = character(),
          url = character(),
          stringsAsFactors = FALSE
        ), envir = .GlobalEnv)
      }
      cqcr_errors <- rbind(get("cqcr_errors", envir = .GlobalEnv), data.frame(
        error_message = error_message,
        url = request_url,
        stringsAsFactors = FALSE
   ))
      assign("cqcr_errors", cqcr_errors, envir = .GlobalEnv)

      warning(paste(error_message, request_url))
      return(cqcr_errors)
    }
    else {
      # Proceed with fromJSON only if the request was successful
      suppressMessages(cont <- jsonlite::fromJSON(httr::content(x, "text")))

      # Return the parsed content
      cont
    }
}
