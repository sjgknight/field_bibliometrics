dsApiRequest_withskip <- function (token, endpoint = "https://app.dimensions.ai/api/dsl.json",
          query, step = 100, limit = 50000, verbose = FALSE, skip = 0)
{
  library(httr)
  library(jsonlite)

  l <- step
  s <- skip
  stop <- FALSE
  ds.limit <- 50000
  D <- list()
  cont <- n <- 0
  limit <- max(limit, 1)
  if (limit > ds.limit) {
    limit <- ds.limit
    cat("\nLimit is to high. Dimensions API rules do not allow to download more than 50.000 records for each query!\nNew limit is set to 50.000\n\n")
  }
  if (limit > l) {
    step_query <- paste0(" limit ", l, " skip ",
                         s)
  }
  else {
    step_query <- paste0(" limit ", limit, " skip ",
                         s)
  }
  Q <- paste0(query, step_query)
  while (!isTRUE(stop)) {
    cont <- cont + 1
    if (isTRUE(verbose)) {
      d <- POST(endpoint, add_headers(Authorization = paste0("JWT ",
                                                             token)), body = Q, encode = "json", verbose())
    }
    else {
      d <- POST(endpoint, add_headers(Authorization = paste0("JWT ",
                                                             token)), body = Q, encode = "json")
    }
    if (d$status_code != 200) {
      cat("\n Something goes wrong. Try to set verbose = TRUE to display th error log\n")
      error <- 1
      return(error)
    }
    DD <- fromJSON(content(d, "text", encoding = "UTF-8"),
                   simplifyVector = FALSE)
    item <- strsplit(query, " ")[[1]][2]
    n <- n + length(DD[[item]])
    D <- c(D, DD[[item]])
    if (cont == 1) {
      tot <- min(DD$`_stats`$total_count, limit)
    }
    if (tot <= (s + l)) {
      stop <- TRUE
    }
    else {
      s <- s + l
      if ((s + l) > limit) {
        l <- limit - s
      }
      step_query <- paste0(" limit ", l, " skip ",
                           s)
      Q <- paste0(query, step_query)
    }
    cat("Records: ", n, "of", tot, "\n")
  }
  P <- list(data = D, item = item, query = query, total_count = DD$`_stats`$total_count)
  return(P)
}
