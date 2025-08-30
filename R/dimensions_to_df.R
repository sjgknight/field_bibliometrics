# Helper function to convert a named list to a named character vector
convert_to_char <- function(lst) {
  sapply(lst, function(x) if (length(x) == 0) NA else as.character(x), USE.NAMES = TRUE)
}

d2df_dynamic <- function(P, format = NULL) {
  n <- length(P)

  # Define default columns
  default_cols <- c(
    "AU", "AF", "TI", "SO", "SO_LIST", "LA", "DT", "DE", "ID",
    "AB", "C1", "RP", "OI", "FU", "CR", "ALT", "TC", "TCR",
    "PU", "SN", "J9", "JI", "PY", "VL", "IS", "DI", "PG", "SC",
    "OA", "URL", "DB", "AU_UN", "AU1_UN", "AU_CO", "AU1_CO", "SR_FULL"
  )

  # Initialize data frame
  df <- data.frame(matrix(NA, nrow = n, ncol = length(default_cols)), stringsAsFactors = FALSE)
  colnames(df) <- default_cols
  df$LA <- "English"
  df$DB <- "DIMENSIONS"

  pb <- utils::txtProgressBar(min = 1, max = n, initial = 1, char = "=")

  for (i in seq_len(n)) {
    utils::setTxtProgressBar(pb, i)

    a <- P[[i]]

    # Flatten lists to strings where needed
    flat_a <- sapply(a, function(x) {
      if (is.list(x)) {
        paste(sapply(x, function(y) ifelse(is.null(y), "NA", as.character(y))), collapse = "; ")
      } else {
        as.character(x)
      }
    }, USE.NAMES = TRUE)

    items <- names(flat_a)

    # Populate known columns
    df[i, intersect(items, colnames(df))] <- flat_a[intersect(items, colnames(df))]

    # Dynamically add additional columns for new keys
    additional_keys <- setdiff(items, colnames(df))
    for (key in additional_keys) {
      if (!key %in% colnames(df)) {
        df[[key]] <- NA
      }
      df[i, key] <- flat_a[key]
    }

    # Handle specific fields like authors
    if ("authors.last_name" %in% items && "authors.first_name" %in% items) {
      names_combined <- paste(flat_a["authors.last_name"], flat_a["authors.first_name"], sep = ", ")
      df$AF[i] <- paste(names_combined, collapse = ";")
    }

    if ("authors.affiliations.name" %in% items && "authors.affiliations.country" %in% items) {
      df$C1[i] <- paste(flat_a["authors.affiliations.name"], flat_a["authors.affiliations.country"], sep = ", ", collapse = ";")
    }
  }

  if (!is.null(format) && format == "bibliometrix") {
    DI <- df$DI
    URL <- df$URL
    df <- data.frame(lapply(df, toupper), stringsAsFactors = FALSE)
    df$DI <- DI
    df$URL <- URL
  }

  # Clean and convert numeric columns
  df$PY <- as.numeric(df$PY)
  df$TCR <- as.numeric(df$TCR)
  df$TCR[is.na(df$TCR)] <- 0
  df$TC <- as.numeric(df$TC)
  df$TC[is.na(df$TC)] <- 0

  df <- df[!is.na(df$DT), ]

  close(pb)
  return(df)
}
