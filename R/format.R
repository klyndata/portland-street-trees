# Text formatting.

fmt <- function(x, digits = 0) {
  formatC(x, format = "f", digits = digits, big.mark = ",")
}

fmt_percent <- function(x, digits = 1) paste0(fmt(x, digits), "%")

# Rounds for display without letting a few trees read as none.
fmt_small <- function(x, digits = 1, prefix = "under ", suffix = "") {
  smallest <- 10^-digits
  is_small <- !is.na(x) & x > 0 & x < smallest / 2
  paste0(ifelse(is_small, paste0(prefix, fmt(smallest, digits)), fmt(x, digits)), suffix)
}

fmt_metric <- function(x, metric) {
  m <- METRICS[[metric]]
  ifelse(is.na(x), "not enough to show", fmt_small(x, m$digits, suffix = m$suffix))
}

# "21st lowest", or plain "lowest" for the first.
lowest <- function(rank) if (rank == 1) "lowest" else paste(ordinal(rank), "lowest")

highest_need <- function(rank) {
  if (rank == 1) "highest need" else paste(ordinal(rank), "highest need")
}

ordinal <- function(n) {
  suffix <- if (n %% 100 %in% 11:13) {
    "th"
  } else {
    switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  }
  paste0(n, suffix)
}

# Capitalizes the first letter.
to_sentence <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

# Lower-cases the first letter for use mid-sentence, unless the name starts with a place.
to_mid_sentence <- function(x) {
  if (grepl("^(Norway|Japanese|American|European|Oregon)", x)) {
    return(x)
  }
  paste0(tolower(substr(x, 1, 1)), substring(x, 2))
}

# "Old Town/Chinatown" to "old_town_chinatown", for file names.
file_slug <- function(x) gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(x)))
