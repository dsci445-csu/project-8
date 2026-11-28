


library(httr)
library(readr)
library(dplyr)

key     <- Sys.getenv("FIRMS_KEY")
product <- "VIIRS_SNPP_SP"            # 375 m, standard-processing archive
bbox    <- "-124.5,32.5,-114.1,42.0"  # California: W,S,E,N
chunk   <- 5                           # the API allows at most 5 days per request
starts  <- seq(as.Date("2019-01-01"), as.Date("2024-12-31"), by = paste(chunk, "days"))

stopifnot(nchar(key) > 0)
dir.create("data/raw/firms", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

fetch_chunk <- function(d) {
  f <- file.path("data/raw/firms", paste0(d, ".csv"))
  if (file.exists(f)) return(invisible(f))
  url <- sprintf("https://firms.modaps.eosdis.nasa.gov/api/area/csv/%s/%s/%s/%d/%s",
                 key, product, bbox, chunk, d)
  for (i in 1:3) {
    r <- tryCatch(GET(url, timeout(60)), error = function(e) {
      message("Connection error for ", d, ": ", conditionMessage(e)); NULL })
    if (!is.null(r)) {
      txt <- content(r, "text", encoding = "UTF-8")
      if (status_code(r) == 200 && startsWith(txt, "latitude")) {
        writeLines(txt, f)
        return(invisible(f))
      }
      warning("Status ", status_code(r), " for ", d, ": ", substr(txt, 1, 100))
    }
    Sys.sleep(5)
  }
  warning("Failed: ", d)
}

# Download everything (about 440 requests; finished chunks are skipped on a rerun)
invisible(lapply(starts, function(d) { fetch_chunk(d); Sys.sleep(0.5) }))

# Combine into one file
fires <- list.files("data/raw/firms", full.names = TRUE, pattern = "\\.csv$") |>
  lapply(read_csv, col_types = cols(.default = "c")) |>
  bind_rows() |>
  type_convert() |>
  filter(acq_date <= as.Date("2024-12-31")) |>
  distinct()

write_csv(fires, "data/processed/firms_ca_raw.csv")
nrow(fires)