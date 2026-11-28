

library(readr)
library(dplyr)
library(sf)
library(maps)

fires <- read_csv("data/processed/firms_ca_raw.csv")

# California boundary (buffered 5 km so coastal detections aren't clipped)
ca <- maps::map("state", "california", plot = FALSE, fill = TRUE) |>
  st_as_sf() |>
  st_transform(3310) |>
  st_buffer(5000) |>
  st_transform(4326)

# Keep only points inside California
pts    <- st_as_sf(fires, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
inside <- lengths(st_intersects(pts, ca)) > 0
fires  <- fires[inside, ]

# Quality filters
clean <- fires |>
  filter(type == 0,
         confidence != "l",    
         frp > 0) |>
  mutate(
    log_frp  = log(frp),
    datetime = as.POSIXct(sprintf("%s %04d", acq_date, acq_time),
                          format = "%Y-%m-%d %H%M", tz = "UTC"),
    year     = as.integer(format(acq_date, "%Y")),
    month    = as.integer(format(acq_date, "%m")),
    night    = daynight == "N"
  )

# High-intensity label: top 10% of FRP
frp_cut <- quantile(clean$frp, 0.90)
clean   <- clean |> mutate(high_frp = frp >= frp_cut)

cat("Rows kept:", nrow(clean), "of", nrow(fires), "\n")
cat("FRP threshold (MW):", round(frp_cut, 1), "\n")
print(table(clean$high_frp))

write_csv(clean, "data/processed/firms_ca_clean.csv")