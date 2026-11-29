library(httr)
library(terra)
library(future.apply)

plan(sequential) # Clear any previous workers

# Use current working directory or project/data folder (avoiding hardcoded user paths)
out_csv <- "malaysia_climate_1964_2014.csv"

cat("Select your saved 'download.sh' file...\n")
lines <- readLines(file.choose())

urls <- regmatches(lines, regexpr("https://[^\"' ]+\\.nc4", lines))
urls <- unique(urls[nzchar(urls)])

if (length(urls) == 0) {
  stop("No .nc4 URLs found in the selected file.")
}

# Read Earthdata Bearer Token from environment variable (do NOT hardcode real tokens in GitHub)
token <- Sys.getenv("EARTHDATA_TOKEN", unset = "YOUR_EARTHDATA_BEARER_TOKEN")
if (!nzchar(token) || identical(token, "YOUR_EARTHDATA_BEARER_TOKEN")) {
  stop("Please set the EARTHDATA_TOKEN environment variable before running this script.")
}

done_dates <- character(0)
if (file.exists(out_csv)) {
  existing <- read.csv(out_csv, stringsAsFactors = FALSE)
  done_dates <- unique(existing$date)
}

all_dates <- as.character(
  as.Date(sub(".*\\.A(\\d{8})\\..*", "\\1", basename(urls)), format = "%Y%m%d")
)
rem_urls <- urls[!(all_dates %in% done_dates)]
cat("Already saved:", length(done_dates), "days | Remaining:", length(rem_urls), "days\n")

if (length(rem_urls) > 0) {
  # Quick 1-file check before launching workers so we see any error immediately
  test_resp <- GET(
    rem_urls[1],
    add_headers(Authorization = paste("Bearer", token)),
    timeout(60)
  )
  cat("Test HTTP status on 1st remaining file:", status_code(test_resp), "\n")
  if (status_code(test_resp) != 200) {
    stop(
      "Download failed with HTTP ", status_code(test_resp),
      ". Check that EARTHDATA_TOKEN is valid and not expired."
    )
  }
  
  process_one <- function(u, token) {
    library(httr)
    library(terra)
    
    date_str <- sub(".*\\.A(\\d{8})\\..*", "\\1", basename(u))
    date_fmt <- as.character(as.Date(date_str, format = "%Y%m%d"))
    tmp_nc <- tempfile(fileext = ".nc4")
    on.exit(unlink(tmp_nc), add = TRUE)
    
    resp <- tryCatch(
      GET(
        u,
        add_headers(Authorization = paste("Bearer", token)),
        write_disk(tmp_nc, overwrite = TRUE),
        timeout(90)
      ),
      error = function(e) NULL
    )
    
    if (!is.null(resp) && status_code(resp) == 200) {
      r <- rast(tmp_nc)
      r_sub <- crop(
        r[[c("Tair_f_tavg", "Rainf_f_tavg", "Wind_f_tavg", "Qair_f_tavg", "SWdown_f_tavg")]],
        ext(99.5, 119.5, 0.8, 7.5)
      )
      means <- global(r_sub, "mean", na.rm = TRUE)[, 1]
      
      return(data.frame(
        date      = date_fmt,
        temp_C    = means[1] - 273.15,
        rain_mm   = means[2] * 86400,
        wind_ms   = means[3],
        humidity  = means[4],
        solar_Wm2 = means[5],
        stringsAsFactors = FALSE
      ))
    }
    return(NULL)
  }
  
  # Use 3 workers (avoids NASA GESDISC rate-limiting) in batches of 30
  plan(multisession, workers = 3)
  batch_size <- 30
  batches <- split(rem_urls, ceiling(seq_along(rem_urls) / batch_size))
  
  for (b in seq_along(batches)) {
    res_list <- future_lapply(batches[[b]], process_one, token = token, future.seed = TRUE)
    valid_rows <- do.call(rbind, res_list[!sapply(res_list, is.null)])
    
    if (!is.null(valid_rows) && nrow(valid_rows) > 0) {
      write.table(
        valid_rows, out_csv, sep = ",", row.names = FALSE,
        col.names = !file.exists(out_csv), append = file.exists(out_csv)
      )
    }
    cat(
      "Batch", b, "of", length(batches), "done (+",
      ifelse(is.null(valid_rows), 0, nrow(valid_rows)), "rows saved)\n"
    )
  }
  
  plan(sequential)
}

if (file.exists(out_csv)) {
  final_df <- read.csv(out_csv, stringsAsFactors = FALSE)
  final_df <- final_df[!duplicated(final_df$date), ]
  final_df <- final_df[order(final_df$date), ]
  write.csv(final_df, out_csv, row.names = FALSE)
  cat("All done! Total clean rows:", nrow(final_df), "saved to:", file.path(getwd(), out_csv), "\n")
} else {
  cat("No output CSV found to finalize.\n")
}