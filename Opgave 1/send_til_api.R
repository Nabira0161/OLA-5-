# OBS: Er allerede kørt en gang. Kør ikke igen, ellers bliver målingerne dubleret i databasen.

library(tidyverse)
library(httr)

# Adressen på vores eget API på AWS-serveren
api_url <- paste0("http://", Sys.getenv("AWS_HOST"), ":8001/measurement")

# Funktion: send alle målinger fra én fil til API'et, ligesom boardet gør
send_fil <- function(fil, sensor) {
  d <- read_csv(fil, col_types = cols(time = col_character())) |>
    mutate(
      tid = ymd_hms(paste(date, time), tz = "Europe/Copenhagen"),
      # Unix-tid i millisekunder, uden videnskabelig notation
      measured_at = format(round(as.numeric(tid) * 1000), scientific = FALSE),
      # Boardet sender -1, når sensoren ikke får et ekko
      distance_cm = replace_na(distance_cm, -1)
    )
  
  for (i in seq_len(nrow(d))) {
    svar <- GET(api_url, query = list(
      distance_cm = d$distance_cm[i],
      sensor_id   = sensor,
      measured_at = d$measured_at[i]
    ))
    stop_for_status(svar)   # stop hvis API'et svarer med fejl
  }
  cat("Sendt", nrow(d), "målinger fra", fil, "\n")
}

# Send de tre forsøg med hvert sit sensor-ID
send_fil("datasets/Test_1_g_frem_og_tilbage.csv", 101)
send_fil("datasets/Test_2_g_hurtigt_frem_og_tilbage.csv", 102)
send_fil("datasets/test_3_g_side_om_side_kryds.csv", 103)
