library(tidyverse)
library(DBI)
library(RMariaDB)

# Forbind til MySQL på AWS-serveren
con <- dbConnect(MariaDB(),
                 host = Sys.getenv("AWS_HOST"), port = 3306,
                 user = "hedi", password = Sys.getenv("AWSPW"),
                 dbname = "iot")

# Hent de tre forsøg (sensor-ID 101, 102, 103)
maalinger <- dbGetQuery(con, "
  SELECT location, distance_cm, measured_at
  FROM measurements
  WHERE location IN ('101', '102', '103')
  ORDER BY location, measured_at")

dbDisconnect(con)

# Klargør data
maalinger <- maalinger |>
  mutate(
    measured_at = as.numeric(measured_at),
    # -1 betyder 'ingen måling' (sensoren fik intet ekko)
    distance_cm = na_if(distance_cm, -1),
    forsoeg = recode(location,
                     "101" = "1. Gå frem og tilbage",
                     "102" = "2. Hurtigt frem og tilbage",
                     "103" = "3. Side om side, kryds")
  ) |>
  group_by(forsoeg) |>
  # Sekunder fra forsøgets start, beregnet ud fra Unix-tid i millisekunder
  mutate(sek = (measured_at - min(measured_at)) / 1000) |>
  ungroup()

# Algoritmen: threshold 80 cm + støjregel på 1 sekund
tael_df <- function(d, graense = 80, min_pause = 1) {
  d |>
    arrange(sek) |>
    mutate(under = !is.na(distance_cm) & distance_cm < graense,
           passage = cumsum(under != lag(under, default = FALSE))) |>
    filter(under) |>
    group_by(passage) |>
    summarise(start = min(sek), slut = max(sek)) |>
    mutate(pause = start - lag(slut),
           ny_person = is.na(pause) | pause >= min_pause) |>
    summarise(talt = sum(ny_person))
}

# Kør algoritmen på data fra databasen
resultat_db <- maalinger |>
  group_by(forsoeg) |>
  group_modify(~ tael_df(.x)) |>
  ungroup() |>
  mutate(faktisk = 10)

resultat_db