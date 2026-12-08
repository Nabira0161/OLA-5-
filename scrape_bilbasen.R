# OLA5 Opgave 2: Scrape VW ID.5 og ID.7 fra Bilbasen og gem i MySQL
# Køres på Ubuntu af cron. Kodeordet ligger i ~/.Renviron.
# Nu med tryCatch, så en side der fejler ikke stopper kørslen.

library(DBI)
library(RMySQL)
library(chromote)
library(rvest)
library(stringr)
library(dplyr)

setwd("/home/ubuntu/OLA-5-")
Sys.setenv(TZ = "Europe/Copenhagen")

# logning: skriv tidspunkt og tekst i scrape_log.txt
logbesked <- function(tekst) {
  cat(format(Sys.time()), tekst, "\n", file = "scrape_log.txt", append = TRUE)
}

# de to søgninger
soegninger <- c(
  "ID.5" = "https://www.bilbasen.dk/brugt/bil/vw/id2315?fuel=3&includeengroscvr=true&includeleasing=false",
  "ID.7" = "https://www.bilbasen.dk/brugt/bil/vw/id2317?fuel=3&includeengroscvr=true&includeleasing=false"
)

# forbind til MySQL og start Chrome
con <- dbConnect(MySQL(), user = "root", password = Sys.getenv("MYSQL_PW"), dbname = "bilbasen_ola5_opgave2")
set_chrome_args(c(default_chrome_args(), "--no-sandbox"))
b <- ChromoteSession$new()

logbesked("Start")


# ---- funktion: scrape én søgning og returnér en dataframe -------------
scrape <- function(url) {
  df <- data.frame()
  
  for (side in 1:25) {
    # tryCatch: fejler en side, skrives fejlen i loggen, og vi går videre til næste side
    html <- tryCatch({
      b$Page$navigate(paste0(url, "&page=", side))
      Sys.sleep(5)
      read_html(b$Runtime$evaluate("document.documentElement.outerHTML")$result$value)
    }, error = function(e) {
      logbesked(paste("FEJL på side", side, ":", conditionMessage(e)))
      NULL
    })
    if (is.null(html)) next
    
    annoncer <- html_elements(html, "article[data-e2e='search-result-card']")   # én pr. bil
    if (length(annoncer) == 0) break
    
    link  <- annoncer |> html_element("a[data-e2e='search-result-link']") |> html_attr("href")   # link til bilen
    pris  <- annoncer |> html_element("[data-e2e='search-result-price']") |> html_text2()       # "379.900 kr."
    tekst <- annoncer |> html_element("[class*='ListingDetails_list']") |> html_text2()            # "10/2022 92.000 km 534 km ... El"
    
    side_df <- data.frame(
      carid   = str_extract(link, "[0-9]+$"),                                     # tallet sidst i linket
      aargang = as.integer(str_extract(str_extract(tekst, "[0-9]+/[0-9]+"), "[0-9]+$")),  # "10/2022" -> 2022
      km    = as.integer(gsub("\\D", "", str_extract(tekst, "[0-9.]+ km"))),            # "27.000 km" -> 27000
      price = as.integer(gsub("\\D", "", pris)),                                     # "379.900 kr." -> 379900
      link  = link
    ) |> filter(!is.na(carid), !is.na(price))
    
    if (all(side_df$carid %in% df$carid)) break   # ingen nye biler = sidste side
    df <- bind_rows(df, side_df) |> distinct(carid, .keep_all = TRUE)
  }
  df
}


# ---- kør hver søgning ---------------------------------------------------
for (model in names(soegninger)) {
  
  # cardf_new = det vi scraper i dag
  cardf_new <- scrape(soegninger[[model]])
  if (nrow(cardf_new) == 0) {                 # sikkerhed: ellers ville alle biler blive "solgt"
    logbesked(paste(model, ": FEJL - ingen biler fundet"))
    next
  }
  
  # cardf_old = det vi scrapede sidst (fra databasen)
  cardf_old <- dbGetQuery(con, paste0("
    SELECT o.carid, o.km, o.price
    FROM observation o JOIN bil b ON o.carid = b.carid
    WHERE b.model = '", model, "' AND o.sold = 0
      AND o.scrapedate = (SELECT MAX(scrapedate) FROM observation
                          WHERE carid = o.carid AND scrapedate < CURDATE())"))
  cardf_old$carid <- as.character(cardf_old$carid)
  
  # sammenlign
  nye      <- anti_join(cardf_new, cardf_old, by = "carid")   # nye biler
  solgte   <- anti_join(cardf_old, cardf_new, by = "carid")   # forsvundet = solgt
  aendrede <- inner_join(cardf_new, cardf_old, by = "carid", suffix = c("_new", "_old")) |>
    filter(price_new != price_old)                            # ny pris
  
  # gem dagens biler
  for (i in seq_len(nrow(cardf_new))) {
    dbExecute(con, paste0("INSERT IGNORE INTO bil VALUES (",
                          cardf_new$carid[i], ", '", model, "', ",
                          ifelse(is.na(cardf_new$aargang[i]), "NULL", cardf_new$aargang[i]), ", '", cardf_new$link[i], "')"))
    dbExecute(con, paste0("INSERT IGNORE INTO observation VALUES (",
                          cardf_new$carid[i], ", CURDATE(), NOW(), ",
                          ifelse(is.na(cardf_new$km[i]), "NULL", cardf_new$km[i]), ", ", cardf_new$price[i], ", 0)"))
  }
  
  # solgte biler: ny række med sold = 1 og dagens dato
  for (id in solgte$carid) {
    dbExecute(con, paste0("INSERT IGNORE INTO observation VALUES (", id, ", CURDATE(), NOW(), NULL, NULL, 1)"))
  }
  
  # log kørslen i tabellen koersel
  dbExecute(con, paste0("INSERT INTO koersel (tidspunkt, model, antal_biler, antal_nye, antal_aendret, antal_solgt) VALUES (NOW(), '",
                        model, "', ", nrow(cardf_new), ", ", nrow(nye), ", ", nrow(aendrede), ", ", nrow(solgte), ")"))
  
  # log prisændringer og resultat i logfilen
  for (i in seq_len(nrow(aendrede))) {
    logbesked(paste(model, "pris ændret:", aendrede$carid[i], aendrede$price_old[i], "->", aendrede$price_new[i]))
  }
  logbesked(paste(model, ":", nrow(cardf_new), "biler,", nrow(nye), "nye,",
                  nrow(aendrede), "ny pris,", nrow(solgte), "solgt"))
}

b$close()
dbDisconnect(con)
logbesked("Slut")