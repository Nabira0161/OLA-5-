library(tidyverse)

# Indlæs forsøg 1 (gå frem og tilbage, 10 passager)
f1 <- read_csv("datasets/Test_1_g_frem_og_tilbage.csv",
               col_types = cols(time = col_character()))

# Saml dato og klokkeslæt til et tidspunkt (med millisekunder)
f1 <- f1 |>
  mutate(tid = ymd_hms(paste(date, time), tz = "Europe/Copenhagen"))

# Tid i sekunder fra forsøgets start
f1 <- f1 |>
  mutate(sek = as.numeric(tid - min(tid, na.rm = TRUE), units = "secs"))

# Find det laveste punkt i hver passage (sammenhængende målinger under 100 cm)
f1 <- f1 |>
  mutate(under = !is.na(distance_cm) & distance_cm < 100,
         passage = cumsum(under != lag(under, default = FALSE)))

dyk <- f1 |>
  filter(under) |>
  group_by(passage) |>
  slice_min(distance_cm, n = 1, with_ties = FALSE) |>
  ungroup()

# Fejlmålinger: urealistisk høje værdier
fejl <- f1 |> filter(distance_cm > 250)

# Plot
ggplot(f1, aes(x = sek, y = distance_cm)) +
  geom_hline(yintercept = 180, colour = "red", linetype = "dashed", linewidth = 0.7) +
  annotate("text", x = 0, y = 180, label = "Tom gang ≈ 180 cm",
           colour = "red", hjust = 0, vjust = -0.6, size = 3.5) +
  geom_line(colour = "grey40", linewidth = 0.4) +
  geom_point(size = 0.9, colour = "grey20") +
  geom_point(data = dyk, colour = "#1f77b4", size = 2.5) +
  geom_text(data = dyk, aes(label = round(distance_cm)),
            vjust = 1.8, size = 3.2, colour = "#1f77b4") +
  geom_point(data = fejl, colour = "orange", size = 2.5) +
  geom_text(data = fejl, aes(label = round(distance_cm)),
            vjust = -0.8, size = 3.2, colour = "orange") +
  scale_x_continuous(breaks = seq(0, 60, 5)) +
  scale_y_continuous(limits = c(0, 380), breaks = seq(0, 350, 50)) +
  labs(title = "Forsøg 1: gå frem og tilbage (10 passager)",
       subtitle = "Blå: laveste punkt i hver passage · Orange: fejlmålinger",
       x = "Tid (sekunder)", y = "Afstand (cm)",
       caption = "Kilde: egne målinger med HC-SR04, 30. november 2026") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank())

# Saml hver passage: start, slut og laveste afstand
passager <- f1 |>
  filter(under) |>
  group_by(passage) |>
  summarise(start = min(sek),
            slut = max(sek),
            min_afstand = min(distance_cm)) |>
  # Pause = tid fra forrige passage sluttede, til denne starter
  mutate(pause = start - lag(slut),
         # Støjregel: under 1 sekunds pause = samme person
         ny_person = is.na(pause) | pause >= 1,
         person = cumsum(ny_person))

passager

# Antal personer efter støjreglen
max(passager$person)

# Kontrol: tiden skal have decimaler (0.0, 0.2, 0.4 ...)
head(f1$sek, 10)


# Funktion: tæl personer i én fil med threshold og støjregel
tael_personer <- function(fil, graense = 100, min_pause = 1) {
  d <- read_csv(fil, col_types = cols(time = col_character())) |>
    mutate(tid = ymd_hms(paste(date, time), tz = "Europe/Copenhagen"),
           sek = as.numeric(tid - min(tid, na.rm = TRUE), units = "secs"),
           under = !is.na(distance_cm) & distance_cm < graense,
           passage = cumsum(under != lag(under, default = FALSE)))
  
  p <- d |>
    filter(under) |>
    group_by(passage) |>
    summarise(start = min(sek), slut = max(sek)) |>
    mutate(pause = start - lag(slut),
           ny_person = is.na(pause) | pause >= min_pause)
  
  # Returnér antal både uden og med støjregel
  tibble(uden_stoejregel = nrow(p),
         med_stoejregel = sum(p$ny_person))
}

# Kør på alle tre forsøg
resultater <- tibble(
  forsoeg = c("1. Gå frem og tilbage",
              "2. Hurtigt frem og tilbage",
              "3. Side om side, kryds"),
  fil = c("datasets/Test_1_g_frem_og_tilbage.csv",
          "datasets/Test_2_g_hurtigt_frem_og_tilbage.csv",
          "datasets/test_3_g_side_om_side_kryds.csv"),
  faktisk = 10
) |>
  mutate(map_dfr(fil, tael_personer))

resultater |> select(-fil)



# Test alle kombinationer af grænse og minimum-pause
grid_res <- expand_grid(graense = c(80, 90, 100, 120, 150),
                        min_pause = c(0.5, 1, 1.5, 2, 3),
                        resultater |> select(forsoeg, fil)) |>
  mutate(antal = pmap_int(list(fil, graense, min_pause),
                          \(f, g, m) tael_personer(f, g, m)$med_stoejregel))

# Én række pr. kombination, én kolonne pr. forsøg
oversigt <- grid_res |>
  mutate(forsoeg = str_sub(forsoeg, 1, 1)) |>
  select(-fil) |>
  pivot_wider(names_from = forsoeg, values_from = antal,
              names_prefix = "forsoeg_") |>
  mutate(fejl_i_alt = abs(forsoeg_1 - 10) + abs(forsoeg_2 - 10) + abs(forsoeg_3 - 10))

# Sortér: bedste kombinationer øverst
oversigt |> arrange(fejl_i_alt) |> print(n = 25)



# Funktion: behandl én fil og giv hver passage et personnummer
behandl <- function(fil, navn, graense = 80, min_pause = 1) {
  d <- read_csv(fil, col_types = cols(time = col_character())) |>
    mutate(tid = ymd_hms(paste(date, time), tz = "Europe/Copenhagen"),
           sek = as.numeric(tid - min(tid, na.rm = TRUE), units = "secs"),
           under = !is.na(distance_cm) & distance_cm < graense,
           passage = cumsum(under != lag(under, default = FALSE)),
           forsoeg = navn)
  
  p <- d |>
    filter(under) |>
    group_by(passage) |>
    summarise(start = min(sek), slut = max(sek)) |>
    mutate(pause = start - lag(slut),
           ny_person = is.na(pause) | pause >= min_pause,
           person = cumsum(ny_person)) |>
    select(passage, person)
  
  left_join(d, p, by = "passage")
}

# Kør på alle tre forsøg
alle <- pmap_dfr(list(resultater$fil, resultater$forsoeg), behandl)

# Laveste punkt for hver talt person
personer <- alle |>
  filter(!is.na(person)) |>
  group_by(forsoeg, person) |>
  slice_min(distance_cm, n = 1, with_ties = FALSE) |>
  ungroup()

# Antal talt pr. forsøg
antal <- personer |>
  count(forsoeg, name = "talt") |>
  mutate(etiket = paste0("Algoritmen: ", talt, "  ·  Faktisk: 10"))

# Samlet plot
p_alle <- ggplot(alle, aes(x = sek, y = distance_cm)) +
  geom_hline(yintercept = 180, colour = "grey60", linetype = "dashed") +
  geom_hline(yintercept = 80, colour = "red", linetype = "dashed", linewidth = 0.7) +
  geom_line(colour = "grey40", linewidth = 0.3) +
  geom_point(size = 0.7, colour = "grey20") +
  geom_point(data = personer, colour = "#1f77b4", size = 2.3) +
  geom_text(data = personer, aes(label = person),
            vjust = 1.9, size = 3, colour = "#1f77b4") +
  geom_text(data = antal, aes(x = Inf, y = Inf, label = etiket),
            hjust = 1.05, vjust = 1.5, size = 3.5, fontface = "bold",
            inherit.aes = FALSE) +
  facet_wrap(~ forsoeg, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 80, 5)) +
  scale_y_continuous(limits = c(0, 380), breaks = seq(0, 350, 100)) +
  labs(title = "Threshold-algoritme på tre kontrollerede forsøg",
       subtitle = "Rød linje: grænse 80 cm · Grå linje: tom gang ≈ 180 cm\nBlå tal: talte personer (støjregel: pause under 1 sek. = samme person)",
       x = "Tid (sekunder)", y = "Afstand (cm)",
       caption = "Kilde: egne målinger med HC-SR04, 30. november 2026") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold", hjust = 0),
        panel.grid.minor = element_blank())

# Vis plottet og gem det som billede til rapporten
print(p_alle)
ggsave("plot_alle_forsoeg.png", p_alle, width = 10, height = 8, dpi = 300)


# Funktion: lav ét plot for ét forsøg
lav_plot <- function(navn) {
  d  <- filter(alle, forsoeg == navn)
  pp <- filter(personer, forsoeg == navn)
  a  <- filter(antal, forsoeg == navn)
  
  ggplot(d, aes(x = sek, y = distance_cm)) +
    geom_hline(yintercept = 180, colour = "grey60", linetype = "dashed") +
    geom_hline(yintercept = 80, colour = "red", linetype = "dashed", linewidth = 0.7) +
    geom_line(colour = "grey40", linewidth = 0.3) +
    geom_point(size = 0.9, colour = "grey20") +
    geom_point(data = pp, colour = "#1f77b4", size = 2.5) +
    geom_text(data = pp, aes(label = person),
              vjust = 1.9, size = 3.3, colour = "#1f77b4") +
    scale_x_continuous(breaks = seq(0, 80, 5)) +
    scale_y_continuous(limits = c(0, 380), breaks = seq(0, 350, 50)) +
    labs(title = paste("Forsøg", navn),
         subtitle = paste0(a$etiket,
                           "\nRød linje: grænse 80 cm · Grå linje: tom gang ≈ 180 cm · Blå tal: talte personer"),
         x = "Tid (sekunder)", y = "Afstand (cm)",
         caption = "Kilde: egne målinger med HC-SR04, 30. november 2026") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank())
}

# Lav og gem ét plot pr. forsøg
for (i in seq_along(resultater$forsoeg)) {
  p <- lav_plot(resultater$forsoeg[i])
  print(p)
  ggsave(paste0("plot_forsoeg_", i, ".png"), p, width = 10, height = 5, dpi = 300)
}
