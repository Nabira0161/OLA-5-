# OLA5 – Opgave 3.3: Medianbalance for dårlige, neutrale og gode svar
# Kør OLA5_opgave3_1.R og OLA5_opgave3_2.R først

# ===============================================================
# OVERBLIK
#   Trin 18: saml svarene i tre grupper og find medianen  -> SVAR
#   Trin 19: Figur 27
#
# Inspireret af figuren på side 6 i DI (2016)
# Median frem for gennemsnit, fordi balancen er skæv
# ===============================================================


# 18. TRE GRUPPER OG MEDIANBALANCE

grupper <- clm_data %>%
  mutate(gruppe = case_when(
    Laanemuligheder %in% c("Meget dårlige", "Dårlige") ~ "Dårlige",
    Laanemuligheder == "Neutrale"                      ~ "Neutrale",
    Laanemuligheder %in% c("Gode", "Meget gode")       ~ "Gode"),
    gruppe = factor(gruppe, levels = c("Dårlige", "Neutrale", "Gode"))) %>%
  group_by(gruppe) %>%
  summarise(antal      = n(),
            median_mio = median(Balance) / 1000) %>%
  mutate(andel = antal / sum(antal) * 100)

# >>> SVAR: 4,9 mio. (dårlige), 4,2 mio. (neutrale) og 19,4 mio. (gode)
grupper


# 19. FIGUR 27

figur27 <- ggplot(grupper, aes(x = gruppe, y = median_mio)) +
  geom_col(width = 0.6, fill = "steelblue") +
  geom_text(aes(label = paste0(
    formatC(median_mio, digits = 1, format = "f", decimal.mark = ","), " mio. kr.",
    "\nn = ", formatC(antal, format = "d", big.mark = ".", decimal.mark = ","),
    "\n", formatC(andel, digits = 1, format = "f", decimal.mark = ","), " %")),
    vjust = -0.5, size = 4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.4))) +
  labs(title = "Virksomheder med positive svar har en højere medianbalance",
       subtitle = "Regnskabsår 2020",
       x = "Vurdering af lånemuligheder",
       y = "Medianbalance (mio. kr.)",
       caption = "Kilde: Opgavens datasæt. Egne beregninger.\nInspiration: Dansk Industri (2016), s. 6.\nN = 4.423") +
  theme_minimal(base_size = 12) +
  theme(plot.caption = element_text(hjust = 0, size = 9, margin = margin(t = 20)),
        plot.caption.position = "plot")

figur27
ggsave("figur27.png", figur27, width = 9, height = 6, dpi = 300)
normalizePath("figur27.png")                    # viser, hvor billedet ligger
