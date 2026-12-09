# OLA5 – Opgave 3.2: Cumulative Link Model
# Kør OLA5_opgave3_1.R først

library(ordinal)

# ===============================================================
# OVERBLIK
#   Trin 6: vælg variable fra 2020
#   Trin 7: fjern "Ved ikke" og manglende tal
#   Trin 8: log af balancen og Figur 25
#   Trin 9: korrelation
#   Trin 10: standardiser
#   Trin 11: fuld model og drop1()          -> SVAR
#   Trin 12: reduceret model                -> SVAR
#   Trin 13: proportional odds-antagelsen
#   Trin 14: fordobling af balancen         -> SVAR
#   Trin 15: scenarier for balancen         -> SVAR
#   Trin 16: alder og branche               -> SVAR
#   Trin 17: validering af modellen         -> SVAR
#
# Variablene er valgt ud fra DI (2016) og DI (2019)
# ===============================================================


# 6. VÆLG VARIABLE FRA 2020
# 2020 har balancesum for 4474 virksomheder, 2021 kun for 499

clm_data <- data.frame(
  Laanemuligheder = svar,
  Antal_ansatte   = data[["Antal ansatte Cvr-nr."]],
  Afkastningsgrad = data[["Afkastningsgrad 2020 (%)"]],
  Soliditetsgrad  = data[["Soliditetsgrad 2020 (%)"]],
  Likviditetsgrad = data[["Likviditetsgrad 2020 (%)"]],
  Balance         = data[["Balance 2020 (1.000 kr)"]],
  Etableret       = data[["Etableringsdato"]],
  Branchekode     = data[["Branchekode primær"]]
)

colSums(is.na(clm_data))


# 7. FJERN "VED IKKE" OG MANGLENDE TAL

clm_data <- clm_data %>%
  filter(Laanemuligheder != "Ved ikke") %>%
  na.omit()

clm_data$Laanemuligheder <- ordered(clm_data$Laanemuligheder, levels = niveauer)

nrow(clm_data)                                  # 4423 = 4484 - 51 - 10


# 8. LOG AF BALANCEN OG FIGUR 25
# Balancen er meget skæv, så log giver de store virksomheder mindre vægt

summary(clm_data$Balance)
clm_data$Log_balance <- log(clm_data$Balance)

# Histogram med procent over søjlerne
hist_procent <- function(x, titel, x_akse) {
  h <- hist(x, breaks = 8, plot = FALSE)
  procent <- h$counts / sum(h$counts) * 100
  
  plot(h, freq = TRUE, main = titel, xlab = x_akse,
       ylab = "Antal virksomheder", col = "steelblue",
       ylim = c(0, max(h$counts) * 1.2), cex.main = 0.85)
  
  text(h$mids, h$counts,
       labels = ifelse(round(procent, 1) > 0,
                       paste0(formatC(procent, digits = 1, format = "f", decimal.mark = ","), " %"), ""),
       pos = 3, cex = 0.5)
}

# Seks figurer samlet
par(mfrow = c(2, 3), mar = c(4, 4, 3, 1), oma = c(5, 0, 3, 0))

hist_procent(clm_data$Antal_ansatte,   "Fordeling af antal ansatte",   "Antal ansatte (personer)")
hist_procent(clm_data$Afkastningsgrad, "Fordeling af afkastningsgrad", "Afkastningsgrad (%)")
hist_procent(clm_data$Soliditetsgrad,  "Fordeling af soliditetsgrad",  "Soliditetsgrad (%)")
hist_procent(clm_data$Likviditetsgrad, "Fordeling af likviditetsgrad", "Likviditetsgrad (%)")

# Balancen i grupper (mio. kr.)
balance_grupper <- cut(clm_data$Balance / 1000,
                       breaks = c(0, 5, 10, 25, 50, 100, Inf),
                       labels = c("0-5", ">5-10", ">10-25", ">25-50", ">50-100", ">100"))

antal_bal   <- table(balance_grupper)
procent_bal <- prop.table(antal_bal) * 100

soejler <- barplot(antal_bal,
                   main = "Fordeling af balancesum i 2020",
                   xlab = "Balancesum (mio. kr.)",
                   ylab = "Antal virksomheder",
                   col = "steelblue",
                   ylim = c(0, max(antal_bal) * 1.3),
                   cex.names = 0.55, cex.main = 0.85)

text(soejler, antal_bal,
     labels = paste0(antal_bal, "\n(", formatC(procent_bal, digits = 1, format = "f", decimal.mark = ","), " %)"),
     pos = 3, cex = 0.7)

hist_procent(clm_data$Log_balance, "Logaritmetransformeret balancesum", "ln(Balancesum i 1.000 kr.)")

mtext("Antal ansatte, likviditetsgrad og balancesum er højreskævt fordelt", side = 3, outer = TRUE, line = 1)
mtext("Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym",
      side = 1, outer = TRUE, line = 1, cex = 0.7)
mtext(paste("Egne beregninger. N =", nrow(clm_data)), side = 1, outer = TRUE, line = 2, cex = 0.7)

par(mfrow = c(1, 1), mar = c(5, 4, 4, 2), oma = c(0, 0, 0, 0))   # nulstil

# Gem plottet, der vises i Plots, som billede
dev.copy(png, "figur25.png", width = 2000, height = 1350, res = 200)
dev.off()
normalizePath("figur25.png")                         # viser, hvor billedet ligger


# 9. KORRELATION
# Mange regnskabstal måler det samme, så jeg tjekker for multikollinearitet

forklarende <- c("Antal_ansatte", "Afkastningsgrad", "Soliditetsgrad",
                 "Likviditetsgrad", "Log_balance")

round(cor(clm_data[forklarende]), 2)            # ansatte og log-balance: 0,55


# 10. STANDARDISER
# Gennemsnit 0 og sd 1, så koefficienterne kan sammenlignes

clm_std <- clm_data
clm_std[forklarende] <- scale(clm_data[forklarende])


# 11. FULD MODEL OG DROP1()

model <- clm(Laanemuligheder ~ Antal_ansatte + Afkastningsgrad +
               Soliditetsgrad + Likviditetsgrad + Log_balance,
             data = clm_std, link = "logit")

summary(model)

# >>> SVAR: kun log-balance og antal ansatte er signifikante (p < 0,001)
drop1(model, test = "Chi")


# 12. REDUCERET MODEL

model_red <- clm(Laanemuligheder ~ Antal_ansatte + Log_balance,
                 data = clm_std, link = "logit")

summary(model_red)

AIC(model, model_red)                           # 9691,1 mod 9688,6
anova(model_red, model)                         # p = 0,33

# >>> SVAR: odds ratio 4,89 for log-balance og 0,79 for ansatte (pr. sd)
round(exp(model_red$beta), 2)


# 13. PROPORTIONAL ODDS-ANTAGELSEN

nominal_test(model_red)                         # p < 0,001: antagelsen holder ikke


# 14. FORDOBLING AF BALANCEN
# En fordobling er log(2) på log-skalaen, divideret med sd for at passe til den standardiserede model

sd_log <- sd(clm_data$Log_balance)

# >>> SVAR: en fordobling af balancen giver ca. 2 gange så store odds
exp(model_red$beta["Log_balance"] * log(2) / sd_log)


# 15. SCENARIER FOR BALANCEN
# Sandsynlighed for hvert svar ved forskellige balancer, antal ansatte holdes på medianen

balancer <- c(1, 5, 25, 100, 500)               # mio. kr.
ansatte  <- median(clm_data$Antal_ansatte)      # 16

scenarier <- data.frame(
  Antal_ansatte = (ansatte - mean(clm_data$Antal_ansatte)) / sd(clm_data$Antal_ansatte),
  Log_balance   = (log(balancer * 1000) - mean(clm_data$Log_balance)) / sd_log
)

sandsynlighed <- predict(model_red, newdata = scenarier, type = "prob")$fit

scenarie_tabel <- data.frame(
  balance_mio = balancer,
  daarlige    = round((sandsynlighed[, 1] + sandsynlighed[, 2]) * 100, 1),
  neutrale    = round(sandsynlighed[, 3] * 100, 1),
  gode        = round((sandsynlighed[, 4] + sandsynlighed[, 5]) * 100, 1)
)

# >>> SVAR: ved 1 mio. er "dårlige" mest sandsynligt, fra ca. 2 mio. er "gode" det
scenarie_tabel
# >>> EKSAMEN: andre balancer, fx balancer <- c(2, 10, 50)


# 16. ALDER OG BRANCHE
# Feedback: prøv flere variable. Alder i 2020 og hovedbranche ud fra de to første cifre

clm_data$Alder <- 2020 - as.numeric(substr(clm_data$Etableret, 7, 10))   # "24-02-2003" -> 17

kode <- as.numeric(substr(sprintf("%06d", as.integer(clm_data$Branchekode)), 1, 2))   # 14620 -> "014620" -> 1
clm_data$Branche <- ifelse(kode >= 10 & kode <= 33, "Industri",
                           ifelse(kode >= 41 & kode <= 43, "Byggeri",
                                  ifelse(kode >= 49 & kode <= 53, "Transport", "Øvrige")))
clm_data$Branche <- factor(clm_data$Branche, levels = c("Byggeri", "Industri", "Transport", "Øvrige"))

summary(clm_data$Alder)                         # 10 til 70 år
table(clm_data$Branche)

clm_std$Alder   <- as.numeric(scale(clm_data$Alder))
clm_std$Branche <- clm_data$Branche

model_ekstra <- clm(Laanemuligheder ~ Antal_ansatte + Afkastningsgrad + Soliditetsgrad +
                      Likviditetsgrad + Log_balance + Alder + Branche,
                    data = clm_std, link = "logit")

# >>> SVAR: alder (p = 0,57) og branche (p = 0,88) er ikke signifikante
drop1(model_ekstra, test = "Chi")


# 17. VALIDERING AF MODELLEN
# Rammer modellen de rigtige svar bedre end at gætte på det mest almindelige?

nye_data  <- clm_std[, c("Antal_ansatte", "Log_balance")]
forudsagt <- predict(model_red, newdata = nye_data, type = "class")$fit

table(faktisk = clm_std$Laanemuligheder, forudsagt = forudsagt)

# >>> SVAR: modellen rammer 56,2 %, mod 44,6 %, hvis man altid gætter "Gode"
mean(as.character(forudsagt) == as.character(clm_std$Laanemuligheder)) * 100   # factor og ordered kan ikke sammenlignes direkte
mean(clm_std$Laanemuligheder == "Gode") * 100

# Forventet fordeling fra modellen mod den faktiske
sandsynlighed_alle <- predict(model_red, newdata = nye_data, type = "prob")$fit
round(colMeans(sandsynlighed_alle) * 100, 1)
round(prop.table(table(clm_std$Laanemuligheder)) * 100, 1)

