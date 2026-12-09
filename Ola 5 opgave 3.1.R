# OLA5 – Opgave 3.1: Fordelingen af svar på lånemuligheder

library(dplyr)
library(ggplot2)

# ===============================================================
# OVERBLIK
#   Trin 1: hent data
#   Trin 2: kontrol af data
#   Trin 3: ensret svarene
#   Trin 4: fordeling uden "Ved ikke"      -> SVAR
#   Trin 5: Figur 24
# ===============================================================


# 1. HENT DATA

data <- read.csv2("regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
                  fileEncoding = "latin1",
                  check.names = FALSE)

dim(data)                                       # 4484 virksomheder


# 2. KONTROL AF DATA

names(data)[1]                                  # spørgsmålet er fiktivt
table(data[[1]], useNA = "ifany")               # "Dårlig" og "Dårlige" findes begge
sum(duplicated(data))                           # skal være 0


# 3. ENSRET SVARENE

svar <- data[[1]]
svar[svar == "Dårlig"] <- "Dårlige"

niveauer <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")

# "Ved ikke" kan ikke placeres på skalaen, så den nævnes kun i teksten
round(mean(svar == "Ved ikke") * 100, 1)        # 1,1 %

svar_fig <- factor(svar[svar != "Ved ikke"], levels = niveauer)
length(svar_fig)                                # 4433
sum(is.na(svar_fig))                            # skal være 0


# 4. FORDELING UDEN "VED IKKE"

antal   <- table(svar_fig)
procent <- prop.table(antal) * 100

round(procent, 1)

# >>> SVAR: 71,9 % svarer "Gode" eller "Meget gode", altså 7 af 10
sum(procent[c("Gode", "Meget gode")])
sum(procent[c("Dårlige", "Meget dårlige")])     # 10,1 %


# 5. FIGUR 24
par(mar = c(10, 4, 4, 2))

soejler <- barplot(procent,
                   main = "71,9 % af virksomhederne vurderer deres lånemuligheder positivt",
                   ylab = "Andel i procent",
                   col = "steelblue",
                   ylim = c(0, 50),
                   las = 2,
                   cex.names = 0.8)

# Procent over søjlerne
text(x = soejler,
     y = procent,
     labels = paste0(formatC(procent, digits = 1, format = "f", decimal.mark = ","), " %"),
     pos = 3,
     cex = 0.9)

# Kilde og antal
mtext("Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym",
      side = 1, line = 8, adj = 0, cex = 0.65)
mtext("Egne beregninger. N = 4.433 (uden 'Ved ikke')",
      side = 1, line = 9, adj = 0, cex = 0.65)

par(mar = c(5, 4, 4, 2))                        # nulstil margener

# Gem plottet, der vises i Plots, som billede
dev.copy(png, "figur24.png", width = 2000, height = 1350, res = 200)
dev.off()
normalizePath("figur24.png")                         # viser, hvor billedet ligger
