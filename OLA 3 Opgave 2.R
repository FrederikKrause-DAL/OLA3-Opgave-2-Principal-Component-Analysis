############################################################################
# OLA 3
# OPGAVE 2 – Principal Component Analysis
############################################################################

# ==========================================================================
# Pakker
# ==========================================================================

library(dkstat)
library(pls)
library(ggplot2)
library(scales)
library(stringr)

# ==========================================================================
# Hjælpefunktioner
# ==========================================================================

tekst_fra_id <- function(meta, variabel, id) {
  
  oplysninger <- meta$values[[variabel]]
  
  oplysninger$text[match(id, oplysninger$id)]
}

# Farver
farve_graa   <- "#B3B3B3"
farve_blaa   <- "#1F5FA8"
farve_orange <- "#D0603A"

# Dansk talformatering
dk <- function(x, acc = 0.01) {
  scales::number(
    x,
    accuracy = acc,
    decimal.mark = ",",
    big.mark = "."
  )
}

dk_akse <- scales::label_number(
  decimal.mark = ",",
  big.mark = "."
)

# Fælles tema
tema_dk <- function(base_size = 12) {
  
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = rel(1.15)
      ),
      plot.title.position = "plot",
      plot.subtitle = element_text(
        colour = "grey30",
        margin = margin(b = 10)
      ),
      plot.caption = element_text(
        hjust = 0,
        colour = "grey30",
        size = rel(0.75),
        lineheight = 1.1
      ),
      plot.caption.position = "plot",
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(
        colour = "grey92",
        linewidth = 0.3
      ),
      axis.title = element_text(
        colour = "grey30",
        size = rel(0.9)
      ),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_blank()
    )
}

# Mappe til eksport af figurer
dir.create(
  "OLA3_Figurer",
  showWarnings = FALSE
)

# ==========================================================================
# Dataindsamling – Forbrugerforventninger
# ==========================================================================

forv1_meta <- dst_meta("FORV1", lang = "da")

forv1_raw <- dst_get_data(
  table = "FORV1",
  query = list(
    INDIKATOR = "*",
    Tid = "*"
  ),
  meta_data = forv1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

forv1_raw <- as.data.frame(forv1_raw)

# Afgræns perioden
forv1_raw <- forv1_raw[
  forv1_raw$TID >= "2000M01" &
    forv1_raw$TID <= "2026M11",
]

# Udtræk spørgsmålenes koder
forv1_raw$kode <- sub(
  " .*", "", forv1_raw$INDIKATOR
)

# De 11 spørgsmål fra opgave 1
spg_navne <- c(
  "F2", "F3", "F4", "F5",
  "F6", "F7", "F8", "F9",
  "F10", "F12", "F13"
)

antal_spg <- length(spg_navne)

# Oversigt over spørgsmålenes fulde navne
spg_oversigt <- data.frame(
  kode = spg_navne,
  tekst = tekst_fra_id(
    forv1_meta,
    "INDIKATOR",
    spg_navne
  )
)

print(spg_oversigt)

# Kontrollér dubletter
stopifnot(
  !anyDuplicated(forv1_raw[, c("TID", "kode")])
)

# ==========================================================================
# Omstrukturering til bredt format
# ==========================================================================

forv1 <- data.frame(
  TID = sort(unique(forv1_raw$TID))
)

for (spm in spg_navne) {
  
  data_spm <- forv1_raw[
    forv1_raw$kode == spm,
  ]
  
  forv1[[spm]] <- data_spm$value[
    match(forv1$TID, data_spm$TID)
  ]
}

rownames(forv1) <- NULL

# Kontrollér de månedlige observationer
tid_num <- (
  as.integer(substr(forv1$TID, 1, 4)) * 12 +
    as.integer(substr(forv1$TID, 6, 7))
)

stopifnot(
  nrow(forv1) == 323,
  all(diff(tid_num) == 1),
  !anyNA(forv1)
)

print(head(forv1))
print(tail(forv1))

# ==========================================================================
# Omregning fra måneder til kvartaler
# ==========================================================================

maaned <- as.integer(
  substr(forv1$TID, 6, 7)
)

kvartal <- paste0(
  substr(forv1$TID, 1, 4),
  "K",
  ceiling(maaned / 3)
)

# Find komplette kvartaler
antal_maaneder <- table(kvartal)

hele <- kvartal %in% names(
  antal_maaneder[antal_maaneder == 3]
)

# Beregn kvartalsgennemsnit
forv1_kvt <- aggregate(
  forv1[hele, spg_navne],
  list(TID = kvartal[hele]),
  mean
)

# Vend fortegn på priser og arbejdsløshed
# Samme operationalisering som i opgave 1 og 4
forv1_kvt[, c("F6", "F7", "F8")] <-
  -forv1_kvt[, c("F6", "F7", "F8")]

# Sortér kronologisk
forv1_kvt <- forv1_kvt[
  order(forv1_kvt$TID),
]

rownames(forv1_kvt) <- NULL

# Kontrollér kvartalsdata
print(head(forv1_kvt))
print(tail(forv1_kvt))

dim(forv1_kvt)
range(forv1_kvt$TID)
colSums(is.na(forv1_kvt))




# ==========================================================================
# Dataindsamling – Husholdningernes forbrugsudgifter
# ==========================================================================

nkn1_meta <- dst_meta("NKN1", lang = "da")

nkn1 <- dst_get_data(
  table = "NKN1",
  query = list(
    TRANSAKT = tekst_fra_id(
      nkn1_meta, "TRANSAKT", "P31S14D"
    ),
    PRISENHED = tekst_fra_id(
      nkn1_meta, "PRISENHED", "LKV_M"
    ),
    "SÆSON" = tekst_fra_id(
      nkn1_meta, "SÆSON", "Y"
    ),
    Tid = "*"
  ),
  meta_data = nkn1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

# Behold kvartal og forbrugsudgifter
forbrug <- as.data.frame(
  nkn1[, c("TID", "value")]
)

names(forbrug) <- c("TID", "forbrug")

# Behold relevante kvartaler
forbrug <- forbrug[
  forbrug$TID >= "1999K1" &
    forbrug$TID <= "2026K3",
]

# Sortér kronologisk
forbrug <- forbrug[
  order(forbrug$TID),
]

rownames(forbrug) <- NULL

stopifnot(
  !anyDuplicated(forbrug$TID),
  all(is.finite(forbrug$forbrug))
)

# ==========================================================================
# Beregn årlig realvækst
# ==========================================================================

sidste_aar <- paste0(
  as.integer(substr(forbrug$TID, 1, 4)) - 1,
  substr(forbrug$TID, 5, 6)
)

forbrug_sidste_aar <- forbrug$forbrug[
  match(sidste_aar, forbrug$TID)
]

forbrug$vaekst <- (
  forbrug$forbrug / forbrug_sidste_aar - 1
) * 100

# Behold analyseperioden
forbrug <- forbrug[
  forbrug$TID >= "2000K1",
]

rownames(forbrug) <- NULL

stopifnot(
  all(is.finite(forbrug$vaekst))
)

print(head(forbrug))
print(tail(forbrug))



# ==========================================================================
# Samlet datagrundlag
# ==========================================================================

faelles <- sort(
  intersect(
    forv1_kvt$TID,
    forbrug$TID
  )
)

# Y – Årlig realvækst
y <- forbrug$vaekst[
  match(faelles, forbrug$TID)
]

# X – De 11 individuelle spørgsmål
X <- forv1_kvt[
  match(faelles, forv1_kvt$TID),
  spg_navne,
  drop = FALSE
]

# Saml modeldata
data.ml <- data.frame(
  TID = faelles,
  Forbrug = y,
  X
)

rownames(data.ml) <- NULL

# Kontrollér datagrundlaget
stopifnot(
  nrow(data.ml) == 107,
  ncol(X) == 11,
  !anyNA(data.ml)
)

dim(data.ml)
range(data.ml$TID)

print(head(data.ml))
print(tail(data.ml))


# ==========================================================================
# Opgave 2.1 – Principal Component Regression
# ==========================================================================

# Opret regressionsformlen
formel_pcr_2 <- reformulate(
  spg_navne,
  response = "Forbrug"
)

print(formel_pcr_2)

# Estimér PCR med alle 11 komponenter
pcr.fit <- pcr(
  formel_pcr_2,
  data = data.ml,
  ncomp = antal_spg,
  scale = TRUE,
  validation = "none"
)

print(summary(pcr.fit))

# ==========================================================================
# Forklaret variation i X
# ==========================================================================

# Forklaret variation for hver komponent
varians_x_2 <- as.numeric(
  explvar(pcr.fit)
)

# Kumulativ forklaret variation
pca_resultater_2 <- data.frame(
  komponent = 1:antal_spg,
  variation_X_pct = varians_x_2,
  kumulativ_X_pct = cumsum(varians_x_2)
)

print(pca_resultater_2, digits = 4)



# ==========================================================================
# Sammenligning af antal komponenter
# ==========================================================================

resultater_pcr_2 <- data.frame(
  komponenter = 1:antal_spg,
  variation_X_pct = cumsum(varians_x_2),
  R2 = NA_real_,
  adj_R2 = NA_real_,
  sigma = NA_real_,
  RMSE = NA_real_
)

n_2 <- nrow(data.ml)

# Samlet variation i Y
TSS_2 <- sum(
  (data.ml$Forbrug - mean(data.ml$Forbrug))^2
)

# Undersøg modeller med 1 til 11 komponenter
for (k in 1:antal_spg) {
  
  # Estimerede værdier med k komponenter
  estimeret <- drop(
    predict(
      pcr.fit,
      ncomp = k
    )
  )
  
  # Residualer
  fejl <- data.ml$Forbrug - estimeret
  
  # Residual sum of squares
  RSS <- sum(fejl^2)
  
  # Forklaringsgrad
  R2 <- 1 - RSS / TSS_2
  
  # Justeret forklaringsgrad
  adj_R2 <- 1 - (
    (1 - R2) * (n_2 - 1) /
      (n_2 - k - 1)
  )
  
  # Gem resultater
  resultater_pcr_2$R2[k] <- R2
  
  resultater_pcr_2$adj_R2[k] <- adj_R2
  
  resultater_pcr_2$sigma[k] <- sqrt(
    RSS / (n_2 - k - 1)
  )
  
  resultater_pcr_2$RMSE[k] <- sqrt(
    mean(fejl^2)
  )
}

print(resultater_pcr_2, digits = 4)


# ==========================================================================
# Referencemodeller fra opgave 1 og 4
# ==========================================================================

# DST's sammensatte indikator
data.ml$dst <- rowMeans(
  data.ml[, c("F2", "F3", "F4", "F5", "F9")]
)

# Vores egen indikator
data.ml$egen <- rowMeans(
  data.ml[, c("F4", "F10", "F12", "F13")]
)

# Første hovedkomponent
data.ml$pca <- as.numeric(
  scores(pcr.fit)[, 1]
)

# Estimér de fire modeller
modeller_reference_2 <- list(
  "DST" = lm(
    Forbrug ~ dst,
    data = data.ml
  ),
  
  "F10" = lm(
    Forbrug ~ F10,
    data = data.ml
  ),
  
  "Egen indikator" = lm(
    Forbrug ~ egen,
    data = data.ml
  ),
  
  "PCR med PC1" = lm(
    Forbrug ~ pca,
    data = data.ml
  )
)

# Saml resultaterne
reference_resultater_2 <- data.frame()

for (navn in names(modeller_reference_2)) {
  
  model <- modeller_reference_2[[navn]]
  
  s <- summary(model)
  
  reference_resultater_2 <- rbind(
    reference_resultater_2,
    data.frame(
      model = navn,
      R2 = s$r.squared,
      adj_R2 = s$adj.r.squared,
      sigma = s$sigma,
      RMSE = sqrt(
        mean(residuals(model)^2)
      )
    )
  )
}

print(reference_resultater_2, digits = 4)

# Vis den fulde regression med PC1
print(
  summary(modeller_reference_2[["PCR med PC1"]])
)




# ==========================================================================
# Historisk prognosetest – Expanding window
# ==========================================================================

# Hold 2026K3 uden for modelvalget
modelvalg_data_2 <- data.ml[
  data.ml$TID <= "2026K2",
]

# Første 40 kvartaler anvendes som træningsdata
start_2 <- 40

n_val_2 <- nrow(modelvalg_data_2)

# Antal historiske prognoser
antal_prognoser_2 <- n_val_2 - start_2

# Matrix til prognoser med 1-11 komponenter
prognoser_pcr_2 <- matrix(
  NA_real_,
  nrow = antal_prognoser_2,
  ncol = antal_spg
)

colnames(prognoser_pcr_2) <- paste0(
  "PCR_", 1:antal_spg
)

# Matrix til de tre referencemodeller
prognoser_ref_2 <- matrix(
  NA_real_,
  nrow = antal_prognoser_2,
  ncol = 3
)

colnames(prognoser_ref_2) <- c(
  "DST",
  "F10",
  "Egen indikator"
)

# ==========================================================================
# Gennemfør de historiske prognoser
# ==========================================================================

for (i in (start_2 + 1):n_val_2) {
  
  # Træningsdata – kun tidligere observationer
  traening <- modelvalg_data_2[
    1:(i - 1),
  ]
  
  # Kvartalet der skal forudsiges
  test <- modelvalg_data_2[i, ]
  
  # Placering i resultatmatricen
  j <- i - start_2
  
  # Genestimér PCA og PCR på træningsdata
  model_pcr <- pcr(
    formel_pcr_2,
    data = traening,
    ncomp = antal_spg,
    scale = TRUE,
    validation = "none"
  )
  
  # Prognoser med 1-11 komponenter
  prognoser_pcr_2[j, ] <- as.numeric(
    predict(
      model_pcr,
      newdata = test,
      ncomp = 1:antal_spg
    )
  )
  
  # Referencemodel – DST
  model_dst <- lm(
    Forbrug ~ dst,
    data = traening
  )
  
  # Referencemodel – F10
  model_f10 <- lm(
    Forbrug ~ F10,
    data = traening
  )
  
  # Referencemodel – egen indikator
  model_egen <- lm(
    Forbrug ~ egen,
    data = traening
  )
  
  # Gem prognoserne
  prognoser_ref_2[j, ] <- c(
    predict(model_dst, newdata = test),
    predict(model_f10, newdata = test),
    predict(model_egen, newdata = test)
  )
}

# Faktisk realvækst i testkvartalerne
faktisk_2 <- modelvalg_data_2$Forbrug[
  (start_2 + 1):n_val_2
]

# Testkvartaler
test_kvartaler_2 <- modelvalg_data_2$TID[
  (start_2 + 1):n_val_2
]

# Kontrollér resultaterne
stopifnot(
  antal_prognoser_2 == 66,
  !anyNA(prognoser_pcr_2),
  !anyNA(prognoser_ref_2)
)

# Saml historiske prognoser
backtest_2 <- data.frame(
  TID = test_kvartaler_2,
  faktisk = faktisk_2,
  prognoser_pcr_2,
  prognoser_ref_2,
  check.names = FALSE
)

print(head(backtest_2))
print(tail(backtest_2))

dim(backtest_2)



# ==========================================================================
# Evaluering af historiske prognoser
# ==========================================================================

# Funktion til beregning af prognosefejl
evaluer_prognose_2 <- function(faktisk, prognose) {
  
  fejl <- faktisk - prognose
  
  c(
    MAE = mean(abs(fejl)),
    RMSE = sqrt(mean(fejl^2)),
    gennemsnitlig_fejl = mean(fejl)
  )
}

# Evaluér de 11 PCR-modeller
validering_pcr_2 <- data.frame(
  komponenter = 1:antal_spg,
  MAE = NA_real_,
  RMSE = NA_real_,
  gennemsnitlig_fejl = NA_real_
)

for (k in 1:antal_spg) {
  
  validering_pcr_2[k, 2:4] <-
    evaluer_prognose_2(
      faktisk_2,
      prognoser_pcr_2[, k]
    )
}

# Evaluér referencemodellerne
validering_ref_2 <- data.frame(
  model = colnames(prognoser_ref_2),
  MAE = NA_real_,
  RMSE = NA_real_,
  gennemsnitlig_fejl = NA_real_
)

for (j in 1:ncol(prognoser_ref_2)) {
  
  validering_ref_2[j, 2:4] <-
    evaluer_prognose_2(
      faktisk_2,
      prognoser_ref_2[, j]
    )
}

# ==========================================================================
# Saml resultater for PCR
# ==========================================================================

sammenligning_pcr_2 <- data.frame(
  komponenter = resultater_pcr_2$komponenter,
  variation_X_pct = resultater_pcr_2$variation_X_pct,
  R2_pct = resultater_pcr_2$R2 * 100,
  adj_R2_pct = resultater_pcr_2$adj_R2 * 100,
  sigma = resultater_pcr_2$sigma,
  MAE_backtest = validering_pcr_2$MAE,
  RMSE_backtest = validering_pcr_2$RMSE,
  gennemsnitlig_fejl = validering_pcr_2$gennemsnitlig_fejl
)

print(
  sammenligning_pcr_2,
  digits = 4,
  row.names = FALSE
)

# Referencemodeller
print(
  validering_ref_2,
  digits = 4,
  row.names = FALSE
)

# ==========================================================================
# Find antal komponenter med lavest prognosefejl
# ==========================================================================

bedste_RMSE_2 <- which.min(
  validering_pcr_2$RMSE
)

bedste_MAE_2 <- which.min(
  validering_pcr_2$MAE
)

cat(
  "\nLaveste RMSE opnås med:",
  bedste_RMSE_2,
  "komponenter\n"
)

cat(
  "Laveste MAE opnås med:",
  bedste_MAE_2,
  "komponenter\n"
)

# Vis PCR-modellerne sorteret efter RMSE
print(
  validering_pcr_2[
    order(validering_pcr_2$RMSE),
  ],
  digits = 4,
  row.names = FALSE
)



# ==========================================================================
# Figur 2.1 – Scree plot
# ==========================================================================

# Vælg antal komponenter ud fra laveste historiske RMSE
valgt_ncomp_2 <- which.min(validering_pcr_2$RMSE)

print(valgt_ncomp_2)

# Fremhæv de valgte komponenter
pca_resultater_2$valgt <- ifelse(
  pca_resultater_2$komponent <= valgt_ncomp_2,
  "Valgte komponenter",
  "Øvrige komponenter"
)

figur_scree_2 <- ggplot(
  pca_resultater_2,
  aes(
    x = komponent,
    y = variation_X_pct,
    fill = valgt
  )
) +
  geom_col(width = 0.65) +
  
  geom_text(
    aes(label = paste0(
      dk(variation_X_pct, 0.1), " %"
    )),
    vjust = -0.5,
    size = 4
  ) +
  
  scale_fill_manual(
    values = c(
      "Valgte komponenter" = farve_blaa,
      "Øvrige komponenter" = farve_graa
    )
  ) +
  
  scale_x_continuous(
    breaks = 1:antal_spg,
    labels = paste0("PC", 1:antal_spg)
  ) +
  
  scale_y_continuous(
    labels = function(x) paste0(x, " %"),
    limits = c(0, 65)
  ) +
  
  labs(
    title = paste0(
      "De første ", valgt_ncomp_2,
      " komponenter forklarer ",
      dk(
        pca_resultater_2$kumulativ_X_pct[valgt_ncomp_2],
        0.1
      ),
      " % af variationen i X"
    ),
    subtitle = paste(
      "Forklaret variation i de 11",
      "forbrugertillidsspørgsmål, 2000K1–2026K3"
    ),
    x = "Hovedkomponent",
    y = "Forklaret variation i X",
    fill = NULL,
    caption = paste0(
      "Kilde: Danmarks Statistik, FORV1 og egne beregninger.",
      "\nSpørgsmålene er standardiseret før PCA.",
      "\nDe blå søjler markerer komponenterne valgt ",
      "på baggrund af den historiske prognosetest.",
      "\nFiguren beskriver variationen i X og ikke i Y."
    )
  ) +
  tema_dk()

print(figur_scree_2)

ggsave(
  "OLA3_Figurer/2.1_Screeplot.png",
  plot = figur_scree_2,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# ==========================================================================
# Figur 2.1 – Forklaret variation i X og Y
# ==========================================================================

plot_variation_2 <- rbind(
  data.frame(
    komponenter = resultater_pcr_2$komponenter,
    variation = resultater_pcr_2$variation_X_pct,
    type = "PCA – Variation i X"
  ),
  
  data.frame(
    komponenter = resultater_pcr_2$komponenter,
    variation = resultater_pcr_2$R2 * 100,
    type = "PCR – Variation i Y"
  )
)

plot_variation_2$type <- factor(
  plot_variation_2$type,
  levels = c(
    "PCA – Variation i X",
    "PCR – Variation i Y"
  )
)

# Fremhæv resultaterne for PC1 og den valgte model
labels_variation_2 <- plot_variation_2[
  plot_variation_2$komponenter %in%
    c(1, valgt_ncomp_2, antal_spg),
]

figur_variation_2 <- ggplot(
  plot_variation_2,
  aes(
    x = komponenter,
    y = variation,
    colour = type
  )
) +
  geom_vline(
    xintercept = valgt_ncomp_2,
    linetype = "dashed",
    colour = "grey65",
    linewidth = 0.6
  ) +
  
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.7) +
  
  geom_text(
    data = labels_variation_2,
    aes(label = paste0(
      dk(variation, 0.1), " %"
    )),
    vjust = -0.9,
    size = 4,
    fontface = "bold",
    show.legend = FALSE
  ) +
  
  scale_colour_manual(
    values = c(
      "PCA – Variation i X" = farve_blaa,
      "PCR – Variation i Y" = farve_orange
    )
  ) +
  
  scale_x_continuous(
    breaks = 1:antal_spg
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, " %"),
    limits = c(0, 110)
  ) +
  
  labs(
    title = paste(
      "Høj forklaret variation i X er ikke",
      "ensbetydende med høj R² for Y"
    ),
    subtitle = "Kumulativ forklaret variation ved 1–11 komponenter",
    x = "Antal hovedkomponenter",
    y = "Forklaret variation",
    colour = NULL,
    caption = paste0(
      "Kilde: Danmarks Statistik, FORV1 og NKN1. Egne beregninger.",
      "\nDen blå linje viser den kumulative forklarede variation ",
      "i de 11 forbrugertillidsspørgsmål.",
      "\nDen orange linje viser PCR-modellens R² ",
      "for den årlige realvækst.",
      "\nDen stiplede linje markerer det valgte antal komponenter.",
      "\n107 kvartalsobservationer, 2000K1–2026K3."
    )
  ) +
  tema_dk()

print(figur_variation_2)

ggsave(
  "OLA3_Figurer/2.1_Variation_X_og_Y.png",
  plot = figur_variation_2,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)




# ==========================================================================
# Figur 2.1 – Historisk prognosefejl
# ==========================================================================

# RMSE for F10 alene
rmse_f10_2 <- validering_ref_2$RMSE[
  validering_ref_2$model == "F10"
]

# Find modellen med lavest RMSE
bedste_model_2 <- validering_pcr_2[
  validering_pcr_2$komponenter == valgt_ncomp_2,
]

# Resultat for én komponent
pc1_resultat_2 <- validering_pcr_2[
  validering_pcr_2$komponenter == 1,
]

figur_rmse_2 <- ggplot(
  validering_pcr_2,
  aes(x = komponenter, y = RMSE)
) +
  
  # Benchmark: F10 alene
  geom_hline(
    yintercept = rmse_f10_2,
    linetype = "dashed",
    colour = farve_orange,
    linewidth = 0.9
  ) +
  
  # PCR-modellerne
  geom_line(
    colour = farve_blaa,
    linewidth = 1.2
  ) +
  
  geom_point(
    colour = farve_blaa,
    size = 3
  ) +
  
  # Fremhæv bedste model
  geom_point(
    data = bedste_model_2,
    colour = "#27834A",
    size = 5
  ) +
  
  geom_text(
    data = bedste_model_2,
    aes(label = paste0(
      "Laveste RMSE: ",
      dk(RMSE, 0.001)
    )),
    colour = "#27834A",
    fontface = "bold",
    vjust = 2,
    size = 4.2
  ) +
  
  # Vis RMSE for PC1
  geom_text(
    data = pc1_resultat_2,
    aes(label = dk(RMSE, 0.001)),
    colour = farve_blaa,
    vjust = -1,
    size = 4.5,
    fontface = "bold"
  ) +
  
  # Label til F10-benchmark
  annotate(
    "text",
    x = 11,
    y = rmse_f10_2,
    label = paste0(
      "F10 alene: ",
      dk(rmse_f10_2, 0.001)
    ),
    colour = farve_orange,
    hjust = 1,
    vjust = -0.8,
    size = 4
  ) +
  
  scale_x_continuous(
    breaks = 1:antal_spg
  ) +
  
  scale_y_continuous(
    labels = dk_akse,
    expand = expansion(mult = c(0.25, 0.15))
  ) +
  
  labs(
    title = paste0(
      "PCR med ", valgt_ncomp_2,
      " komponenter opnår den laveste historiske RMSE"
    ),
    subtitle = paste0(
      "Historisk prognosetest med udvidende træningsvindue, ",
      min(test_kvartaler_2), "–", max(test_kvartaler_2)
    ),
    x = "Antal hovedkomponenter",
    y = "RMSE (procentpoint)",
    caption = paste0(
      "Kilde: Danmarks Statistik, FORV1 og NKN1. Egne beregninger.",
      "\nAlle modeller evalueres på de samme 66 kvartaler.",
      "\nStandardisering, PCA og regression genestimeres ",
      "udelukkende på tidligere kvartaler.",
      "\nDen orange stiplede linje viser RMSE for F10 alene.",
      "\n2026K3 er ikke medtaget i modelvalget.",
      "\nLavere RMSE indikerer mindre prognosefejl."
    )
  ) +
  tema_dk()

print(figur_rmse_2)

ggsave(
  "OLA3_Figurer/2.1_Valg_af_komponenter.png",
  plot = figur_rmse_2,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


# Udtræk loadings for de tre valgte komponenter
loadings_2 <- as.matrix(
  loadings(pcr.fit)[, 1:valgt_ncomp_2, drop = FALSE]
)

# Vis de faktiske loadings med fortegn
print(round(loadings_2, 4))

# Kvadrerede loadings som procentvise bidrag
vaegte_2 <- loadings_2^2 * 100

print(round(vaegte_2, 2))

# Kontrollér, at hver komponents bidrag summerer til 100 %
colSums(vaegte_2)

# Find de tre højeste vægte i hver komponent
for (k in 1:valgt_ncomp_2) {
  
  cat("\nDe tre vigtigste spørgsmål i PC", k, "\n")
  
  print(
    head(
      sort(vaegte_2[, k], decreasing = TRUE),
      3
    )
  )
}




# ==========================================================================
# Opgave 2.2 – De vigtigste indikatorer
# ==========================================================================

# Loadings for de valgte komponenter
loadings_2 <- as.matrix(
  loadings(pcr.fit)[, 1:valgt_ncomp_2, drop = FALSE]
)

# Kvadrerede loadings i procent
vaegte_2 <- loadings_2^2 * 100

# Komponenternes relative andel af den bevarede variation
komponent_vaegt_2 <- varians_x_2[1:valgt_ncomp_2] /
  sum(varians_x_2[1:valgt_ncomp_2])

# Samlet bidrag til den bevarede variation i X
samlet_vaegt_2 <- as.numeric(
  vaegte_2 %*% komponent_vaegt_2
)

# Saml resultaterne i en tabel
vaegttabel_2 <- data.frame(
  kode = rownames(loadings_2),
  vaegte_2,
  Samlet = samlet_vaegt_2
)

# Tilføj spørgsmålenes fulde navne
vaegttabel_2$sporgsmaal <- spg_oversigt$tekst[
  match(vaegttabel_2$kode, spg_oversigt$kode)
]

# Sorter efter samlet bidrag
vaegttabel_2 <- vaegttabel_2[
  order(-vaegttabel_2$Samlet),
]

rownames(vaegttabel_2) <- NULL

# Kontrollér at de samlede bidrag summerer til 100 %
print(sum(vaegttabel_2$Samlet))

# Vis resultaterne
print(vaegttabel_2, digits = 4)

View(vaegttabel_2)

# De tre vigtigste spørgsmål samlet
print(head(vaegttabel_2, 3))



# ==========================================================================
# Figur 2.2 – Komponenternes vægte
# ==========================================================================

# Forkortede spørgsmålsnavne
kort_tekst_2 <- c(
  F2  = "F2 – Familiens økonomi i dag",
  F3  = "F3 – Familiens økonomi om et år",
  F4  = "F4 – Danmarks økonomi i dag",
  F5  = "F5 – Danmarks økonomi om et år",
  F6  = "F6 – Priser i dag",
  F7  = "F7 – Forventede priser",
  F8  = "F8 – Forventet arbejdsløshed",
  F9  = "F9 – Fordelagtigt at købe nu",
  F10 = "F10 – Større køb de næste 12 mdr.",
  F12 = "F12 – Forventet opsparing",
  F13 = "F13 – Familiens aktuelle økonomi"
)

# Opret plotdata
plot_vaegte_2 <- data.frame()

for (k in 1:valgt_ncomp_2) {
  
  vaegt <- vaegte_2[, k]
  
  top3 <- names(
    head(sort(vaegt, decreasing = TRUE), 3)
  )
  
  plot_vaegte_2 <- rbind(
    plot_vaegte_2,
    data.frame(
      kode = names(vaegt),
      komponent = paste0("PC", k),
      vaegt = as.numeric(vaegt),
      top3 = names(vaegt) %in% top3
    )
  )
}

# Tilføj spørgsmålsnavne
plot_vaegte_2$sporgsmaal <- kort_tekst_2[
  plot_vaegte_2$kode
]

# Sorter efter spørgsmålsnummer
plot_vaegte_2$sporgsmaal <- factor(
  plot_vaegte_2$sporgsmaal,
  levels = rev(unname(kort_tekst_2))
)

# Farver og skrifttyper
plot_vaegte_2$filltype <- ifelse(
  plot_vaegte_2$top3,
  "Top 3",
  "Øvrige"
)

plot_vaegte_2$skrift <- ifelse(
  plot_vaegte_2$top3,
  "bold",
  "plain"
)

# Labels
plot_vaegte_2$label <- paste0(
  dk(plot_vaegte_2$vaegt, 0.1),
  " %"
)

# Figur
figur_vaegte_2 <- ggplot(
  plot_vaegte_2,
  aes(x = komponent, y = sporgsmaal)
) +
  
  geom_tile(
    aes(fill = filltype),
    colour = "grey80",
    linewidth = 0.4
  ) +
  
  geom_text(
    aes(
      label = label,
      fontface = skrift
    ),
    size = 4.5
  ) +
  
  scale_fill_manual(
    values = c(
      "Øvrige" = "white",
      "Top 3" = "#DFF0D8"
    ),
    guide = "none"
  ) +
  
  scale_x_discrete(position = "top") +
  
  labs(
    title = paste(
      "De tre hovedkomponenter vægter",
      "forbrugertillidsspørgsmålene forskelligt"
    ),
    subtitle = "Kvadrerede loadings i procent, 2000K1–2026K3",
    x = NULL,
    y = NULL,
    caption = paste0(
      "Kilde: Danmarks Statistik, FORV1 og egne beregninger.",
      "\nHver kolonne summerer til 100 % før afrunding.",
      "\nGrøn baggrund og fed skrift markerer de tre ",
      "største bidrag inden for hver komponent.",
      "\nVægtene beskriver spørgsmålenes bidrag til ",
      "komponenterne, ikke deres betydning for Y.",
      "\n107 kvartalsobservationer."
    )
  ) +
  
  tema_dk() +
  
  theme(
    panel.grid = element_blank(),
    axis.ticks = element_blank(),
    axis.text.x = element_text(
      face = "bold",
      size = 13,
      colour = "black"
    ),
    axis.text.y = element_text(
      size = 11,
      colour = "black"
    )
  )

print(figur_vaegte_2)

ggsave(
  "OLA3_Figurer/2.2_Komponentvaegte.png",
  plot = figur_vaegte_2,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)





# ==========================================================================
# Opgave 2.3 – Forudsig forbruget
# ==========================================================================

# Træningsdata frem til 2026K2
traening_k3_2 <- data.ml[
  data.ml$TID <= "2026K2",
]

# Observationen vi ønsker at forudsige
test_k3_2 <- data.ml[
  data.ml$TID == "2026K3",
]

# Genestimér PCA og PCR uden 2026K3
pcr_k3_2 <- pcr(
  formel_pcr_2,
  data = traening_k3_2,
  ncomp = antal_spg,
  scale = TRUE,
  validation = "none"
)

# Prognose med én komponent
p_k3_pc1_2 <- drop(
  predict(
    pcr_k3_2,
    newdata = test_k3_2,
    ncomp = 1
  )
)

# Prognose med tre komponenter
p_k3_pc3_2 <- drop(
  predict(
    pcr_k3_2,
    newdata = test_k3_2,
    ncomp = valgt_ncomp_2
  )
)

# Referencemodel med F10
model_f10_k3_2 <- lm(
  Forbrug ~ F10,
  data = traening_k3_2
)

p_k3_f10_2 <- drop(
  predict(
    model_f10_k3_2,
    newdata = test_k3_2
  )
)

# Saml resultaterne
resultat_k3_2 <- data.frame(
  model = c(
    "PCR – 1 komponent",
    paste0("PCR – ", valgt_ncomp_2, " komponenter"),
    "F10 alene"
  ),
  faktisk = test_k3_2$Forbrug,
  prognose = c(
    p_k3_pc1_2,
    p_k3_pc3_2,
    p_k3_f10_2
  )
)

# Beregn prognosefejl
resultat_k3_2$fejl <-
  resultat_k3_2$faktisk -
  resultat_k3_2$prognose

resultat_k3_2$absolut_fejl <-
  abs(resultat_k3_2$fejl)

print(resultat_k3_2, digits = 4)




# ==========================================================================
# Matematisk kontrol af K3-prognosen
# ==========================================================================

# Hovedkomponenternes scores for 2026K3
scores_k3_2 <- as.numeric(
  predict(
    pcr_k3_2,
    newdata = test_k3_2,
    comps = 1:valgt_ncomp_2,
    type = "scores"
  )
)

print(scores_k3_2)

# PCR-modellens konstantled
b0_k3_2 <- mean(traening_k3_2$Forbrug)

# Regressionskoefficienter for komponenterne
beta_k3_2 <- as.numeric(
  Yloadings(pcr_k3_2)[
    1, 1:valgt_ncomp_2
  ]
)

# Vis komponenternes bidrag til prognosen
beregning_k3_2 <- data.frame(
  komponent = paste0("PC", 1:valgt_ncomp_2),
  score = scores_k3_2,
  beta = beta_k3_2,
  bidrag = scores_k3_2 * beta_k3_2
)

print(beregning_k3_2, digits = 5)

# Beregn prognosen manuelt
manuel_prognose_k3_2 <-
  b0_k3_2 +
  sum(beregning_k3_2$bidrag)

print(b0_k3_2)
print(manuel_prognose_k3_2)

# Kontrollér at beregningen matcher predict()
stopifnot(
  isTRUE(
    all.equal(
      manuel_prognose_k3_2,
      p_k3_pc3_2,
      tolerance = 1e-8
    )
  )
)




# ==========================================================================
# Sammenlign historiske prognoser før og efter 2024
# ==========================================================================

historik_2 <- data.frame(
  TID = backtest_2$TID,
  faktisk = backtest_2$faktisk,
  PCR_PC1 = backtest_2$PCR_1,
  PCR_PC3 = backtest_2[[
    paste0("PCR_", valgt_ncomp_2)
  ]],
  F10 = backtest_2$F10
)

# Tilføj vores særskilte K3-test
historik_2 <- rbind(
  historik_2,
  data.frame(
    TID = "2026K3",
    faktisk = test_k3_2$Forbrug,
    PCR_PC1 = p_k3_pc1_2,
    PCR_PC3 = p_k3_pc3_2,
    F10 = p_k3_f10_2
  )
)

# Opdel i perioder
historik_2$periode <- ifelse(
  historik_2$TID >= "2024K1",
  "Fra 2024",
  "Før 2024"
)

# Beregn fejlmål for hver model og periode
resultat_perioder_2 <- data.frame()

for (periode in c("Før 2024", "Fra 2024")) {
  
  data_periode <- historik_2[
    historik_2$periode == periode,
  ]
  
  for (model in c("PCR_PC1", "PCR_PC3", "F10")) {
    
    fejl <- data_periode$faktisk -
      data_periode[[model]]
    
    resultat_perioder_2 <- rbind(
      resultat_perioder_2,
      data.frame(
        periode = periode,
        model = model,
        N = nrow(data_periode),
        MAE = mean(abs(fejl)),
        RMSE = sqrt(mean(fejl^2)),
        gennemsnitlig_fejl = mean(fejl),
        antal_undervurderinger = sum(fejl > 0),
        andel_undervurderinger = mean(fejl > 0) * 100
      )
    )
  }
}

print(resultat_perioder_2, digits = 4)

# Vis de seneste 11 kvartaler
print(tail(historik_2, 11), digits = 4)

# Vis også 2025K3 fra den oprindelige opgaveformulering
print(
  historik_2[historik_2$TID == "2025K3", ],
  digits = 4
)



# ==========================================================================
# Klargør data med de første to måneder i hvert kvartal
# ==========================================================================

maaned_2 <- as.integer(
  substr(forv1$TID, 6, 7)
)

kvartal_2 <- paste0(
  substr(forv1$TID, 1, 4),
  "K",
  ceiling(maaned_2 / 3)
)

# Behold de første to måneder
behold_2 <- maaned_2 %in% c(
  1, 2, 4, 5, 7, 8, 10, 11
)

# Kontrollér to måneder pr. kvartal
stopifnot(
  all(table(kvartal_2[behold_2]) == 2)
)

# Beregn kvartalsgennemsnit
forv1_to_2 <- aggregate(
  forv1[behold_2, spg_navne],
  list(TID = kvartal_2[behold_2]),
  mean
)

# Vend fortegn som i hovedanalysen
forv1_to_2[, c("F6", "F7", "F8")] <-
  -forv1_to_2[, c("F6", "F7", "F8")]

# Sammenkobl med observeret realvækst
modeldata_to_2 <- merge(
  forv1_to_2,
  forbrug[, c("TID", "vaekst")],
  by = "TID"
)

names(modeldata_to_2)[
  names(modeldata_to_2) == "vaekst"
] <- "Forbrug"

modeldata_to_2 <- modeldata_to_2[
  order(modeldata_to_2$TID),
]

# Data for 2026K4
ny_k4_2 <- forv1_to_2[
  forv1_to_2$TID == "2026K4",
]

# Kontroller datagrundlaget
stopifnot(
  nrow(modeldata_to_2) == 107,
  nrow(ny_k4_2) == 1,
  !anyNA(modeldata_to_2),
  !anyNA(ny_k4_2)
)

print(ny_k4_2)



# ==========================================================================
# PCR-prognose for 2026K4
# ==========================================================================

pcr_k4_2 <- pcr(
  formel_pcr_2,
  data = modeldata_to_2,
  ncomp = antal_spg,
  scale = TRUE,
  validation = "none"
)

# PCR med én komponent
p_k4_pc1_2 <- drop(
  predict(
    pcr_k4_2,
    newdata = ny_k4_2,
    ncomp = 1
  )
)

# PCR med tre komponenter
p_k4_pc3_2 <- drop(
  predict(
    pcr_k4_2,
    newdata = ny_k4_2,
    ncomp = valgt_ncomp_2
  )
)

# F10 som benchmark
model_f10_k4_2 <- lm(
  Forbrug ~ F10,
  data = modeldata_to_2
)

p_k4_f10_2 <- drop(
  predict(
    model_f10_k4_2,
    newdata = ny_k4_2
  )
)

# Saml prognoser
resultat_k4_2 <- data.frame(
  kvartal = "2026K4",
  model = c(
    "PCR – 1 komponent",
    paste0("PCR – ", valgt_ncomp_2, " komponenter"),
    "F10 alene"
  ),
  prognose = c(
    p_k4_pc1_2,
    p_k4_pc3_2,
    p_k4_f10_2
  )
)

print(resultat_k4_2, digits = 4)





# ==========================================================================
# Figur 2.3 – Faktisk og forudsagt realvækst
# ==========================================================================

# Omregn kvartaler til datoer
historik_2$dato <- as.Date(
  paste0(
    substr(historik_2$TID, 1, 4),
    "-",
    sprintf(
      "%02d",
      (as.integer(substr(historik_2$TID, 6, 6)) - 1) * 3 + 1
    ),
    "-01"
  )
)

# Saml prognoser i langt format med Base R
plot_historik_2 <- rbind(
  data.frame(
    dato = historik_2$dato,
    prognose = historik_2$PCR_PC1,
    model = "PCR med én komponent"
  ),
  
  data.frame(
    dato = historik_2$dato,
    prognose = historik_2$PCR_PC3,
    model = "PCR med tre komponenter"
  )
)

# Rækkefølge i legend
plot_historik_2$model <- factor(
  plot_historik_2$model,
  levels = c(
    "PCR med tre komponenter",
    "PCR med én komponent"
  )
)

# Figur
figur_historik_2 <- ggplot() +
  
  # Fremhæv perioden fra 2024
  annotate(
    "rect",
    xmin = as.Date("2024-01-01"),
    xmax = as.Date("2026-10-01"),
    ymin = -Inf,
    ymax = Inf,
    fill = "grey90",
    alpha = 0.5
  ) +
  
  # Faktisk realvækst
  geom_col(
    data = historik_2,
    aes(
      x = dato,
      y = faktisk,
      fill = "Faktisk realvækst"
    ),
    width = 70
  ) +
  
  geom_hline(
    yintercept = 0,
    colour = "grey55",
    linewidth = 0.4
  ) +
  
  # Historiske prognoser
  geom_line(
    data = plot_historik_2,
    aes(
      x = dato,
      y = prognose,
      colour = model,
      linetype = model
    ),
    linewidth = 0.9
  ) +
  
  # Markér 2024
  geom_vline(
    xintercept = as.Date("2024-01-01"),
    linetype = "dotted",
    colour = "grey45"
  ) +
  
  scale_fill_manual(
    values = c(
      "Faktisk realvækst" = farve_graa
    )
  ) +
  
  scale_colour_manual(
    values = c(
      "PCR med tre komponenter" = farve_blaa,
      "PCR med én komponent" = farve_orange
    )
  ) +
  
  scale_linetype_manual(
    values = c(
      "PCR med tre komponenter" = "solid",
      "PCR med én komponent" = "dashed"
    )
  ) +
  
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y"
  ) +
  
  scale_y_continuous(
    labels = dk_akse
  ) +
  
  guides(
    fill = guide_legend(order = 1),
    colour = guide_legend(
      order = 2,
      override.aes = list(
        linetype = c("solid", "dashed")
      )
    ),
    linetype = "none"
  ) +
  
  labs(
    title = paste(
      "Tre komponenter reducerer",
      "undervurderingen af realvæksten"
    ),
    subtitle = paste(
      "Faktisk og forudsagt årlig realvækst,",
      "2010K1–2026K3"
    ),
    x = NULL,
    y = "Årlig realvækst (%)",
    fill = NULL,
    colour = NULL,
    caption = paste0(
      "Kilde: Danmarks Statistik, FORV1 og NKN1.",
      "\nGrå søjler viser den faktiske realvækst.",
      "\nLinjerne viser historiske prognoser, hvor modellerne ",
      "udelukkende er estimeret på tidligere kvartaler.",
      "\nDen lysegrå baggrund markerer perioden fra 2024.",
      "\nFra 2024 undervurderer begge PCR-modeller ",
      "realvæksten i 10 af 11 kvartaler.",
      "\nDen gennemsnitlige undervurdering reduceres ",
      "fra 2,86 til 1,60 procentpoint med tre komponenter.",
      "\nHistoriske prognoser anvender tre måneders ",
      "forbrugertillidsdata pr. kvartal."
    )
  ) +
  
  tema_dk()

print(figur_historik_2)

ggsave(
  "OLA3_Figurer/2.3_Historiske_prognoser.png",
  plot = figur_historik_2,
  width = 14,
  height = 8,
  dpi = 300,
  bg = "white"
)




# ==========================================================================
# Figur 2.3 – Prognoser for 2026K3 og 2026K4
# ==========================================================================

# Saml resultaterne
plot_prognose_2 <- rbind(
  data.frame(
    kvartal = "2026K3",
    model = "Faktisk",
    vaekst = test_k3_2$Forbrug
  ),
  
  data.frame(
    kvartal = "2026K3",
    model = resultat_k3_2$model,
    vaekst = resultat_k3_2$prognose
  ),
  
  data.frame(
    kvartal = "2026K4",
    model = resultat_k4_2$model,
    vaekst = resultat_k4_2$prognose
  )
)

# Rækkefølge på modellerne
plot_prognose_2$model <- factor(
  plot_prognose_2$model,
  levels = c(
    "Faktisk",
    "PCR – 1 komponent",
    "PCR – 3 komponenter",
    "F10 alene"
  )
)

# Overskrifter til panelerne
plot_prognose_2$kvartal <- factor(
  plot_prognose_2$kvartal,
  levels = c("2026K3", "2026K4"),
  labels = c(
    "2026K3 – Historisk evaluering",
    "2026K4 – Ny prognose"
  )
)

# Labels
plot_prognose_2$label <- paste0(
  dk(plot_prognose_2$vaekst, 0.01),
  " %"
)

# Figur
figur_prognose_2 <- ggplot(
  plot_prognose_2,
  aes(
    x = model,
    y = vaekst,
    fill = model
  )
) +
  
  geom_hline(
    yintercept = 0,
    colour = "grey50",
    linewidth = 0.5
  ) +
  
  geom_col(width = 0.65) +
  
  geom_text(
    aes(
      label = label,
      vjust = ifelse(vaekst >= 0, -0.6, 1.6)
    ),
    size = 4.8,
    fontface = "bold"
  ) +
  
  facet_wrap(
    ~ kvartal,
    scales = "free_x",
    nrow = 1
  ) +
  
  scale_fill_manual(
    values = c(
      "Faktisk" = farve_graa,
      "PCR – 1 komponent" = farve_orange,
      "PCR – 3 komponenter" = farve_blaa,
      "F10 alene" = "#707070"
    )
  ) +
  
  scale_x_discrete(
    labels = c(
      "Faktisk" = "Faktisk",
      "PCR – 1 komponent" = "PCR\n1 komponent",
      "PCR – 3 komponenter" = "PCR\n3 komponenter",
      "F10 alene" = "F10\nalene"
    )
  ) +
  
  scale_y_continuous(
    labels = function(x) paste0(dk(x, 0.1), " %"),
    expand = expansion(mult = c(0.20, 0.20))
  ) +
  
  labs(
    title = paste0(
      "PCR med tre komponenter forudsiger ",
      dk(p_k4_pc3_2, 0.01),
      " % realvækst i 2026K4"
    ),
    subtitle = paste(
      "Sammenligning af PCR-modeller",
      "og F10 som referencemodel"
    ),
    x = NULL,
    y = "Årlig realvækst",
    caption = paste0(
      "Kilde: Danmarks Statistik, FORV1 og NKN1.",
      "\nK3: Modellerne er estimeret frem til 2026K2 ",
      "og anvender tre måneders forbrugertillid.",
      "\nK4: Modellerne er estimeret frem til 2026K3 ",
      "og anvender de første to måneder af hvert kvartal.",
      "\nPrognosen for 2026K4 bygger på oktober og november. ",
      "Den faktiske realvækst kendes endnu ikke."
    )
  ) +
  
  tema_dk() +
  
  theme(
    legend.position = "none",
    
    strip.text = element_text(
      face = "bold",
      size = 13,
      margin = margin(10, 5, 10, 5)
    ),
    
    strip.background = element_rect(
      fill = "grey95",
      colour = "grey80"
    ),
    
    panel.spacing = grid::unit(2, "lines"),
    panel.grid.major.x = element_blank()
  )

print(figur_prognose_2)

ggsave(
  "OLA3_Figurer/2.3_Prognose_K3_K4.png",
  plot = figur_prognose_2,
  width = 13,
  height = 7,
  dpi = 300,
  bg = "white"
)



# ==========================================================================
# Matematisk kontrol af K4-prognosen
# ==========================================================================

scores_k4_2 <- as.numeric(
  predict(
    pcr_k4_2,
    newdata = ny_k4_2,
    comps = 1:valgt_ncomp_2,
    type = "scores"
  )
)

b0_k4_2 <- mean(modeldata_to_2$Forbrug)

beta_k4_2 <- as.numeric(
  Yloadings(pcr_k4_2)[
    1, 1:valgt_ncomp_2
  ]
)

beregning_k4_2 <- data.frame(
  komponent = paste0("PC", 1:valgt_ncomp_2),
  score = scores_k4_2,
  beta = beta_k4_2,
  bidrag = scores_k4_2 * beta_k4_2
)

manuel_prognose_k4_2 <-
  b0_k4_2 + sum(beregning_k4_2$bidrag)

print(beregning_k4_2, digits = 5)
print(b0_k4_2)
print(manuel_prognose_k4_2)

stopifnot(
  isTRUE(
    all.equal(
      manuel_prognose_k4_2,
      p_k4_pc3_2,
      tolerance = 1e-8
    )
  )
)


# ==========================================================================
# Kontrol af komponentvalg med tomånedersdata
# ==========================================================================

# Samme testperiode som i opgave 2.1
kontrol_data_2 <- modeldata_to_2[
  modeldata_to_2$TID <= "2026K2",
]

# Opret matrix til historiske prognoser
prognoser_to_2 <- matrix(
  NA_real_,
  nrow = nrow(kontrol_data_2) - start_2,
  ncol = antal_spg
)

# Historisk prognosetest
for (i in (start_2 + 1):nrow(kontrol_data_2)) {
  
  traening <- kontrol_data_2[1:(i - 1), ]
  
  test <- kontrol_data_2[i, ]
  
  model <- pcr(
    formel_pcr_2,
    data = traening,
    ncomp = antal_spg,
    scale = TRUE,
    validation = "none"
  )
  
  prognoser_to_2[i - start_2, ] <- as.numeric(
    predict(
      model,
      newdata = test,
      ncomp = 1:antal_spg
    )
  )
}

# Faktisk realvækst
faktisk_to_2 <- kontrol_data_2$Forbrug[
  (start_2 + 1):nrow(kontrol_data_2)
]

# Sammenlign prognosefejl
kontrol_komponenter_2 <- data.frame(
  komponenter = 1:antal_spg,
  RMSE_3_maaneder = validering_pcr_2$RMSE,
  RMSE_2_maaneder = apply(
    prognoser_to_2,
    2,
    function(x) sqrt(mean((faktisk_to_2 - x)^2))
  ),
  MAE_2_maaneder = apply(
    prognoser_to_2,
    2,
    function(x) mean(abs(faktisk_to_2 - x))
  )
)

print(kontrol_komponenter_2, digits = 4)

# Find bedste antal komponenter med tomånedersdata
which.min(kontrol_komponenter_2$RMSE_2_maaneder)




# ==========================================================================
# Opgave 2.4 – Forudsigelser fra DI
# ==========================================================================

# Udvælg forbrugsdata for 2015 og 2016
forbrug_24 <- forbrug[
  substr(forbrug$TID, 1, 4) %in% c("2015", "2016"),
]

# Udtræk årstal
forbrug_24$aar <- as.integer(
  substr(forbrug_24$TID, 1, 4)
)

# Kontrollér fire kvartaler pr. år
stopifnot(
  nrow(forbrug_24) == 8,
  all(table(forbrug_24$aar) == 4),
  !anyNA(forbrug_24$forbrug)
)

# Beregn samlet årligt realforbrug
aarlig_24 <- aggregate(
  forbrug ~ aar,
  data = forbrug_24,
  FUN = sum
)

print(aarlig_24)

# Realforbrug i 2015 og 2016
forbrug_2015 <- aarlig_24$forbrug[
  aarlig_24$aar == 2015
]

forbrug_2016 <- aarlig_24$forbrug[
  aarlig_24$aar == 2016
]

# Beregn faktisk årlig realvækst
faktisk_2016 <- (
  forbrug_2016 / forbrug_2015 - 1
) * 100

# DI's oprindelige prognose
di_prognose_24 <- 2.0

# Beregn prognosefejlen i procentpoint
diff_vaekst_24 <- faktisk_2016 - di_prognose_24

# Saml resultaterne
resultat_24 <- data.frame(
  kilde = c("DI's prognose", "Faktisk realvækst"),
  vaekst = c(di_prognose_24, faktisk_2016)
)

print(resultat_24, digits = 5)
print(diff_vaekst_24)


# ==========================================================================
# Figur 2.4 – DI's prognose sammenholdt med faktisk realvækst
# ==========================================================================

# Behold rækkefølgen
resultat_24$kilde <- factor(
  resultat_24$kilde,
  levels = c(
    "DI's prognose",
    "Faktisk realvækst"
  )
)

figur_di_24 <- ggplot(
  resultat_24,
  aes(x = kilde, y = vaekst, fill = kilde)
) +
  
  geom_col(width = 0.5) +
  
  geom_text(
    aes(label = paste0(dk(vaekst, 0.1), " %")),
    vjust = -0.6,
    fontface = "bold",
    size = 6
  ) +
  
  scale_fill_manual(
    values = c(
      "DI's prognose" = farve_blaa,
      "Faktisk realvækst" = farve_graa
    )
  ) +
  
  scale_y_continuous(
    labels = function(x) paste0(dk(x, 0.1), " %"),
    expand = expansion(mult = c(0, 0.25))
  ) +
  
  labs(
    title = paste0(
      "DI's prognose afveg med ",
      dk(abs(diff_vaekst_24), 0.1),
      " procentpoint"
    ),
    subtitle = paste(
      "Forventet og faktisk årlig realvækst",
      "i husholdningernes forbrug i 2016"
    ),
    x = NULL,
    y = "Årlig realvækst",
    caption = paste0(
      "Kilde: DI, 'Forbruget fortsætter fremgangen i 2016' ",
      "og Danmarks Statistik, NKN1.",
      "\nFaktisk realvækst er beregnet på baggrund af ",
      "sæsonkorrigerede, kædede 2020-priser.",
      "\nNationalregnskabet er blevet revideret siden ",
      "DI offentliggjorde prognosen."
    )
  ) +
  
  tema_dk() +
  
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )

print(figur_di_24)

ggsave(
  "OLA3_Figurer/2.4_DI_Prognose.png",
  plot = figur_di_24,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

