############################################################################
# OPGAVE 4 – Stabilitet i jeres forbrugertillidsindikator
############################################################################

############################################################################
# OLA 3
# OPGAVE 4 – Stabilitet i jeres forbrugertillidsindikator
############################################################################

# ==========================================================================
# Pakker
# ==========================================================================

library(dkstat)
library(ggplot2)
library(ggrepel)
library(glue)
library(stringr)
library(scales)
library(patchwork)
library(tidyr)

# ==========================================================================
# Hjælpefunktioner
# ==========================================================================

# Find variabelteksten ud fra DST's variabelkode
tekst_fra_id <- function(meta, variabel, id) {
  
  oplysninger <- meta$values[[variabel]]
  
  oplysninger$text[match(id, oplysninger$id)]
}

# Fælles farver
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

# Fælles tema til figurer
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

# Afgræns analyseperioden
forv1_raw <- forv1_raw[
  forv1_raw$TID >= "2000M01" &
    forv1_raw$TID <= "2026M11",
]

# Udtræk spørgsmålenes koder
forv1_raw$kode <- sub(
  " .*", "", forv1_raw$INDIKATOR
)

# Udelad F1 (DST's samlede indikator)
# og F11 (manglende observationer)
spg_navne <- forv1_meta$values$INDIKATOR$id

spg_navne <- spg_navne[
  !spg_navne %in% c("F1", "F11")
]

antal_spg <- length(spg_navne)

# Oversigt over spørgsmålene
spg_oversigt <- data.frame(
  kode = spg_navne,
  tekst = tekst_fra_id(
    forv1_meta,
    "INDIKATOR",
    spg_navne
  )
)

print(spg_oversigt)

# Kontrollér, at der ikke findes dubletter
stopifnot(
  !anyDuplicated(forv1_raw[, c("TID", "kode")])
)

# ==========================================================================
# Omstrukturering til bredt format med Base R
# ==========================================================================

# Opret én række pr. måned
forv1 <- data.frame(
  TID = sort(unique(forv1_raw$TID))
)

# Tilføj én kolonne pr. spørgsmål
for (spm in c(spg_navne, "F1")) {
  
  data_spm <- forv1_raw[
    forv1_raw$kode == spm,
  ]
  
  forv1[[spm]] <- data_spm$value[
    match(forv1$TID, data_spm$TID)
  ]
}

rownames(forv1) <- NULL

# Kontrollér datagrundlaget
stopifnot(
  antal_spg == 11,
  !anyNA(forv1)
)

head(forv1)
tail(forv1)

# ==========================================================================
# Omregning til kvartalsgennemsnit
# ==========================================================================

maaned <- as.integer(
  substr(forv1$TID, 6, 7)
)

kvartal <- paste0(
  substr(forv1$TID, 1, 4),
  "K",
  ceiling(maaned / 3)
)

# Find antal måneder i hvert kvartal
antal_maaneder <- table(kvartal)

# Behold kun komplette kvartaler
hele <- kvartal %in% names(
  antal_maaneder[antal_maaneder == 3]
)

# Beregn gennemsnit for hvert spørgsmål
forv1_kvt <- aggregate(
  forv1[hele, spg_navne],
  list(TID = kvartal[hele]),
  mean
)

# Vend fortegnet på F6, F7 og F8
forv1_kvt[, c("F6", "F7", "F8")] <-
  -forv1_kvt[, c("F6", "F7", "F8")]

# Sortér kronologisk
forv1_kvt <- forv1_kvt[
  order(forv1_kvt$TID),
]

rownames(forv1_kvt) <- NULL

# Kontrol
head(forv1_kvt)
tail(forv1_kvt)

range(forv1_kvt$TID)
nrow(forv1_kvt)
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

# Kontrollér datagrundlaget
stopifnot(
  !anyDuplicated(forbrug$TID),
  all(is.finite(forbrug$forbrug))
)

# ==========================================================================
# Beregn årlig realvækst
# ==========================================================================

# Find samme kvartal året før
sidste_aar <- paste0(
  as.integer(substr(forbrug$TID, 1, 4)) - 1,
  substr(forbrug$TID, 5, 6)
)

# Find forbruget i samme kvartal året før
forbrug_sidste_aar <- forbrug$forbrug[
  match(sidste_aar, forbrug$TID)
]

# Beregn årlig realvækst i procent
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

head(forbrug)
tail(forbrug)


# ==========================================================================
# Kombinationsalgoritme
# ==========================================================================

# Opret en liste med kombinationer af 1 til 11 spørgsmål
komb_liste <- vector("list", antal_spg)

names(komb_liste) <- paste0(
  1:antal_spg, "_spg"
)

for (j in 1:antal_spg) {
  
  komb_liste[[j]] <- combn(
    spg_navne,
    j,
    simplify = FALSE
  )
}

# Saml alle kombinationerne i én liste
komb_flad <- unlist(
  komb_liste,
  recursive = FALSE
)

# Opret matrix til alle kombinationer
alle_komb <- matrix(
  NA_real_,
  nrow = nrow(forv1_kvt),
  ncol = length(komb_flad)
)

# Beregn gennemsnit for hver kombination
for (j in seq_along(komb_flad)) {
  
  alle_komb[, j] <- rowMeans(
    forv1_kvt[, komb_flad[[j]], drop = FALSE]
  )
}

# Behold samme afrunding som i opgave 1
alle_komb <- round(alle_komb, 2)

# Navngiv rækker efter kvartal
rownames(alle_komb) <- forv1_kvt$TID

# Navngiv kolonner efter spørgsmål
colnames(alle_komb) <- sapply(
  komb_flad,
  paste,
  collapse = "+"
)

# Kontrollér antal kombinationer
dim(alle_komb)

stopifnot(
  ncol(alle_komb) == 2^antal_spg - 1
)

# ==========================================================================
# Klargøring af regressionsgrundlaget
# ==========================================================================

# Find fælles kvartaler
faelles <- sort(
  intersect(
    rownames(alle_komb),
    forbrug$TID
  )
)

# Y: Årlig realvækst
y <- forbrug$vaekst[
  match(faelles, forbrug$TID)
]

# X: Alle 2047 forbrugertillidskombinationer
X <- alle_komb[
  faelles, ,
  drop = FALSE
]

# Datasæt med de 11 individuelle spørgsmål
data.ml <- data.frame(
  Forbrug = y,
  forv1_kvt[
    match(faelles, forv1_kvt$TID),
    spg_navne
  ]
)

# Kontrol af datagrundlaget
stopifnot(
  nrow(X) == 107,
  ncol(X) == 2047,
  length(y) == nrow(X),
  !anyNA(X),
  !anyNA(y)
)

# Kontroller antal observationer og variable
dim(X)
dim(data.ml)
range(faelles)

# Kontrollér fortegnsvendingen
cor(y, data.ml[, c("F6", "F7", "F8")])


# ==========================================================================
# Opgave 4.1 – Test af model fra opgave 1
# ==========================================================================

# Opdel observationerne i fire sammenhængende perioder
n <- nrow(X)

perioder <- cut(
  seq_len(n),
  breaks = 4,
  labels = FALSE
)

# Kontrollér periodernes størrelse
table(perioder)

# Kontrollér periodernes afgrænsning
for (i in 1:4) {
  
  print(range(faelles[perioder == i]))
}

# Opret matricer til resultater
R2_perioder <- matrix(
  NA_real_,
  nrow = ncol(X),
  ncol = 4
)

Beta_perioder <- matrix(
  NA_real_,
  nrow = ncol(X),
  ncol = 4
)

# ==========================================================================
# Genestimer alle 2047 modeller fire gange
# ==========================================================================

for (i in 1:4) {
  
  # Udelad én periode
  behold <- perioder != i
  
  # Gennemgå alle indikatorkombinationer
  for (j in 1:ncol(X)) {
    
    # Estimer simpel lineær regression
    model <- lm(
      y[behold] ~ X[behold, j]
    )
    
    # Gem forklaringsgrad
    R2_perioder[j, i] <- summary(model)$r.squared
    
    # Gem hældningskoefficient
    Beta_perioder[j, i] <- coef(model)[2]
  }
}

# Kontrollér antal regressioner
length(R2_perioder)

stopifnot(
  length(R2_perioder) == 8188,
  !anyNA(R2_perioder),
  !anyNA(Beta_perioder)
)

# ==========================================================================
# Saml stabilitetsresultaterne
# ==========================================================================

stabilitet_ny <- data.frame(
  Kombination = colnames(X),
  R2_loop1 = R2_perioder[, 1],
  R2_loop2 = R2_perioder[, 2],
  R2_loop3 = R2_perioder[, 3],
  R2_loop4 = R2_perioder[, 4],
  R2_gennemsnit = rowMeans(R2_perioder),
  R2_sd = apply(R2_perioder, 1, sd),
  Beta_gennemsnit = rowMeans(Beta_perioder),
  Beta_sd = apply(Beta_perioder, 1, sd)
)

# Kontrollér, om beta er positiv i alle fire loops
stabilitet_ny$Positiv_beta <- apply(
  Beta_perioder,
  1,
  function(b) all(b > 0)
)

# Antal kombinationer
nrow(stabilitet_ny)

# Antal med positiv beta i alle fire loops
table(stabilitet_ny$Positiv_beta)

# Behold kun kombinationer med positiv sammenhæng
kandidater <- stabilitet_ny[
  stabilitet_ny$Positiv_beta,
]

# ==========================================================================
# Rangering efter forklaringsgrad og stabilitet
# ==========================================================================

# Høj gennemsnitlig R2 er bedre
kandidater$Rang_R2 <- rank(
  -kandidater$R2_gennemsnit
)

# Lav standardafvigelse er bedre
kandidater$Rang_stabilitet <- rank(
  kandidater$R2_sd
)

# Begge kriterier vægtes ligeligt
kandidater$Samlet_rang <-
  kandidater$Rang_R2 +
  kandidater$Rang_stabilitet

# Sortér efter samlet rangscore
kandidater <- kandidater[
  order(kandidater$Samlet_rang),
]

kandidater$Placering <- rank(
  kandidater$Samlet_rang,
  ties.method = "min"
)

rownames(kandidater) <- NULL

# Vis de 20 bedste kombinationer
head(kandidater, 20)

# ==========================================================================
# Sammenligning af de tre primære kandidater
# ==========================================================================

sammenlign_stabilitet <- kandidater[
  kandidater$Kombination %in% c(
    "F10",
    "F4+F10+F12+F13",
    "F4+F9+F10+F12+F13"
  ),
]

print(sammenlign_stabilitet)

# Vis de 10 bedste efter gennemsnitlig R2
head(
  kandidater[
    order(-kandidater$R2_gennemsnit),
    c(
      "Kombination",
      "R2_gennemsnit",
      "R2_sd",
      "Placering"
    )
  ],
  10
)
# ==========================================================================
# Figur 4.1 – Illustration af periodeudeladelse
# ==========================================================================

# Find start, slut og antal kvartaler for hver periode
periode_oversigt <- data.frame(
  Periode = 1:4,
  Start = tapply(faelles, perioder, min),
  Slut = tapply(faelles, perioder, max),
  Antal = as.numeric(table(perioder))
)

# Opret alle kombinationer af loops og perioder
figur_41_data <- expand.grid(
  Loop = 1:4,
  Periode = 1:4
)

# Markér den udeladte periode i hvert loop
figur_41_data$Status <- ifelse(
  figur_41_data$Loop == figur_41_data$Periode,
  "Udelades",
  "Beholdes"
)

# Lav aksetekster med periodernes afgrænsning
periode_labels <- paste0(
  "Periode ", periode_oversigt$Periode, "\n",
  periode_oversigt$Start, "–", periode_oversigt$Slut, "\n",
  periode_oversigt$Antal, " kvartaler"
)

# Beregn antal observationer i hver regression
loop_labels <- paste0(
  "Loop ", 1:4, "\n",
  nrow(X) - periode_oversigt$Antal,
  " kvartaler"
)

# Visualisér hvilke perioder der indgår i hvert loop
figur_41 <- ggplot(
  figur_41_data,
  aes(x = factor(Periode), y = factor(Loop), fill = Status)
) +
  geom_tile(
    colour = "white",
    linewidth = 2,
    width = 0.97,
    height = 0.90
  ) +
  geom_text(
    aes(label = Status, colour = Status),
    size = 4.5,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "Beholdes" = farve_blaa,
      "Udelades" = "#D9D9D9"
    )
  ) +
  scale_colour_manual(
    values = c(
      "Beholdes" = "white",
      "Udelades" = "grey30"
    )
  ) +
  scale_x_discrete(
    labels = periode_labels,
    position = "top"
  ) +
  scale_y_discrete(
    limits = as.character(4:1),
    labels = setNames(loop_labels, as.character(1:4))
  ) +
  labs(
    title = "Alle kvartaler indgår tre gange og udelades én gang",
    subtitle = glue(
      "{nrow(X)} kvartaler opdeles i fire sammenhængende perioder"
    ),
    x = NULL,
    y = NULL,
    caption = str_wrap(
      glue(
        "Kilde: Egne beregninger på Danmarks Statistik, FORV1 og NKN1.\n",
        "I hvert loop udelades ca. 25 % af observationerne, ",
        "mens de resterende ca. 75 % anvendes til regression. ",
        "Alle {ncol(X)} kombinationer genestimeres fire gange, ",
        "svarende til {ncol(X) * 4} regressioner. ",
        "Formålet er at undersøge robustheden over for ændringer ",
        "i datagrundlaget, ikke at teste prognosepræcision."
      ), 120
    )
  ) +
  tema_dk() +
  theme(
    legend.position = "none",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      face = "bold", lineheight = 1.2
    ),
    axis.text.y = element_text(
      face = "bold", lineheight = 1.2
    )
  )

print(figur_41)


# ==========================================================================
# Figur 4.2 – Forklaringsgrad og stabilitet
# ==========================================================================

# Kopiér kandidaterne til visualisering
figur_42_data <- kandidater

# Gruppér de tre primære kandidater
figur_42_data$Type <- "Øvrige kandidater"

figur_42_data$Type[
  figur_42_data$Kombination == "F10"
] <- "F10 alene"

figur_42_data$Type[
  figur_42_data$Kombination == "F4+F10+F12+F13"
] <- "Fire spørgsmål"

figur_42_data$Type[
  figur_42_data$Kombination == "F4+F9+F10+F12+F13"
] <- "Fem spørgsmål"

# Udvælg de tre kandidater til fremhævning
primaere <- figur_42_data[
  figur_42_data$Type != "Øvrige kandidater", ]

# Visualisér sammenhængen mellem R2 og stabilitet
figur_42 <- ggplot(
  figur_42_data,
  aes(x = R2_sd, y = R2_gennemsnit * 100)
) +
  geom_point(
    colour = farve_graa,
    alpha = 0.4,
    size = 1.8
  ) +
  geom_point(
    data = primaere,
    aes(colour = Type),
    size = 4
  ) +
  ggrepel::geom_text_repel(
    data = primaere,
    aes(label = Type, colour = Type),
    size = 4,
    fontface = "bold",
    show.legend = FALSE,
    max.overlaps = Inf,
    seed = 2026
  ) +
  scale_colour_manual(
    values = c(
      "F10 alene" = farve_orange,
      "Fire spørgsmål" = "#39FF14",
      "Fem spørgsmål" = "#FF0000"
    )
  ) +
  scale_x_continuous(labels = dk_akse) +
  scale_y_continuous(labels = dk_akse) +
  labs(
    title = paste(
      "Fire og fem spørgsmål kombinerer",
      "høj forklaringsgrad med høj stabilitet"
    ),
    subtitle = glue(
      "Sammenligning af {nrow(kandidater)} kombinationer ",
      "med positiv beta i alle fire loops"
    ),
    x = "Standardafvigelse i R² (lavere er bedre)",
    y = "Gennemsnitlig R² (%)",
    colour = NULL,
    caption = str_wrap(
      paste(
        "Kilde: Egne beregninger på Danmarks Statistik, FORV1 og NKN1.",
        "\nHvert punkt repræsenterer én kombination af spørgsmål.",
        "Forklaringsgraden beregnes som gennemsnittet af R² fra fire",
        "regressioner med forskellige perioder udeladt.",
        "Stabiliteten måles som standardafvigelsen af de fire R²-værdier.",
        "Kandidater øverst til venstre kombinerer høj forklaringsgrad",
        "med lav variation i forklaringsgraden."
      ), 120
    )
  ) +
  tema_dk()

print(figur_42)


# ==========================================================================
# Figur 4.3 – Forklaringsgrad på tværs af de fire loops
# ==========================================================================

# Udvælg de tre primære kandidater
figur_43_data <- sammenlign_stabilitet[
  , c("Kombination", "R2_loop1", "R2_loop2",
      "R2_loop3", "R2_loop4")
]

# Omform data til langt format
figur_43_data <- pivot_longer(
  figur_43_data,
  cols = -Kombination,
  names_to = "Loop",
  values_to = "R2"
)

# Tilføj loopnummer og omregn R2 til procent
figur_43_data$Loop <- as.integer(
  sub("R2_loop", "", figur_43_data$Loop)
)

figur_43_data$R2 <- figur_43_data$R2 * 100

# Giv indikatorerne korte betegnelser
figur_43_data$Indikator <- ifelse(
  figur_43_data$Kombination == "F10",
  "F10 alene",
  ifelse(
    figur_43_data$Kombination == "F4+F10+F12+F13",
    "Fire spørgsmål",
    "Fem spørgsmål"
  )
)

# Visualisér forklaringsgraden i hvert loop
figur_43 <- ggplot(
  figur_43_data,
  aes(x = Loop, y = R2,
      colour = Indikator, group = Indikator)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3.5) +
  scale_colour_manual(
    values = c(
      "F10 alene" = farve_orange,
      "Fire spørgsmål" = "#1F5FA8",
      "Fem spørgsmål" = "#279477"
    )
  ) +
  scale_x_continuous(
    breaks = 1:4,
    labels = paste0("Loop ", 1:4)
  ) +
  scale_y_continuous(
    labels = dk_akse
  ) +
  labs(
    title = paste(
      "Fire og fem spørgsmål har en mere stabil",
      "forklaringsgrad end F10 alene"
    ),
    subtitle = paste(
      "R² ved genestimering af regressionerne",
      "med én periode udeladt ad gangen"
    ),
    x = NULL,
    y = "Forklaringsgrad, R² (%)",
    colour = NULL,
    caption = str_wrap(
      paste(
        "Kilde: Egne beregninger på Danmarks Statistik, FORV1 og NKN1.",
        "\nHvert punkt viser forklaringsgraden i én genestimeret regression.",
        "Linjerne forbinder resultaterne fra de fire loops.",
        "En mindre variation mellem punkterne indikerer, at",
        "forklaringsgraden er mindre følsom over for periodeudeladelse.",
        "Loopene er ikke uafhængige og udgør ikke en tidsserie."
      ), 120
    )
  ) +
  tema_dk()

print(figur_43)

# ==========================================================================
# Figur 4.4 – Det endelige indikatorvalg
# ==========================================================================

# Udvælg de tre primære kandidater
figur_44_data <- sammenlign_stabilitet

# Tilføj korte indikatornavne
figur_44_data$Indikator <- factor(
  figur_44_data$Kombination,
  levels = c(
    "F10",
    "F4+F9+F10+F12+F13",
    "F4+F10+F12+F13"
  ),
  labels = c(
    "F10 alene",
    "Fem spørgsmål",
    "Fire spørgsmål"
  )
)

# Omregn gennemsnitlig R2 til procent
figur_44_data$R2_pct <- figur_44_data$R2_gennemsnit * 100

# Fælles farver til begge paneler
farver_44 <- c(
  "F10 alene" = farve_orange,
  "Fem spørgsmål" = "#279477",
  "Fire spørgsmål" = "#1F5FA8"
)

# Beregn reduktionen i standardafvigelsen i forhold til F10
reduktion_sd <- (1 -
                   figur_44_data$R2_sd[figur_44_data$Indikator == "Fire spørgsmål"] /
                   figur_44_data$R2_sd[figur_44_data$Indikator == "F10 alene"]
) * 100

# Venstre panel: gennemsnitlig forklaringsgrad
p_r2_44 <- ggplot(
  figur_44_data,
  aes(x = Indikator, y = R2_pct, fill = Indikator)
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(dk(R2_pct, 0.01), " %")),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(values = farver_44) +
  scale_y_continuous(
    labels = dk_akse,
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Gennemsnitlig forklaringsgrad",
    subtitle = "Højere er bedre",
    x = NULL,
    y = "Gennemsnitlig R² (%)"
  ) +
  tema_dk() +
  theme(legend.position = "none")

# Højre panel: variation i forklaringsgraden
p_sd_44 <- ggplot(
  figur_44_data,
  aes(x = Indikator, y = R2_sd, fill = Indikator)
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = dk(R2_sd, 0.0001)),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(values = farver_44) +
  scale_y_continuous(
    labels = dk_akse,
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Variation i forklaringsgraden",
    subtitle = "Lavere er bedre",
    x = NULL,
    y = "Standardafvigelse i R²"
  ) +
  tema_dk() +
  theme(legend.position = "none")

# Saml begge paneler i én figur
figur_44 <- (p_r2_44 + p_sd_44) +
  plot_annotation(
    title = glue(
      "Fire spørgsmål reducerer standardafvigelsen i R² med ",
      "{dk(reduktion_sd, 0.1)} % sammenlignet med F10"
    ),
    subtitle = paste(
      "Næsten samme gennemsnitlige forklaringsgrad",
      "med væsentligt større robusthed"
    ),
    caption = str_wrap(
      paste(
        "Kilde: Egne beregninger på Danmarks Statistik, FORV1 og NKN1.",
        "\nBegge mål beregnes på baggrund af de fire periodeudeladelser.",
        "Indikatoren med fire spørgsmål vælges frem for fem,",
        "da forskellen i forklaringsgrad og stabilitet er lille,",
        "mens indikatoren er simplere."
      ), 120
    ),
    theme = tema_dk()
  )

print(figur_44)

