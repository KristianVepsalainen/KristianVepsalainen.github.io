# ENERGY STAR -sertifioitujen näyttöjen data postaukseen
# "Kuinka paljon sähköä kunnan tekoäly vie?"
#
# Lähde: U.S. EPA, ENERGY STAR Certified Displays (data.energystar.gov, aineisto qbg3-d468).
# Avoin data, ei API-avainta. Lisenssi: https://edg.epa.gov/EPA_Data_License.html
#
# Korvaa EPREL-haun: EPRELin API vaatii avaimen, jonka saa vain sähköisellä
# leimalla tai digitaalisella allekirjoituksella varustettua ilmoitusta vastaan.
#
# AJA VAIHEITTAIN: kohta 1 lataa ja tulostaa sarakkeet, kohta 2 tunnistaa ne.

library(dplyr)
library(readr)
library(stringr)
library(here)
library(qs2)

select <- dplyr::select
filter <- dplyr::filter

kansio <- here("data", "tekoaly-sahko")
dir.create(kansio, showWarnings = FALSE, recursive = TRUE)
raaka <- here("data", "tekoaly-sahko", "raw", "energystar_displays.csv")
dir.create(dirname(raaka), showWarnings = FALSE, recursive = TRUE)

# ---- 1. LATAUS -------------------------------------------------------------------
url <- "https://data.energystar.gov/api/views/qbg3-d468/rows.csv?accessType=DOWNLOAD"
if (!file.exists(raaka)) download.file(url, raaka, mode = "wb")

es <- read_csv(raaka, show_col_types = FALSE, guess_max = 1e5)
stopifnot(nrow(es) > 500)
print(names(es))

# ---- 2. SARAKKEIDEN TUNNISTUS ------------------------------------------------------
loyda <- function(nimet, kuvio, kuvaus) {
  osumat <- grep(kuvio, nimet, ignore.case = TRUE, value = TRUE)
  if (length(osumat) == 0) stop("Saraketta ei löytynyt: ", kuvaus,
                                 ". Sarakkeet: ", paste(nimet, collapse = " | "))
  if (length(osumat) > 1) message(kuvaus, ": useita osumia, käytetään '", osumat[1],
                                  "' (muut: ", paste(osumat[-1], collapse = ", "), ")")
  osumat[1]
}
k_teho   <- loyda(names(es), "^On Mode Power \\(watts\\)$", "On Mode -teho")
k_tuuma  <- loyda(names(es), "^Screen Size \\(inches\\)$", "näytön koko")
k_tyyppi <- loyda(names(es), "^Product Type$", "tuotetyyppi")
k_id     <- loyda(names(es), "^ENERGY STAR Unique ID$", "tunniste")
k_markk  <- loyda(names(es), "^Markets$", "markkinat")

naytot <- es |>
  transmute(
    id     = as.character(.data[[k_id]]),
    teho_w = parse_number(as.character(.data[[k_teho]])),
    tuuma  = parse_number(as.character(.data[[k_tuuma]])),
    tyyppi = as.character(.data[[k_tyyppi]]),
    markkinat = if (!is.na(k_markk)) as.character(.data[[k_markk]]) else NA_character_
  ) |>
  distinct(id, .keep_all = TRUE)

# ---- 3. TARKISTUKSET ---------------------------------------------------------------
print(count(naytot, tyyppi, sort = TRUE))
stopifnot(
  !anyDuplicated(naytot$id),
  mean(is.na(naytot$teho_w)) < 0.05,
  mean(is.na(naytot$tuuma)) < 0.05,
  any(grepl("monitor", naytot$tyyppi, ignore.case = TRUE))
)

toimisto <- naytot |>
  filter(grepl("monitor", tyyppi, ignore.case = TRUE),
         between(tuuma, 21.5, 27),
         teho_w > 0, teho_w < 150)

# Euroopan markkinoille ilmoitetut mallit, jos tieto on saatavilla
eurooppa_kuvio <- "Europe|European Union|Finland|Germany|France|Sweden|Netherlands|Switzerland"
toimisto <- toimisto |>
  mutate(eurooppa = !is.na(markkinat) & str_detect(markkinat, regex(eurooppa_kuvio, ignore_case = TRUE)))
message("Toimistonäyttöjä: ", nrow(toimisto), ", joista Euroopan markkinoille: ", sum(toimisto$eurooppa))

stopifnot(nrow(toimisto) >= 300,
          between(median(toimisto$teho_w), 5, 60)) # järkevyysraja, ei tulosodotus
print(summary(toimisto$teho_w))
print(toimisto |> group_by(eurooppa) |> summarise(n = n(), mediaani = median(teho_w)))

qd_save(toimisto, here("data", "tekoaly-sahko", "energystar_toimistonaytot.qs2"))
