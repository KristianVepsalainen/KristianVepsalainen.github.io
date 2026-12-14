# EPREL-rekisterin näyttödata postaukseen "Kuinka paljon sähköä kunnan tekoäly vie?"
#
# EPREL (European Product Registry for Energy Labelling) on EU:n avoin rekisteri,
# johon jokaisen energiamerkityn tuotteen valmistajan on ilmoitettava tuotteensa.
# Näytöistä rekisterissä on mm. tehontarve päällä ollessa (on mode, SDR).
#
# API-avain: EU:n käyttöehtojen mukaan avain toimitetaan erikseen. Jos sinulla on
# avain, lisää se .Renviron-tiedostoon riville EPREL_API_KEY=... . Skripti kokeilee
# ensin ilman avainta.
#
# AJA VAIHEITTAIN:
#   1) Aja kohta "1. KOETTELU" ja katso tulostetut kenttien nimet.
#   2) Jos kenttien tunnistus (kohta 2) pysähtyy, korjaa regexit tulosteen mukaan.
#   3) Aja koko haku.

library(httr2)
library(dplyr)
library(purrr)
library(tibble)
library(here)
library(qs2)

select <- dplyr::select
filter <- dplyr::filter

kansio <- here("data", "tekoaly-sahko")
dir.create(kansio, showWarnings = FALSE, recursive = TRUE)
raaka_kansio <- here("data", "tekoaly-sahko", "raw")
dir.create(raaka_kansio, showWarnings = FALSE, recursive = TRUE)

perus_url <- "https://eprel.ec.europa.eu/api/products/electronicdisplays"
avain <- Sys.getenv("EPREL_API_KEY")

eprel_req <- function(sivu, koko = 100) {
  r <- request(perus_url) |>
    req_url_query(`_page` = sivu, `_limit` = koko) |>
    req_user_agent("kristianvepsalainen.com research") |>
    req_retry(max_tries = 4, backoff = \(i) 2^i) |>
    req_throttle(rate = 2) # max 2 pyyntöä sekunnissa
  if (nzchar(avain)) r <- req_headers(r, `x-api-key` = avain)
  r
}

# ---- 1. KOETTELU ---------------------------------------------------------------
koe <- eprel_req(1, 5) |> req_perform()
stopifnot(resp_status(koe) == 200)
koe_json <- resp_body_json(koe, check_type = FALSE, simplifyVector = TRUE)
str(koe_json, max.level = 2)

# Tuotelista voi olla suoraan listana tai kentän "hits" alla
poimi_tuotteet <- function(j) {
  if (is.data.frame(j)) return(j)
  if (!is.null(j$hits)) return(j$hits)
  stop("Tuntematon vastausrakenne, katso str(koe_json)")
}
koe_df <- poimi_tuotteet(koe_json)
print(names(koe_df))

# ---- 2. KENTTIEN TUNNISTUS -------------------------------------------------------
loyda <- function(nimet, kuvio, kuvaus) {
  osumat <- grep(kuvio, nimet, ignore.case = TRUE, value = TRUE)
  if (length(osumat) == 0) stop("Kenttää ei löytynyt: ", kuvaus,
                                 ". Nimet: ", paste(nimet, collapse = ", "))
  if (length(osumat) > 1) message(kuvaus, ": useita osumia, käytetään ", osumat[1],
                                  " (muut: ", paste(osumat[-1], collapse = ", "), ")")
  osumat[1]
}
k_teho  <- loyda(names(koe_df), "on.?mode.*sdr|powerOnModeSDR", "on mode SDR -teho")
k_tuuma <- loyda(names(koe_df), "diagonal.*inch", "lävistäjä tuumina")
k_kateg <- loyda(names(koe_df), "category|displayType", "näyttökategoria")
k_id    <- loyda(names(koe_df), "^eprelRegistrationNumber$|registrationNumber|^id$", "tunniste")

# ---- 3. KOKO HAKU (välimuisti sivuittain, jotta katkos ei hukkaa työtä) ----------
hae_sivu <- function(sivu) {
  tiedosto <- file.path(raaka_kansio, sprintf("sivu_%05d.qs2", sivu))
  if (file.exists(tiedosto)) return(qs_read(tiedosto))
  df <- eprel_req(sivu) |> req_perform() |>
    resp_body_json(check_type = FALSE, simplifyVector = TRUE) |>
    poimi_tuotteet()
  if (NROW(df) == 0) return(NULL)
  df <- df |> select(all_of(c(k_id, k_teho, k_tuuma, k_kateg)))
  qs_save(df, tiedosto)
  df
}

sivut <- list(); sivu <- 1
repeat {
  df <- hae_sivu(sivu)
  if (is.null(df)) break
  sivut[[sivu]] <- df
  if (NROW(df) < 100) break
  sivu <- sivu + 1
}

naytot <- bind_rows(sivut) |>
  transmute(
    id     = as.character(.data[[k_id]]),
    teho_w = as.numeric(.data[[k_teho]]),
    tuuma  = as.numeric(.data[[k_tuuma]]),
    kategoria = as.character(.data[[k_kateg]])
  ) |>
  distinct(id, .keep_all = TRUE)

# ---- 4. TARKISTUKSET -------------------------------------------------------------
print(count(naytot, kategoria, sort = TRUE))
stopifnot(
  nrow(naytot) > 1000,
  !anyDuplicated(naytot$id),
  mean(is.na(naytot$teho_w)) < 0.05,
  any(grepl("monitor", naytot$kategoria, ignore.case = TRUE))
)

# Toimistonäytöt: kategoria "Monitor" ja koko 21,5–27 tuumaa
toimisto <- naytot |>
  filter(grepl("monitor", kategoria, ignore.case = TRUE),
         between(tuuma, 21.5, 27),
         teho_w > 0, teho_w < 150) # yli 150 W ei ole toimistonäyttö vaan virhe

stopifnot(nrow(toimisto) >= 300,
          between(median(toimisto$teho_w), 5, 60)) # järkevyysraja, ei tulosodotus
summary(toimisto$teho_w)

qd_save(toimisto, here("data", "tekoaly-sahko", "eprel_toimistonaytot.qs2"))
