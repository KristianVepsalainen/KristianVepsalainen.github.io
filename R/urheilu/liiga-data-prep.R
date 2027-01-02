# R/liiga/liiga-data-prep.R
# Hakee Liigan runkosarjaottelut liiga.fi:n julkisesta JSON-rajapinnasta
# kausilta 2014-15 ... 2026-27 (rajapinnan season-parametri = kevään vuosi).
# Tallentaa: data/liiga/liiga_ottelut.qs2
#
# Ajo kahdessa vaiheessa:
#   1) Aja kohta "VAIHE 1" ja katso, että testikauden sarakkeet löytyvät.
#   2) Aja loput.

library(httr2)
library(jsonlite)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(lubridate)
library(qs2)
library(here)

select <- dplyr::select
filter <- dplyr::filter

dir.create(here("data", "urheilu", "raw"), recursive = TRUE, showWarnings = FALSE)

kaudet <- 2015:2027
nykykausi <- max(kaudet)

hae_raaka <- function(kausi, sarja = "runkosarja") {
  polku <- here("data", "urheilu", "raw", sprintf("%s_%d.json", sarja, kausi))
  # Nykykausi haetaan aina uudestaan, koska se on kesken
  if (!file.exists(polku) || kausi == nykykausi) {
    resp <- request("https://liiga.fi/api/v2/games") |>
      req_url_query(tournament = sarja, season = kausi) |>
      req_user_agent("kristianvepsalainen.com, avoimen datan analyysi") |>
      req_retry(max_tries = 3) |>
      req_throttle(rate = 0.5) |>
      req_perform()
    writeLines(resp_body_string(resp), polku, useBytes = TRUE)
  }
  fromJSON(polku, flatten = TRUE)
}

tarvittavat <- c(
  "id", "start", "ended", "spectators", "finishedType",
  "homeTeam.teamName", "homeTeam.goals",
  "awayTeam.teamName", "awayTeam.goals"
)

# ---- VAIHE 1: testaa yksi kausi ennen koko silmukkaa ----
testi <- hae_raaka(2026)
stopifnot(is.data.frame(testi), nrow(testi) > 300)
puuttuu <- setdiff(tarvittavat, names(testi))
if (length(puuttuu) > 0) {
  stop(
    "Rajapinnan rakenne on muuttunut. Puuttuu: ", paste(puuttuu, collapse = ", "),
    "\nSaatavilla olevat sarakkeet:\n", paste(names(testi), collapse = ", ")
  )
}
print(count(testi, finishedType))
print(head(sort(unique(testi$homeTeam.teamName)), 20))

# ---- VAIHE 2: kaikki kaudet ----
siisti <- function(df, kausi) {
  puuttuu <- setdiff(tarvittavat, names(df))
  if (length(puuttuu) > 0) {
    stop("Kausi ", kausi, ": puuttuu ", paste(puuttuu, collapse = ", "))
  }
  tibble(
    ottelu_id     = paste(kausi, df$id, sep = "_"),
    kausi         = kausi,
    alku          = with_tz(ymd_hms(df$start, quiet = TRUE), "Europe/Helsinki"),
    pelattu       = as.logical(df$ended),
    katsojat      = suppressWarnings(as.numeric(df$spectators)),
    paattyi       = as.character(df$finishedType),
    koti_nimi     = as.character(df$homeTeam.teamName),
    vieras_nimi   = as.character(df$awayTeam.teamName),
    koti_maalit   = suppressWarnings(as.integer(df$homeTeam.goals)),
    vieras_maalit = suppressWarnings(as.integer(df$awayTeam.goals)),
    halli         = if ("iceRink.name" %in% names(df)) as.character(df$iceRink.name) else NA_character_
  )
}

raaka <- map(kaudet, \(k) siisti(hae_raaka(k), k)) |> list_rbind()

# ---- Joukkueiden tunnistus ----
# Kaupunkien koordinaatit ovat keskustojen likiarvoja (kartta-asteikolle riittävät)
seurat <- tribble(
  ~joukkue,       ~tunniste,                  ~kaupunki,      ~lon,  ~lat,  ~kuusikko,
  "HIFK",         "^hifk",                    "Helsinki",     24.94, 60.17, TRUE,
  "Jokerit",      "jokerit",                  "Helsinki",     24.94, 60.17, TRUE,
  "TPS",          "^tps",                     "Turku",        22.27, 60.45, TRUE,
  "Kiekko-Espoo", "k-espoo|kiekko-espoo",     "Espoo",        24.66, 60.21, TRUE,
  "JYP",          "^jyp",                     "Jyväskylä",    25.75, 62.24, TRUE,
  "Tappara",      "tappara",                  "Tampere",      23.76, 61.50, TRUE,
  "Ilves",        "ilves",                    "Tampere",      23.76, 61.50, FALSE,
  "Kärpät",       "k(ä|a)rp(ä|a)t",           "Oulu",         25.47, 65.01, FALSE,
  "KalPa",        "kalpa",                    "Kuopio",       27.68, 62.89, FALSE,
  "Ässät",        "(ä|a)ss(ä|a)t",            "Pori",         21.80, 61.49, FALSE,
  "Lukko",        "lukko",                    "Rauma",        21.51, 61.13, FALSE,
  "Sport",        "sport",                    "Vaasa",        21.62, 63.10, FALSE,
  "Pelicans",     "pelicans",                 "Lahti",        25.66, 60.98, FALSE,
  "HPK",          "^hpk",                     "Hämeenlinna",  24.46, 61.00, FALSE,
  "SaiPa",        "saipa",                    "Lappeenranta", 28.19, 61.06, FALSE,
  "KooKoo",       "kookoo",                   "Kouvola",      26.70, 60.87, FALSE,
  "Jukurit",      "jukurit",                  "Mikkeli",      27.27, 61.69, FALSE,
  "Blues",        "blues",                    "Espoo",        24.66, 60.21, FALSE
)

tunnista <- function(nimi) {
  osumat <- seurat$joukkue[str_detect(str_to_lower(nimi), seurat$tunniste)]
  if (length(osumat) == 1) osumat else NA_character_
}
nimet <- tibble(nimi = unique(c(raaka$koti_nimi, raaka$vieras_nimi))) |>
  mutate(joukkue = map_chr(nimi, tunnista))
if (anyNA(nimet$joukkue)) {
  stop("Tunnistamattomat joukkuenimet: ",
       paste(nimet$nimi[is.na(nimet$joukkue)], collapse = ", "),
       "\nLisää ne seurat-taulukkoon.")
}

jatko_regex <- regex("EXTENDED|WINNING_SHOT|OVERTIME|SHOOTOUT", ignore_case = TRUE)

ottelut <- raaka |>
  left_join(nimet, by = c("koti_nimi" = "nimi")) |>
  rename(joukkue_koti = joukkue) |>
  left_join(nimet, by = c("vieras_nimi" = "nimi")) |>
  rename(joukkue_vieras = joukkue) |>
  left_join(select(seurat, joukkue, koti_kuusikko = kuusikko), by = c("joukkue_koti" = "joukkue")) |>
  left_join(select(seurat, joukkue, vieras_kuusikko = kuusikko), by = c("joukkue_vieras" = "joukkue")) |>
  mutate(
    jatkoaika = pelattu & str_detect(coalesce(paattyi, ""), jatko_regex),
    # Koronarajoitukset: kausi 2020-21 kokonaan ja talven 2021-22 rajoitusjakso
    koronarajoitus = kausi == 2021 |
      (alku >= ymd("2021-11-29", tz = "Europe/Helsinki") &
       alku <  ymd("2022-03-01", tz = "Europe/Helsinki"))
  )

# ---- Tarkistukset ----
stopifnot(
  !anyDuplicated(ottelut$ottelu_id),
  all(ottelut$joukkue_koti != ottelut$joukkue_vieras),
  !anyNA(ottelut$alku),
  # pelatuilla otteluilla maalit ja voittaja (Liigassa ei tasapelejä)
  all(!is.na(ottelut$koti_maalit[ottelut$pelattu])),
  all(ottelut$koti_maalit[ottelut$pelattu] != ottelut$vieras_maalit[ottelut$pelattu]),
  # jatkoaikatunniste osuu johonkin
  sum(ottelut$jatkoaika) > 100
)

per_kausi <- ottelut |>
  count(kausi, joukkue_koti) |>
  group_by(kausi) |>
  summarise(joukkueita = n(), min_koti = min(n), max_koti = max(n))
print(per_kausi)
# kotiotteluiden määrä saa vaihdella hieman lohkojaon vuoksi, ei paljon
stopifnot(all(per_kausi$max_koti - per_kausi$min_koti <= 6))
stopifnot(per_kausi$joukkueita[per_kausi$kausi == nykykausi] == 17)

# Katsojamäärän järkevyys: nollat ja puuttuvat raportoidaan
print(ottelut |> filter(pelattu, !koronarajoitus) |>
        summarise(puuttuu = sum(is.na(katsojat)), nollia = sum(katsojat == 0, na.rm = TRUE),
                  maks = max(katsojat, na.rm = TRUE)))

qd_save(ottelut, here("data", "urheilu", "liiga_ottelut.qs2"))
qd_save(seurat,  here("data", "urheilu", "liiga_seurat.qs2"))
message("Tallennettu ", nrow(ottelut), " ottelua.")
