# =============================================================================
# 09-marraskuu-haku.R
#
# Peltipoliisi-sarja: aineisto ennusteen tarkistusta varten.
#
# Sarjan ensimmaisessa osassa kirjattiin viisi ennustetta marraskuulle 2026.
# Tama skripti hakee datan, jolla ne tarkistetaan.
#
# JAKSO
#
# 26.9.-30.11. seka 2026 etta 2025. Alku jatkuu siita mihin aiempi aineisto
# paattyi, ja loppu kattaa koko marraskuun. Verrokkivuosi on valttamaton,
# koska marraskuussa on pimeaa, lunta ja talvirajoitukset.
#
# TALVINOPEUSRAJOITUKSET
#
# Talvi- ja pimean ajan nopeusrajoitukset tulivat voimaan 28.-30.10.2026.
# Moottoriteilla 120 laskee sataan ja useilla 100-teilla rajoitus laskee
# kahdeksaankymmeneen. Kehä I:n 60, 70 ja 80 sailyvat paaosin.
#
# Tama koskee siis nimenomaan VERROKKIPISTEITA, ja ylitysosuus lasketaan
# rajasta. Siksi skripti myos PAATTELEE rajan muutoksen datasta: jos
# pisteen vapaan virran 85. persentiili putoaa portaittain loka-marraskuun
# vaihteessa, rajoitus on vaihtunut.
#
# Ajoaika noin tunti. Keskeytettavissa, valimuisti per (piste, paiva).
# =============================================================================

library(here)
library(tidyverse)
library(httr2)
library(qs2)
library(lubridate)

select <- dplyr::select
filter <- dplyr::filter

DATA_DIR  <- here("data", "peltipoliisi")
CACHE_DIR <- file.path(DATA_DIR, "cache_talvi")
dir.create(CACHE_DIR, recursive = TRUE, showWarnings = FALSE)

DIGITRAFFIC_USER <- "kristianvepsalainen.com / ennusteen-tarkistus"

AIKAVALI_SKAALA <- 1000      # varmistettu aiemmin: millisekunti
VAPAA_VIRTA_S   <- 5
FOKUSPISTEET    <- c(116L)   # Leppasolmu: tuntitason taysi histogrammi

JAKSO_2026 <- seq(as.Date("2026-09-26"), as.Date("2026-11-30"), by = "day")
JAKSO_2025 <- seq(as.Date("2025-09-26"), as.Date("2025-11-30"), by = "day")
PAIVAT <- c(JAKSO_2025, JAKSO_2026)

ERA_KOKO <- 100L

# --- Pisteet -----------------------------------------------------------------

polku_pisteet <- file.path(DATA_DIR, "valitut_pisteet.qs2")
if (!file.exists(polku_pisteet))
  stop("valitut_pisteet.qs2 puuttuu. Aja 01a-asemat-korjaus.R ensin.")

PISTEET <- qd_read(polku_pisteet)$lam_id
stopifnot(length(PISTEET) > 0, 116L %in% PISTEET)

message("Pisteita: ", length(PISTEET),
        " | paivia: ", length(PAIVAT),
        " | tiedostoja: ", length(PISTEET) * length(PAIVAT))

# --- Haku --------------------------------------------------------------------

LAM_SARAKKEET <- c(
  "pistetunnus", "vuosi", "paiva", "tunti", "minuutti", "sekunti", "sadasosa",
  "pituus", "kaista", "suunta", "luokka", "nopeus", "faulty",
  "kokonaisaika", "aikavali", "jonoalku")

lataa_lamraw <- function(lam_id, pvm) {
  url <- sprintf(
    "https://tie.digitraffic.fi/api/tms/v1/history/raw/lamraw_%d_%d_%d.csv",
    lam_id, as.integer(format(pvm, "%y")), yday(pvm))

  resp <- request(url) |>
    req_headers("Digitraffic-User" = DIGITRAFFIC_USER) |>
    req_throttle(rate = 50 / 60) |>
    req_retry(max_tries = 3, backoff = \(i) 2^i) |>
    req_error(is_error = \(r) FALSE) |>
    req_perform()

  if (resp_status(resp) != 200) return(NULL)
  txt <- resp_body_string(resp)
  if (nchar(txt) < 200) return(NULL)

  eka <- sub("\n.*$", "", txt)
  if (lengths(regmatches(eka, gregexpr(";", eka))) + 1L != length(LAM_SARAKKEET))
    return(NULL)

  suppressWarnings(readr::read_delim(
    I(txt), delim = ";", col_names = LAM_SARAKKEET,
    col_types = readr::cols(.default = readr::col_double()),
    skip = if (grepl("[A-Za-z]", eka)) 1L else 0L,
    locale = readr::locale(decimal_mark = ".")))
}

# Sama tiivistys kuin sarjan aiemmassa aineistossa, jotta taulut ovat
# yhteensopivia. Muuttaminen rikkoisi vertailukelpoisuuden.
tiivista <- function(d, lam_id, pvm) {
  dd <- d |>
    filter(faulty == 0, nopeus >= 2, nopeus <= 198,
           suunta %in% c(1, 2), kaista >= 1, kaista <= 8,
           luokka >= 1, luokka <= 9) |>
    mutate(
      nopeus = as.integer(round(nopeus)),
      tunti  = as.integer(tunti),
      suunta = as.integer(suunta),
      kaista = as.integer(kaista),
      lk_ryhma = case_when(luokka == 1 ~ 1L, luokka == 8 ~ 3L, TRUE ~ 2L),
      aikavali_s = aikavali / AIKAVALI_SKAALA,
      vapaa = as.integer(aikavali_s >= VAPAA_VIRTA_S))

  if (nrow(dd) == 0) return(NULL)

  hist_h <- dd |>
    count(tunti, suunta, kaista, lk_ryhma, vapaa, nopeus, name = "n") |>
    mutate(lam_id = as.integer(lam_id), pvm = pvm)

  hist_pv <- hist_h |>
    group_by(lam_id, pvm, suunta, kaista, lk_ryhma, vapaa, nopeus) |>
    summarise(n = sum(n), .groups = "drop") |>
    mutate(across(everything(), \(x) if (is.numeric(x)) as.integer(x) else x))

  tunti_yht <- dd |>
    filter(lk_ryhma == 1L) |>
    group_by(tunti, suunta, kaista) |>
    summarise(
      n = n(),
      n_vapaa = sum(vapaa),
      ka_nopeus = mean(nopeus),
      kh_nopeus = sd(nopeus),
      p50 = quantile(nopeus, 0.50, names = FALSE),
      p85 = quantile(nopeus, 0.85, names = FALSE),
      p95 = quantile(nopeus, 0.95, names = FALSE),
      ka_nopeus_vapaa = if (sum(vapaa) >= 20) mean(nopeus[vapaa == 1]) else NA_real_,
      p85_vapaa = if (sum(vapaa) >= 20) quantile(nopeus[vapaa == 1], 0.85, names = FALSE) else NA_real_,
      med_aikavali_s = median(aikavali_s),
      ka_pituus = mean(pituus),
      .groups = "drop") |>
    mutate(lam_id = as.integer(lam_id), pvm = pvm, lk_ryhma = 1L)

  # aikaluokka lisataan, jotta taulu vastaa sarjan aiempaa tuntiaineistoa.
  tunti_yht <- tunti_yht |>
    mutate(aikaluokka = case_when(
      tunti >= 6  & tunti <  9 ~ 1L,   # aamuruuhka
      tunti >= 9  & tunti < 15 ~ 2L,   # paiva
      tunti >= 15 & tunti < 18 ~ 3L,   # iltaruuhka
      TRUE                     ~ 4L))  # ilta ja yo

  list(
    hist_pv = hist_pv |>
      select(lam_id, pvm, suunta, kaista, lk_ryhma, vapaa, nopeus, n),
    hist_h = if (lam_id %in% FOKUSPISTEET)
      hist_h |> select(lam_id, pvm, tunti, suunta, kaista, lk_ryhma,
                       vapaa, nopeus, n) else NULL,
    tunti = tunti_yht |> select(lam_id, pvm, tunti, suunta, kaista, lk_ryhma,
                                everything())
  )
}

cache_polku <- function(lam_id, pvm) {
  file.path(CACHE_DIR, sprintf("tal_%d_%s.qs2", lam_id, format(pvm, "%Y%m%d")))
}

kasittele <- function(lam_id, pvm) {
  polku <- cache_polku(lam_id, pvm)
  if (file.exists(polku)) return(invisible(NULL))

  raaka <- tryCatch(lataa_lamraw(lam_id, pvm), error = function(e) NULL)

  if (is.null(raaka) || nrow(raaka) == 0) {
    qs_save(list(status = "puuttuu", lam_id = lam_id, pvm = pvm), polku)
    return(invisible(NULL))
  }

  if (!all(raaka$pistetunnus == lam_id) || !all(raaka$paiva == yday(pvm)))
    stop(sprintf("Piste %d %s: sisalto ei vastaa pyyntoa.", lam_id, pvm))

  t <- tiivista(raaka, lam_id, pvm)
  qs_save(list(status = "ok", lam_id = lam_id, pvm = pvm,
               hist_pv = t$hist_pv, hist_h = t$hist_h, tunti = t$tunti),
          polku)
  invisible(NULL)
}

koe <- lataa_lamraw(116L, max(JAKSO_2026))
if (is.null(koe)) {
  for (d in as.list(rev(tail(JAKSO_2026, 10)))) {
    koe <- lataa_lamraw(116L, d); if (!is.null(koe)) break
  }
}
if (is.null(koe))
  stop("Koeajo epaonnistui. Marraskuun data ei ehka ole viela saatavilla.")
message("Koeajo ok: ", nrow(koe), " rivia")

grid <- tidyr::expand_grid(lam_id = PISTEET, pvm = PAIVAT)
message("Valmiina jo: ",
        sum(file.exists(map2_chr(grid$lam_id, grid$pvm, cache_polku))),
        " / ", nrow(grid))

pwalk(grid, kasittele, .progress = TRUE)

# --- Kokoaminen erissa -------------------------------------------------------

odotetut <- map2_chr(grid$lam_id, grid$pvm, cache_polku)
if (any(!file.exists(odotetut)))
  stop(sum(!file.exists(odotetut)), " tiedostoa puuttuu. Aja uudelleen.")

erat <- split(odotetut, ceiling(seq_along(odotetut) / ERA_KOKO))
k_pv <- vector("list", length(erat))
k_h  <- vector("list", length(erat))
k_t  <- vector("list", length(erat))
k_p  <- vector("list", length(erat))

for (i in seq_along(erat)) {
  x <- map(erat[[i]], qs_read)
  ok <- keep(x, \(e) e$status == "ok")
  k_p[[i]] <- x |> keep(\(e) e$status == "puuttuu") |>
    map_dfr(\(e) tibble(lam_id = e$lam_id, pvm = e$pvm))
  if (length(ok) > 0) {
    k_pv[[i]] <- map_dfr(ok, "hist_pv")
    k_h[[i]]  <- map_dfr(ok, "hist_h")
    k_t[[i]]  <- map_dfr(ok, "tunti")
  }
  rm(x, ok); gc(verbose = FALSE)
  if (i %% 10 == 0 || i == length(erat))
    message(sprintf("  era %d / %d", i, length(erat)))
}

hist_pv_talvi <- bind_rows(k_pv); rm(k_pv); gc(verbose = FALSE)
hist_h_talvi  <- bind_rows(k_h);  rm(k_h);  gc(verbose = FALSE)
tunti_talvi   <- bind_rows(k_t);  rm(k_t);  gc(verbose = FALSE)
puuttuvat     <- bind_rows(k_p);  rm(k_p);  gc(verbose = FALSE)

stopifnot(
  nrow(hist_pv_talvi) > 0,
  !any(duplicated(hist_pv_talvi[c("lam_id","pvm","suunta","kaista",
                                  "lk_ryhma","vapaa","nopeus")])),
  !any(duplicated(tunti_talvi[c("lam_id","pvm","tunti","suunta","kaista")])))

qd_save(hist_pv_talvi, file.path(DATA_DIR, "lam_hist_pv_talvi.qs2"))
qd_save(hist_h_talvi,  file.path(DATA_DIR, "lam_hist_h_talvi.qs2"))
qd_save(tunti_talvi,   file.path(DATA_DIR, "lam_tunti_talvi.qs2"))
qd_save(puuttuvat,     file.path(DATA_DIR, "lam_puuttuvat_talvi.qs2"))

for (f in c("lam_hist_pv_talvi.qs2", "lam_hist_h_talvi.qs2",
            "lam_tunti_talvi.qs2")) {
  message(sprintf("%-26s %6.1f MB", f,
                  file.size(file.path(DATA_DIR, f)) / 1024^2))
}

# --- Kalenteri ja saa uudelle jaksolle ---------------------------------------

hae_saa <- function() {
  polku <- file.path(DATA_DIR, "saa_talvi.qs2")
  if (file.exists(polku)) return(qd_read(polku))

  kuukaudet <- unique(floor_date(PAIVAT, "month"))

  hae_kk <- function(alku) {
    loppu <- min(ceiling_date(alku, "month") - days(1), max(PAIVAT))
    url <- paste0(
      "https://opendata.fmi.fi/wfs?service=WFS&version=2.0.0",
      "&request=getFeature",
      "&storedquery_id=fmi::observations::weather::daily::simple",
      "&place=Helsinki",
      "&starttime=", format(alku, "%Y-%m-%d"), "T00:00:00Z",
      "&endtime=", format(loppu, "%Y-%m-%d"), "T23:59:59Z",
      "&parameters=rrday,tday,snow")
    resp <- request(url) |> req_retry(max_tries = 3) |> req_perform()
    xml <- xml2::read_xml(resp_body_string(resp))
    elems <- xml2::xml_find_all(xml, "//*[local-name()='BsWfsElement']")
    if (length(elems) == 0) return(tibble())
    kentta <- function(nimi)
      xml2::xml_text(xml2::xml_find_first(
        elems, paste0(".//*[local-name()='", nimi, "']")))
    tibble(aika = kentta("Time"), muuttuja = kentta("ParameterName"),
           arvo = suppressWarnings(as.numeric(kentta("ParameterValue"))))
  }

  raaka <- map_dfr(kuukaudet, hae_kk, .progress = TRUE)
  stopifnot(nrow(raaka) > 0)

  saa <- raaka |>
    mutate(pvm = as.Date(aika)) |>
    select(pvm, muuttuja, arvo) |>
    pivot_wider(names_from = muuttuja, values_from = arvo, values_fn = mean)

  if ("rrday" %in% names(saa))
    saa <- saa |> rename(sade_mm = rrday) |>
      mutate(sade_mm = if_else(sade_mm < 0, NA_real_, sade_mm))
  if ("tday" %in% names(saa)) saa <- saa |> rename(lampotila_c = tday)
  if ("snow" %in% names(saa))
    saa <- saa |> rename(lumi_cm = snow) |>
      mutate(lumi_cm = if_else(lumi_cm < 0, NA_real_, lumi_cm))

  qd_save(saa, polku)
  saa
}

saa <- hae_saa()

arkipyhat <- as.Date(c("2025-10-31", "2025-11-01", "2025-12-06",
                       "2026-10-31", "2026-11-01", "2026-12-06"))

kalenteri_talvi <- tibble(pvm = PAIVAT) |>
  mutate(vuosi = year(pvm),
         viikonpaiva = wday(pvm, week_start = 1),
         arkipaiva = viikonpaiva <= 5,
         arkipyha = pvm %in% arkipyhat,
         viikko = isoweek(pvm)) |>
  left_join(saa, by = "pvm")

stopifnot(nrow(kalenteri_talvi) == length(PAIVAT))
qd_save(kalenteri_talvi, file.path(DATA_DIR, "kalenteri_talvi.qs2"))

# --- Diagnostiikka -----------------------------------------------------------

viiva <- function(x) cat("\n", strrep("=", 70), "\n", x, "\n",
                         strrep("=", 70), "\n", sep = "")

viiva("1. KATTAVUUS")

print(as.data.frame(
  hist_pv_talvi |>
    mutate(vuosi = year(pvm), kk = month(pvm)) |>
    group_by(lam_id, vuosi) |>
    summarise(paivia = n_distinct(pvm),
              ajon_pv = round(sum(as.numeric(n)) / n_distinct(pvm)),
              .groups = "drop") |>
    pivot_wider(names_from = vuosi, values_from = c(paivia, ajon_pv))))

cat("\nPuuttuvia pistepaivia:", nrow(puuttuvat), "\n")
if (nrow(puuttuvat) > 0)
  print(as.data.frame(puuttuvat |> count(pvm, sort = TRUE) |> head(10)))

viiva("2. TALVIRAJOITUSTEN VAIHTUMINEN (paatelty datasta)")

# Vapaan virran 85. persentiili henkiloautoille paivittain. Rajoituksen
# lasku nakyy portaana tassa luvussa.
p85_pv <- tunti_talvi |>
  filter(!is.na(p85_vapaa), n_vapaa >= 20) |>
  group_by(lam_id, pvm) |>
  summarise(p85 = weighted.mean(p85_vapaa, n_vapaa), .groups = "drop") |>
  mutate(vuosi = year(pvm))

askel <- p85_pv |>
  mutate(jakso = case_when(
    pvm >= as.Date(paste0(vuosi, "-10-01")) &
      pvm <= as.Date(paste0(vuosi, "-10-25")) ~ "ennen",
    pvm >= as.Date(paste0(vuosi, "-11-05")) &
      pvm <= as.Date(paste0(vuosi, "-11-30")) ~ "jalkeen",
    TRUE ~ NA_character_)) |>
  filter(!is.na(jakso)) |>
  group_by(lam_id, vuosi, jakso) |>
  summarise(p85 = mean(p85), .groups = "drop") |>
  pivot_wider(names_from = jakso, values_from = p85) |>
  mutate(pudotus = round(ennen - jalkeen, 1)) |>
  pivot_wider(names_from = vuosi, values_from = c(ennen, jalkeen, pudotus))

kontek <- qd_read(file.path(DATA_DIR, "piste_konteksti.qs2"))

print(as.data.frame(
  askel |>
    left_join(kontek |> select(lam_id, nimi, raja_kesa = osm_maxspeed),
              by = "lam_id") |>
    select(lam_id, nimi, raja_kesa, starts_with("pudotus"),
           starts_with("jalkeen")) |>
    arrange(desc(pudotus_2026))))

cat("\nYli 5 km/h pudotus 85. persentiilissa = rajoitus on todennakoisesti\n")
cat("vaihtunut. Nama pisteet eivat kelpaa ylitysosuuden vertailuun\n")
cat("kesarajalla laskettuna.\n")

viiva("3. SAA MARRASKUUSSA")

print(as.data.frame(
  kalenteri_talvi |>
    filter(month(pvm) == 11) |>
    group_by(vuosi) |>
    summarise(ka_lampo = round(mean(lampotila_c, na.rm = TRUE), 1),
              sadepaivia = sum(sade_mm > 1, na.rm = TRUE),
              ka_lumi = if ("lumi_cm" %in% names(kalenteri_talvi))
                round(mean(lumi_cm, na.rm = TRUE), 1) else NA_real_,
              .groups = "drop")))

viiva("VALMIS")
cat("Liita jaksot 1, 2 ja 3. Jakso 2 ratkaisee, mitka verrokit kelpaavat.\n")
