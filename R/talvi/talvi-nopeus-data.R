# R/talvi/talvi-nopeus-data.R
# Talvi-sarjan osa 7 (hitaampi talvi: talvinopeusrajoitukset ja työmatkat): datan keruu.
#
# Vaiheet (TALVI_RUN, oletus kaikki):
#   asemat  Digitrafficin LAM-asemat (liikenteen automaattiset mittauspisteet),
#           maakunta sijainnin perusteella, otos valta- ja kantateiltä
#           -> data/talvi/lam_asemat.qs2
#   lam     LAM-raakadata (jokainen ohittanut ajoneuvo) otospäiviltä. Jokainen
#           päivätiedosto tiivistetään heti tunneittain ja raakatiedosto
#           poistetaan. Välimuisti data/talvi/raw/lam_cache/, joten keskeytynyt
#           ajo jatkuu siitä mihin jäi. -> data/talvi/lam_tunti.qs2
#   saa_pv  maakuntien päiväsää 10/2021 alkaen (lumisade, nollakeli, kova
#           pakkanen, vesisade, lumipeite) -> data/talvi/saa_pv.qs2
#   tiet    Tilastokeskuksen tietilasto ja onnettomuudet nopeusrajoituksittain
#           (selaimella ladatut CSV:t) -> data/talvi/tiet_nopeus.qs2,
#           data/talvi/tiet_maakunta.qs2, data/talvi/ton_nopeus.qs2
#
# Käyttö:  Rscript R/talvi/talvi-nopeus-data.R
#          TALVI_RUN=lam Rscript R/talvi/talvi-nopeus-data.R
#          LAM_PER_MK=3 LAM_VUODET=2022:2026 TALVI_RUN=asemat,lam Rscript R/talvi/talvi-nopeus-data.R
#
# Päivitä ensin säädata nykyhetkeen:  TALVI_RUN=fmi Rscript R/talvi/talvi-data-prep.R
#
# --- LAM-raakadata (Fintraffic / Digitraffic, CC BY 4.0)
# https://tie.digitraffic.fi/api/tms/v1/history/raw/lamraw_[lam_id]_[yy]_[päivänumero].csv
# Puolipiste-erotin, ei otsikkoriviä, Suomen paikallista aikaa. Sarakkeet:
# asema, vuosi, päivänumero, tunti, minuutti, sekunti, sadasosa, pituus, kaista,
# suunta, ajoneuvoluokka, nopeus, viallinen (0/1), kokonaisaika, aikaväli, jonon alku.
# Ajoneuvoluokat: 1 HA-PA (henkilö- tai pakettiauto), 2 KAIP (kuorma-auto ilman
# perävaunua), 3 linja-auto, 4 KAPP (puoliperävaunu), 5 KATP (täysperävaunu),
# 6 HA+PK, 7 HA+AV, 8 moottoripyörä, 9 HCT.
#
# --- Selaimella ladattavat taulut (pxdata.stat.fi > StatFin), CSV:nä kansioon data/talvi/raw/
#
# 1) tiet_12k1.csv  "12k1 -- Maanteillä olevat nopeusrajoitukset ja liikennesuorite"
#    Tiedot: kaikki. Alue: Manner-Suomi yhteensä. Nopeusrajoitus: kaikki. Vuosi: kaikki.
#
# 2) tiet_12jz.csv  "12jz -- Maanteiden pituus ja liikennesuorite kunnittain"
#    Tiedot: liikennesuorite. Alue: kaikki. Vuosi: kaikki.
#
# 3) ton_111f_nopeus.csv  "111f -- Tieliikenneonnettomuudet ja niiden henkilövahingot
#    tielajin, nopeusrajoituksen, valoisuuden, kelin ja viikonpäivän mukaan"
#    Tiedot: henkilövahinkoon johtaneita ja kuolemaan johtaneita onnettomuuksia.
#    Tielaji: kaikki. Nopeusrajoitus: kaikki. Valoisuus, keli, viikonpäivä: yhteensä.
#    Vuosi: kaikki.
# ------------------------------------------------------------------------------

source(here::here("R", "talvi", "talvi-helpers.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(curl)
  library(sf)
  library(giscoR)
})
select <- dplyr::select
filter <- dplyr::filter

vaiheet <- trimws(strsplit(Sys.getenv("TALVI_RUN", "asemat,lam,saa_pv,tiet"), ",")[[1]])
stopifnot(length(vaiheet) > 0, all(vaiheet %in% c("asemat", "lam", "saa_pv", "tiet")))
options(width = 200)

LAM_PER_MK  <- as.integer(Sys.getenv("LAM_PER_MK", "2"))
LAM_VUODET  <- eval(parse(text = Sys.getenv("LAM_VUODET", "2022:2026")))
LAM_ERA     <- as.integer(Sys.getenv("LAM_ERA", "150"))       # tiedostoa kerralla
LAM_MAX     <- as.integer(Sys.getenv("LAM_MAX", "0"))         # 0 = ei rajaa (koeajoon esim. 50)
LAM_403_PUUTTUU <- Sys.getenv("LAM_403_PUUTTUU", "0") == "1"   # 1 = 403 tulkitaan puuttuvaksi tiedostoksi
LAM_USER    <- "kristianvepsalainen.com/talvi-sarja"
LAM_URL     <- "https://tie.digitraffic.fi/api/tms/v1/history/raw/lamraw_%d_%02d_%d.csv"
LAM_CACHE   <- file.path(TALVI_RAW, "lam_cache")
stopifnot(LAM_PER_MK >= 1, all(LAM_VUODET >= 2021), LAM_ERA >= 10)
GISCO_CACHE <- file.path(TALVI_RAW, "gisco")
dir.create(LAM_CACHE, recursive = TRUE, showWarnings = FALSE)
dir.create(GISCO_CACHE, recursive = TRUE, showWarnings = FALSE)
set.seed(2026)

vaesto <- qd_read(file.path(TALVI_DIR, "maakunta_vaesto.qs2"))
stopifnot(nrow(vaesto) == 19L, all(c("alue", "alue_nimi") %in% names(vaesto)))

# ==============================================================================
# Vaihe asemat
# ==============================================================================
if ("asemat" %in% vaiheet) {
  message("== Vaihe asemat ==")
  vast <- curl_fetch_memory("https://tie.digitraffic.fi/api/tms/v1/stations",
                            handle = new_handle(httpheader = c(paste("Digitraffic-User:", LAM_USER)),
                                                accept_encoding = "gzip"))
  stopifnot(vast$status_code == 200)
  js <- fromJSON(rawToChar(vast$content), simplifyVector = TRUE)
  stopifnot(!is.null(js$features), nrow(js$features) > 300)
  pr <- js$features$properties
  xy <- do.call(rbind, lapply(js$features$geometry$coordinates, \(k) k[1:2]))
  as <- tibble(lam_id = as.integer(pr$tmsNumber), nimi = pr$name, tila = pr$collectionStatus,
               lon = xy[, 1], lat = xy[, 2]) |>
    filter(!is.na(lam_id), tila == "GATHERING") |>
    mutate(tie_tyyppi = tolower(sub("^([A-Za-z]+)\\d+.*$", "\\1", nimi)),
           tie_nro = suppressWarnings(as.integer(sub("^[A-Za-z]+(\\d+).*$", "\\1", nimi))),
           tie_tyyppi = if_else(grepl("^[A-Za-z]+\\d+", nimi), tie_tyyppi, NA_character_))
  message("Tiedossa olevat tietyypit nimen alussa:")
  print(count(as, tie_tyyppi, sort = TRUE), n = 20)

  message("Haetaan maakuntarajat (GISCO) ...")
  mk <- gisco_get_nuts(year = "2021", nuts_level = 3, country = "FI", resolution = "01", epsg = "4326",
                       cache_dir = GISCO_CACHE, verbose = TRUE) |>
    st_transform(4326) |> select(alue = NUTS_ID)
  stopifnot(nrow(mk) == 19L)
  message("Yhdistetään asemat maakuntiin ...")
  pist <- st_as_sf(as, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  as$alue <- mk$alue[as.integer(st_nearest_feature(pist, mk))]
  sis <- lengths(st_intersects(pist, mk)) > 0
  message(sprintf("  %d / %d asemaa maakunnan rajojen sisällä", sum(sis), length(sis)))
  as$alue[!sis & as.numeric(st_distance(pist, mk[as.integer(st_nearest_feature(pist, mk)), ], by_element = TRUE)) > 5000] <- NA
  stopifnot(mean(!is.na(as$alue)) > 0.95, all(na.omit(as$alue) %in% vaesto$alue))

  # Otos: valta- ja kantatiet maakunnittain, eri teiltä kun mahdollista
  ehdokkaat <- as |> filter(tie_tyyppi %in% c("vt", "kt"), !is.na(alue))
  stopifnot(nrow(ehdokkaat) > 50)
  otos <- ehdokkaat |>
    group_by(alue) |>
    slice_sample(prop = 1) |>
    mutate(tie_jarj = match(tie_nro, unique(tie_nro)),
           ensimmainen = !duplicated(tie_nro)) |>
    arrange(desc(ensimmainen), tie_jarj, .by_group = TRUE) |>
    slice_head(n = LAM_PER_MK) |>
    ungroup() |>
    select(lam_id)
  as <- as |> mutate(otos = lam_id %in% otos$lam_id)
  print(as |> filter(otos) |> count(alue, name = "asemia") |>
          left_join(vaesto |> select(alue, alue_nimi), by = "alue"), n = 25)
  message(sum(as$otos), " asemaa otoksessa, ", n_distinct(as$alue[as$otos]), " maakuntaa.")
  tallenna_atom(as, file.path(TALVI_DIR, "lam_asemat.qs2"))
}

# ==============================================================================
# Vaihe lam
# ==============================================================================
# Otospäivät: syksyn vaihtoikkuna 5.10.–8.11., kevään vaihtoikkuna 20.3.–15.5.
# ja muuna aikana jokainen keskiviikko (kesän ja sydäntalven vertailutaso).
otospaivat <- function(vuodet) {
  map(vuodet, \(y) {
    kaikki <- seq(as.Date(sprintf("%d-01-01", y)), as.Date(sprintf("%d-12-31", y)), by = "day")
    syksy <- kaikki >= as.Date(sprintf("%d-10-05", y)) & kaikki <= as.Date(sprintf("%d-11-08", y))
    kevat <- kaikki >= as.Date(sprintf("%d-03-20", y)) & kaikki <= as.Date(sprintf("%d-05-15", y))
    keski <- lubridate::wday(kaikki, week_start = 1) == 3L
    kaikki[syksy | kevat | keski]
  }) |> do.call(what = c) |> (\(p) p[p >= as.Date("2021-12-01") & p <= Sys.Date() - 2L])()
}

LAM_SARAKKEET <- c("asema", "vuosi", "pv_nro", "h", "mi", "s", "cs", "pituus", "kaista",
                   "suunta", "luokka", "nopeus", "viallinen")

# Tiivistää yhden asema-päivän raakatiedoston tunneittain ja ajoneuvoryhmittäin.
# Vapaa ajoneuvo: edellinen ajoneuvo samalla kaistalla ohitti vähintään 5 s
# aiemmin, jolloin kuljettaja valitsee nopeutensa itse eikä seuraa edellä ajavaa.
lam_tiivista <- function(polku, lam_id, pvm) {
  d <- tryCatch(fread(polku, sep = ";", header = FALSE, select = 1:13, col.names = LAM_SARAKKEET,
                      colClasses = "numeric", showProgress = FALSE), error = function(e) NULL)
  tyhja <- data.table(lam_id = integer(), pvm = as.Date(character()), tunti = integer(), ryhma = character(),
                      n = integer(), n_vapaa = integer(), v_sum = numeric(), v2_sum = numeric(),
                      vv_sum = numeric(), vv2_sum = numeric(), yli80 = integer(), yli90 = integer(),
                      yli100 = integer(), yli110 = integer(), n_viallinen = integer())
  if (is.null(d) || nrow(d) == 0) return(tyhja)
  n_vial <- sum(d$viallinen != 0, na.rm = TRUE)
  d <- d[viallinen == 0 & nopeus >= 5 & nopeus < 199 & h %between% c(0, 23) & !is.na(kaista)]
  if (nrow(d) == 0) return(tyhja)
  d[, t := h * 3600 + mi * 60 + s + cs / 100]
  setorder(d, kaista, t)
  d[, vali := t - shift(t), by = kaista]
  d[, vapaa := !is.na(vali) & vali >= 5]
  d[, ryhma := fcase(luokka == 1, "kevyt", luokka %in% c(2, 3, 4, 5, 9), "raskas", default = "muu")]
  a <- d[, .(n = .N, n_vapaa = sum(vapaa), v_sum = sum(nopeus), v2_sum = sum(nopeus^2),
             vv_sum = sum(nopeus[vapaa]), vv2_sum = sum(nopeus[vapaa]^2),
             yli80 = sum(nopeus > 80), yli90 = sum(nopeus > 90), yli100 = sum(nopeus > 100),
             yli110 = sum(nopeus > 110)), by = .(tunti = as.integer(h), ryhma)]
  a[, `:=`(lam_id = lam_id, pvm = pvm, n_viallinen = 0L)]
  a[tunti == min(tunti) & ryhma == ryhma[1], n_viallinen := as.integer(n_vial)]
  setcolorder(a, names(tyhja))
  a[]
}

if ("lam" %in% vaiheet) {
  message("== Vaihe lam ==")
  as <- qd_read(file.path(TALVI_DIR, "lam_asemat.qs2"))
  stopifnot(any(as$otos))
  paivat <- otospaivat(LAM_VUODET)
  tyo <- expand_grid(lam_id = as$lam_id[as$otos], pvm = paivat) |>
    mutate(yy = as.integer(format(pvm, "%y")), pv_nro = as.integer(yday(pvm)),
           url = sprintf(LAM_URL, lam_id, yy, pv_nro),
           valimuisti = file.path(LAM_CACHE, sprintf("%d_%s.qs2", lam_id, format(pvm, "%Y%m%d"))))
  tehty <- file.exists(tyo$valimuisti)
  message(sprintf("Asemia %d, päiviä %d, tiedostoja %d, joista valmiina %d.",
                  sum(as$otos), length(paivat), nrow(tyo), sum(tehty)))
  tyo <- tyo[!tehty, ]
  # Koeajossa otos eri asemilta ja eri vuosilta, jotta yksi uusi asema ei näytä koko datan puuttumiselta
  if (LAM_MAX > 0) tyo <- tyo[sort(sample(nrow(tyo), min(LAM_MAX, nrow(tyo)))), ]
  erat <- split(seq_len(nrow(tyo)), ceiling(seq_len(nrow(tyo)) / LAM_ERA))
  tmp <- file.path(tempdir(), "lamraw"); dir.create(tmp, showWarnings = FALSE)
  t0 <- Sys.time(); mt <- 0
  for (e in seq_along(erat)) {
    i <- erat[[e]]
    kohde <- file.path(tmp, basename(tyo$url[i]))
    res <- tryCatch(
      multi_download(tyo$url[i], kohde, progress = FALSE, timeout = 600,
                     httpheader = c(paste("Digitraffic-User:", LAM_USER)), accept_encoding = "gzip"),
      error = function(e) { message("  lataus epäonnistui: ", conditionMessage(e)); NULL })
    if (is.null(res)) next
    for (k in seq_along(i)) {
      j <- i[k]
      if (isTRUE(res$success[k]) && res$status_code[k] == 200) {
        mt <- mt + file.size(kohde[k]) / 1024^2
        a <- lam_tiivista(kohde[k], tyo$lam_id[j], tyo$pvm[j])
        qd_save(as.data.frame(a), tyo$valimuisti[j])
      } else if (isTRUE(res$status_code[k] == 404L) || (LAM_403_PUUTTUU && isTRUE(res$status_code[k] == 403L))) {
        # Tiedostoa ei ole (asema ei mitannut tai ennen raakadatan alkua): tyhjä merkki
        qd_save(as.data.frame(lam_tiivista(NA_character_, tyo$lam_id[j], tyo$pvm[j])), tyo$valimuisti[j])
      }
      unlink(kohde[k])
    }
    tila <- table(paste0("HTTP ", res$status_code, ifelse(res$success %in% TRUE, "", " (epäonnistui)")), useNA = "ifany")
    message("  tilakoodit: ", paste(names(tila), tila, sep = " x", collapse = ", "))
    if (e == 1 && !any(res$status_code == 200, na.rm = TRUE)) {
      message("  Ensimmäisessä erässä ei yhtään onnistunutta latausta. Esimerkkejä:")
      print(head(data.frame(url = res$url, status = res$status_code, success = res$success, error = res$error), 5))
    }
    if (any(res$status_code == 429L, na.rm = TRUE)) { message("  429: palvelin pyytää hidastamaan, tauko 60 s"); Sys.sleep(60) }
    kulunut <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    message(sprintf("  erä %d/%d, ladattu %.0f Mt, %.1f min, arvio jäljellä %.0f min",
                    e, length(erat), mt, kulunut, kulunut / e * (length(erat) - e)))
  }
  # Yhdistetään välimuisti
  tiedostot <- list.files(LAM_CACHE, pattern = "\\.qs2$", full.names = TRUE)
  lam <- rbindlist(lapply(tiedostot, qd_read), use.names = TRUE)
  if (nrow(lam) == 0) stop("Välimuistissa ei ole yhtään havaintoa. Katso tilakoodit yllä.")
  stopifnot( !anyDuplicated(lam[, .(lam_id, pvm, tunti, ryhma)]),
            all(lam$n_vapaa <= lam$n), all(lam$yli110 <= lam$yli80))
  lam <- as_tibble(lam) |> filter(lam_id %in% as$lam_id[as$otos])
  kattavuus <- lam |> distinct(lam_id, pvm) |> count(lam_id, name = "paivia")
  message(sprintf("Asema-päiviä dataa %d / %d (%.0f %%). Ajoneuvoja %.1f milj.",
                  sum(kattavuus$paivia), sum(as$otos) * length(paivat),
                  100 * sum(kattavuus$paivia) / (sum(as$otos) * length(paivat)), sum(lam$n) / 1e6))
  print(lam |> mutate(vuosi = year(pvm)) |> group_by(vuosi, ryhma) |>
          summarise(ajoneuvoja = sum(n), keskinopeus = round(sum(v_sum) / sum(n), 1), .groups = "drop"))
  tallenna_atom(lam, file.path(TALVI_DIR, "lam_tunti.qs2"))
}

# ==============================================================================
# Vaihe saa_pv
# ==============================================================================
if ("saa_pv" %in% vaiheet) {
  message("== Vaihe saa_pv ==")
  pv <- lue_paiva("fmi") |>
    filter(pvm >= as.Date("2021-10-01")) |>
    arrange(asema_id, pvm)
  stopifnot(all(c("alue", "asema_id", "pvm", "tmin", "tmax", "lumi_cm", "rr") %in% names(pv)), nrow(pv) > 0)
  saa <- pv |>
    group_by(asema_id) |>
    mutate(lumi_lisays = if_else(pvm - lag(pvm) == 1, lumi_cm - lag(lumi_cm), NA_real_)) |>
    ungroup() |>
    mutate(uusilumi = lumi_lisays >= 3,
           nollakeli = tmin < 0 & tmax > 0,
           kova_pakkanen = tmin <= -20,
           vesisade = rr >= 1 & tmax > 0,
           lumipeite = lumi_cm >= 1) |>
    group_by(alue, pvm) |>
    summarise(n_asemia = n_distinct(asema_id),
              across(c(uusilumi, nollakeli, kova_pakkanen, vesisade, lumipeite), \(x) mean(x, na.rm = TRUE)),
              tmin = mean(tmin, na.rm = TRUE), tmax = mean(tmax, na.rm = TRUE),
              lumi_cm = mean(lumi_cm, na.rm = TRUE), .groups = "drop") |>
    mutate(across(where(\(x) is.double(x) && !inherits(x, "Date")), \(x) if_else(is.nan(x), NA_real_, x)))
  stopifnot(!anyDuplicated(saa[c("alue", "pvm")]), n_distinct(saa$alue) >= 18)
  message(sprintf("Päiväsää %s–%s, maakuntia %d. Viimeinen päivä, jolta kaikilla maakunnilla on lämpötila: %s",
                  min(saa$pvm), max(saa$pvm), n_distinct(saa$alue),
                  saa |> filter(!is.na(tmin)) |> count(pvm) |> filter(n >= 18) |> pull(pvm) |> max()))
  tallenna_atom(saa, file.path(TALVI_DIR, "saa_pv.qs2"))
}

# ==============================================================================
# Vaihe tiet
# ==============================================================================
nopeusluokka <- function(x) {
  x <- tolower(trimws(x))
  case_when(grepl("yhteens|total|kaikki", x) ~ "yhteensä",
            grepl("tuntemat|unknown", x) ~ "tuntematon",
            # "-40 km/h" = enintään 40; välit "80-90 km/h" ja "100-110 km/h" alarajan mukaan (80, 100)
            grepl("^-\\d+", x) ~ sub("^(-\\d+).*$", "\\1", x),
            TRUE ~ sub("^(\\d+).*$", "\\1", x))
}

if ("tiet" %in% vaiheet) {
  message("== Vaihe tiet ==")
  # --- 12k1: suorite nopeusrajoituksittain (Manner-Suomi)
  p <- file.path(TALVI_RAW, "tiet_12k1.csv")
  if (!file.exists(p)) stop("Puuttuu ", p, ". Ks. latausohje skriptin alusta.")
  d <- px_lue(p)
  message("12k1 sarakkeet: ", paste(names(d), collapse = " | "))
  raj_s <- names(d)[grepl("nopeus", names(d), ignore.case = TRUE)][1]
  alue_s <- names(d)[grepl("^alue|ely", names(d), ignore.case = TRUE)][1]
  tieto_s <- names(d)[grepl("^tiedot$", names(d), ignore.case = TRUE)][1]
  if (is.na(raj_s)) stop("12k1: nopeusrajoitussaraketta ei löydy.")
  message("12k1 nopeusrajoitusluokat: ", paste(unique(d[[raj_s]]), collapse = " | "))
  if (n_distinct(d[[raj_s]]) < 3) stop("12k1: ladatussa taulussa on vain ", n_distinct(d[[raj_s]]),
                                       " nopeusrajoitusluokka. Lataa uudelleen niin, että Nopeusrajoitus-kohdasta on valittu kaikki luokat.")
  d$tieto_txt <- if (!is.na(tieto_s)) d[[tieto_s]] else d$tieto
  if (!is.na(alue_s)) {
    print(unique(d[[alue_s]]))
    d <- d[grepl("manner|koko|yhteens", d[[alue_s]], ignore.case = TRUE), ]
  }
  tn <- d |>
    transmute(vuosi = as.integer(substr(aika, 1, 4)), raja = nopeusluokka(.data[[raj_s]]),
              mittari = case_when(grepl("suorite", tieto_txt, ignore.case = TRUE) ~ "suorite_milj_km",
                                  grepl("pituus|km$|kilomet", tieto_txt, ignore.case = TRUE) ~ "pituus_km",
                                  grepl("vuorokausi|kvl", tieto_txt, ignore.case = TRUE) ~ "kvl",
                                  TRUE ~ NA_character_),
              arvo) |>
    filter(!is.na(mittari), !is.na(arvo))
  print(count(tn, raja, mittari) |> pivot_wider(names_from = mittari, values_from = n))
  stopifnot(all(c("80", "100", "120") %in% tn$raja), "suorite_milj_km" %in% tn$mittari,
            !anyDuplicated(tn[c("vuosi", "raja", "mittari")]))
  print(tn |> filter(mittari == "suorite_milj_km", vuosi == max(vuosi)) |> arrange(raja))
  tallenna_atom(tn, file.path(TALVI_DIR, "tiet_nopeus.qs2"))

  # --- 12jz: suorite kunnittain -> maakunnittain
  p <- file.path(TALVI_RAW, "tiet_12jz.csv")
  if (!file.exists(p)) stop("Puuttuu ", p, ". Ks. latausohje skriptin alusta.")
  d <- px_lue(p)
  message("12jz sarakkeet: ", paste(names(d), collapse = " | "))
  alue_s <- names(d)[grepl("^(alue|kunta)", names(d), ignore.case = TRUE)][1]
  tieto_s <- names(d)[grepl("^tiedot$", names(d), ignore.case = TRUE)][1]
  d$tieto_txt <- if (!is.na(tieto_s)) d[[tieto_s]] else d$tieto
  d <- d[grepl("suorite", d$tieto_txt, ignore.case = TRUE), ]
  stopifnot(!is.na(alue_s), nrow(d) > 0)
  # Muut ulottuvuudet (esim. Tieluokka, Päällyste): vain yhteensä-rivit, jos sellaiset on ladattu
  for (m in setdiff(names(d)[sapply(d, is.character)], c(alue_s, tieto_s, "tieto", "tieto_txt", "aika"))) {
    yht <- grepl("yhteens|kaikki|total", d[[m]], ignore.case = TRUE)
    if (any(yht)) d <- d[yht, ] else if (n_distinct(d[[m]]) > 1)
      stop("12jz: sarakkeesta ", m, " puuttuu yhteensä-rivi, joten luokkia ei voi summata turvallisesti.")
  }
  a <- trimws(d[[alue_s]])
  koodi <- sub("^(MK|KU)?(\\d+)\\s.*$", "\\1\\2", a)
  if (any(grepl("^MK\\d+", a))) {
    nimi <- trimws(sub("^MK\\d+\\s+", "", a))
    nimet <- vaesto |> transmute(alue, nimi = case_when(alue == "FI1B1" ~ "Uusimaa", alue == "FI200" ~ "Ahvenanmaa", TRUE ~ alue_nimi))
    d$alue <- ifelse(grepl("^MK\\d+", a), nimet$alue[match(nimi, nimet$nimi)], NA_character_)
    message("12jz: maakuntarivit löytyivät suoraan.")
  } else {
    # Kunnat maakuntiin kuntarajojen (Eurostat LAU) ja maakuntarajojen avulla
    lau <- gisco_get_lau(year = "2021", country = "FI", cache_dir = GISCO_CACHE)
    mk <- gisco_get_nuts(year = "2021", nuts_level = 3, country = "FI", resolution = "01", epsg = "4326",
                         cache_dir = GISCO_CACHE) |> select(alue = NUTS_ID)
    kp <- suppressWarnings(st_point_on_surface(st_transform(lau, 3067)))
    lau$alue <- mk$alue[as.integer(st_nearest_feature(kp, st_transform(mk, 3067)))]
    kartta <- st_drop_geometry(lau) |> transmute(kunta_nro = sprintf("%03d", as.integer(LAU_ID)), kunta = LAU_NAME, alue)
    nro <- ifelse(grepl("^(KU)?\\d{3}\\b", a), sprintf("%03d", as.integer(sub("^(KU)?(\\d{3}).*$", "\\2", a))), NA)
    nim <- trimws(sub("^(KU)?\\d{3}\\s+", "", a))
    d$alue <- coalesce(kartta$alue[match(nro, kartta$kunta_nro)], kartta$alue[match(nim, kartta$kunta)])
    puuttuu <- unique(a[is.na(d$alue) & !grepl("koko|manner|yhteens|ahvenanmaa", a, ignore.case = TRUE)])
    if (length(puuttuu)) message("12jz: kuntia ilman maakuntaa: ", paste(head(puuttuu, 20), collapse = ", "))
    stopifnot(length(puuttuu) <= 5)
  }
  tmk <- d |> filter(!is.na(alue), !is.na(arvo)) |>
    group_by(alue, vuosi = as.integer(substr(aika, 1, 4))) |>
    summarise(suorite_milj_km = sum(arvo), .groups = "drop")
  stopifnot(n_distinct(tmk$alue) >= 18, !anyDuplicated(tmk[c("alue", "vuosi")]))
  print(tmk |> filter(vuosi == max(vuosi)) |> left_join(vaesto |> select(alue, alue_nimi), by = "alue") |> arrange(desc(suorite_milj_km)), n = 20)
  tallenna_atom(tmk, file.path(TALVI_DIR, "tiet_maakunta.qs2"))

  # --- 111f: onnettomuudet nopeusrajoituksittain ja tielajeittain
  p <- file.path(TALVI_RAW, "ton_111f_nopeus.csv")
  if (!file.exists(p)) stop("Puuttuu ", p, ". Ks. latausohje skriptin alusta.")
  d <- px_lue(p)
  message("111f sarakkeet: ", paste(names(d), collapse = " | "))
  raj_s <- names(d)[grepl("nopeus", names(d), ignore.case = TRUE)][1]
  tiel_s <- names(d)[grepl("^tielaji", names(d), ignore.case = TRUE)][1]
  tieto_s <- names(d)[grepl("^tiedot$", names(d), ignore.case = TRUE)][1]
  muut <- setdiff(names(d)[sapply(d, is.character)], c(raj_s, tiel_s, tieto_s, "tieto", "aika"))
  for (m in muut) {
    yht <- grepl("yhteens|kaikki|total", d[[m]], ignore.case = TRUE)
    if (any(yht)) d <- d[yht, ] else stop("111f: sarakkeesta ", m, " puuttuu yhteensä-rivi.")
  }
  stopifnot(!is.na(raj_s), !is.na(tiel_s))
  message("111f nopeusrajoitusluokat: ", paste(unique(d[[raj_s]]), collapse = " | "))
  if (n_distinct(d[[raj_s]]) < 3) stop("111f: ladatussa taulussa on vain ", n_distinct(d[[raj_s]]),
                                       " nopeusrajoitusluokka. Lataa uudelleen niin, että Nopeusrajoitus-kohdasta on valittu kaikki luokat.")
  d$tieto_txt <- if (!is.na(tieto_s)) d[[tieto_s]] else d$tieto
  print(unique(d[[tiel_s]])); print(unique(d$tieto_txt))
  tonn <- d |>
    transmute(vuosi = as.integer(substr(aika, 1, 4)), raja = nopeusluokka(.data[[raj_s]]),
              tielaji = case_when(grepl("yhteens|kaikki", .data[[tiel_s]], ignore.case = TRUE) ~ "yhteensä",
                                  grepl("maantie|yleinen tie", .data[[tiel_s]], ignore.case = TRUE) ~ "maantie",
                                  grepl("katu", .data[[tiel_s]], ignore.case = TRUE) ~ "katu",
                                  TRUE ~ "muu"),
              mittari = case_when(grepl("^kuolemaan", tieto_txt, ignore.case = TRUE) ~ "kuolema_onn",
                                  grepl("henkilövahinko", tieto_txt, ignore.case = TRUE) ~ "hvo",
                                  TRUE ~ NA_character_),
              arvo) |>
    filter(!is.na(mittari), !is.na(arvo), tielaji %in% c("yhteensä", "maantie")) |>
    group_by(vuosi, raja, tielaji, mittari) |> summarise(arvo = sum(arvo), .groups = "drop")
  if (!"maantie" %in% tonn$tielaji)
    message("111f: tielajia 'maantie' ei ladattu, käytetään kaikkia teitä. Rajoitusluokilla 80–120 km/h ",
            "lähes kaikki onnettomuudet sattuvat maanteillä, joten ero on pieni.")
  stopifnot(all(c("hvo", "kuolema_onn") %in% tonn$mittari), all(c("80", "100", "120") %in% tonn$raja))
  tl <- if ("maantie" %in% tonn$tielaji) "maantie" else "yhteensä"
  print(tonn |> filter(tielaji == tl, vuosi == max(vuosi)) |>
          pivot_wider(names_from = mittari, values_from = arvo))
  tallenna_atom(tonn, file.path(TALVI_DIR, "ton_nopeus.qs2"))
}

message("Valmis.")
