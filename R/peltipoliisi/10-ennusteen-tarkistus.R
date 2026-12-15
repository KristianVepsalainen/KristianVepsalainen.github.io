# =============================================================================
# 10-ennusteen-tarkistus.R
#
# Tarkistaa sarjan ensimmaisessa osassa kirjatut viisi ennustetta.
#
# PERIAATE
#
# Menetelmaa ei muuteta. Mittari, rajaukset ja poissulkusaanto ovat samat
# kuin ennustetta kirjattaessa. Jos menetelmaa viritetaan nyt, kun data on
# nahty, ennakkorekisterointi menettaa koko arvonsa.
#
# Poissulkusaanto sovelletaan UUDELLEEN syksyn jaksolle. Saanto on sama
# (yli 8 % muutos liikennemaarassa = tien fyysinen tilanne on muuttunut),
# mutta lista ei voi olla sama, koska se johdettiin eri jaksolta.
#
# KAKSI UUTTA HAVAINTOA, JOTKA KASITELLAAN AVOIMESTI
#
# 1. Piste 164 (vt3 Kivihaka): liikennemaara vakaa, mutta vapaan virran
#    85. persentiili putosi 80.9:sta 71.7:aan vuodessa. Rajoitus on
#    muuttunut. Tulos raportoidaan seka sen kanssa etta ilman.
#
# 2. Talvinopeusrajoitukset tulivat voimaan 28.-30.10.2026. Vaikutus
#    tarkistetaan datasta pisteittain, ei oleteta.
#
# Ajoaika pari minuuttia. Ei verkkoyhteytta.
# =============================================================================

library(here)
library(tidyverse)
library(qs2)
library(lubridate)
library(sf)

select <- dplyr::select
filter <- dplyr::filter

DATA_DIR <- here("data", "peltipoliisi")

viiva <- function(x) cat("\n", strrep("=", 70), "\n", x, "\n",
                         strrep("=", 70), "\n", sep = "")

# --- Jaksot ------------------------------------------------------------------
# Perustaso: heina-elokuu ennen valvonnan alkua (sama kuin osassa 1).
# Syyskuu: valvonnan jalkeinen jakso osassa 1.
# Marraskuu: ISO-viikot 45-48 ovat kokonaan marraskuussa molempina vuosina.

VK_PERUS   <- 28:33
VK_SYYSKUU <- 36:39
VK_MARRAS  <- 45:48

# --- Aineistot ---------------------------------------------------------------

lataa <- function(nimi) {
  p <- file.path(DATA_DIR, nimi)
  if (!file.exists(p)) stop(nimi, " puuttuu kansiosta ", DATA_DIR)
  qd_read(p)
}

hist_kesa  <- lataa("lam_hist_pv.qs2")
hist_talvi <- lataa("lam_hist_pv_talvi.qs2")
h_kesa     <- lataa("lam_hist_h.qs2")
h_talvi    <- lataa("lam_hist_h_talvi.qs2")
tunti_talvi <- lataa("lam_tunti_talvi.qs2")
kal_kesa   <- lataa("kalenteri.qs2")
kal_talvi  <- lataa("kalenteri_talvi.qs2")
kontek     <- lataa("piste_konteksti.qs2")
asemat     <- qs_read(file.path(DATA_DIR, "lam_asemat.qs2"))

# TARKISTUS: jaksot eivat saa mennä paallekkain.
# HUOM: globaali max/min ei kelpaa, koska kahden vuoden paivamaarat
# lomittuvat (kesataulun max on 25.9.2026, talvitaulun min 26.9.2025).
# Oikea testi on, ettei yksikaan paiva esiinny molemmissa tauluissa.
paallekkaiset <- intersect(unique(hist_kesa$pvm), unique(hist_talvi$pvm))
if (length(paallekkaiset) > 0) {
  print(sort(as.Date(paallekkaiset)))
  stop(length(paallekkaiset), " paivaa esiintyy molemmissa aineistoissa.")
}

# Jaksojen rajat vuosittain, jotta ne nakyvat tulosteessa.
cat("Aineistojen kattavuus vuosittain:\n")
print(as.data.frame(
  bind_rows(hist_kesa |> mutate(taulu = "kesa"),
            hist_talvi |> mutate(taulu = "talvi")) |>
    mutate(vuosi = year(pvm)) |>
    group_by(taulu, vuosi) |>
    summarise(alku = min(pvm), loppu = max(pvm),
              paivia = n_distinct(pvm), .groups = "drop")))

hist_pv <- bind_rows(hist_kesa, hist_talvi)
hist_h  <- bind_rows(h_kesa, h_talvi)

kalenteri <- bind_rows(
  kal_kesa  |> select(pvm, arkipaiva, arkipyha),
  kal_talvi |> select(pvm, arkipaiva, arkipyha)) |>
  distinct(pvm, .keep_all = TRUE)

rajoitus <- kontek |>
  mutate(raja = as.integer(osm_maxspeed)) |> select(lam_id, raja)
stopifnot(!any(is.na(rajoitus$raja)))

kehaI <- asemat |> st_drop_geometry() |>
  filter(tienumero_lopullinen == 101) |> pull(lam_id)

arkipv <- kalenteri |> filter(arkipaiva, !arkipyha) |> pull(pvm)

# Sama analyysijoukko kuin osassa 1: henkiloautot, vapaa virta, arkipaivat.
pohja <- hist_pv |>
  filter(lk_ryhma == 1L, vapaa == 1L, pvm %in% arkipv) |>
  left_join(rajoitus, by = "lam_id")

# --- Apufunktiot (samat kuin osassa 1) ---------------------------------------

wq <- function(nopeus, paino, q) {
  o <- order(nopeus); v <- nopeus[o]; w <- as.numeric(paino)[o]
  v[which(cumsum(w) / sum(w) >= q)[1]]
}

tunnusluvut <- function(d, ...) {
  d |>
    group_by(...) |>
    summarise(
      havainnot = sum(as.numeric(n)),
      ka   = sum(as.numeric(n) * nopeus) / sum(as.numeric(n)),
      p85  = wq(nopeus, n, 0.85),
      yli6 = 100 * sum(as.numeric(n)[nopeus >= raja + 6]) / sum(as.numeric(n)),
      .groups = "drop")
}

# --- Poissulkusaanto uudelleen syksyn jaksolle -------------------------------

viiva("0. POISSULKU: SAMA SAANTO, UUSI JAKSO")

# Loka- ja marraskuu molemmilta vuosilta. Naita kuukausia on vain
# syysaineistossa, joten rajaus riittaa sellaisenaan.
syksy <- hist_pv |>
  filter(pvm %in% arkipv, month(pvm) %in% c(10, 11)) |>
  mutate(vuosi = year(pvm)) |>
  group_by(lam_id, vuosi) |>
  summarise(paivia = n_distinct(pvm),
            ajon_pv = sum(as.numeric(n)) / n_distinct(pvm), .groups = "drop") |>
  pivot_wider(names_from = vuosi, values_from = c(paivia, ajon_pv))

syksy <- syksy |>
  mutate(muutos_pros = 100 * (ajon_pv_2026 / ajon_pv_2025 - 1),
         kelpaa = !is.na(muutos_pros) & abs(muutos_pros) <= 8 &
           paivia_2025 >= 30 & paivia_2026 >= 30) |>
  left_join(kontek |> select(lam_id, nimi), by = "lam_id") |>
  mutate(ryhma = if_else(lam_id %in% kehaI, "Kehä I", "Verrokki"))

print(as.data.frame(
  syksy |> arrange(desc(kelpaa), abs(muutos_pros)) |>
    transmute(lam_id, nimi, ryhma,
              pv25 = paivia_2025, pv26 = paivia_2026,
              ajon25 = round(ajon_pv_2025), ajon26 = round(ajon_pv_2026),
              muutos = round(muutos_pros, 1), kelpaa)))

vakaat <- syksy |> filter(kelpaa) |> pull(lam_id)

# --- Rajoitusmuutoksen tunnistus p85:sta -------------------------------------

viiva("0b. RAJOITUSMUUTOKSEN TUNNISTUS")

# Vapaan virran 85. persentiili marraskuussa, molemmat vuodet. Iso
# vuosimuutos tarkoittaa, etta rajoitus on vaihtunut eika kayttaytyminen.
p85_marras <- pohja |>
  filter(lam_id %in% vakaat, isoweek(pvm) %in% VK_MARRAS) |>
  mutate(vuosi = year(pvm)) |>
  tunnusluvut(lam_id, vuosi) |>
  select(lam_id, vuosi, p85) |>
  pivot_wider(names_from = vuosi, values_from = p85, names_prefix = "p85_") |>
  mutate(muutos = p85_2026 - p85_2025) |>
  left_join(kontek |> select(lam_id, nimi, raja = osm_maxspeed), by = "lam_id") |>
  mutate(ryhma = if_else(lam_id %in% kehaI, "Kehä I", "Verrokki")) |>
  arrange(muutos)

print(as.data.frame(p85_marras))

RAJA_EPAILY <- 5
epailyttavat <- p85_marras |> filter(abs(muutos) >= RAJA_EPAILY) |> pull(lam_id)

cat("\nYli", RAJA_EPAILY, "km/h vuosimuutos 85. persentiilissa:",
    if (length(epailyttavat)) paste(epailyttavat, collapse = ", ") else "ei yhtaan", "\n")
cat("Nama ovat todennakoisesti rajoitusmuutoksia, eivat kayttaytymista.\n")

# --- Vuosierotus viikoittain -------------------------------------------------

vk_piste <- pohja |>
  filter(lam_id %in% vakaat) |>
  mutate(vuosi = year(pvm), vk = isoweek(pvm)) |>
  tunnusluvut(lam_id, vuosi, vk)

yoy <- vk_piste |>
  filter(havainnot > 2000) |>
  select(lam_id, vuosi, vk, ka, yli6) |>
  pivot_wider(names_from = vuosi, values_from = c(ka, yli6)) |>
  filter(!is.na(ka_2025), !is.na(ka_2026)) |>
  mutate(d_ka = ka_2026 - ka_2025,
         d_yli6 = yli6_2026 - yli6_2025,
         ryhma = if_else(lam_id %in% kehaI, "Kehä I", "Verrokki"))

# Vaikutus = jakson vuosierotus miinus perustason vuosierotus.
vaikutus <- function(yoy, vk_jakso) {
  yoy |>
    mutate(j = case_when(vk %in% VK_PERUS ~ "perus",
                         vk %in% vk_jakso ~ "jakso",
                         TRUE ~ NA_character_)) |>
    filter(!is.na(j)) |>
    group_by(lam_id, ryhma, j) |>
    summarise(m_yli6 = mean(d_yli6), m_ka = mean(d_ka), .groups = "drop") |>
    pivot_wider(names_from = j, values_from = c(m_yli6, m_ka)) |>
    filter(!is.na(m_yli6_perus), !is.na(m_yli6_jakso)) |>
    mutate(vaik_yli6 = m_yli6_jakso - m_yli6_perus,
           vaik_ka = m_ka_jakso - m_ka_perus)
}

did <- function(v, poisluettu = integer(0)) {
  vv <- v |> filter(!lam_id %in% poisluettu)
  a <- vv |> filter(ryhma == "Kehä I")
  b <- vv |> filter(ryhma == "Verrokki")
  stopifnot(nrow(a) > 0, nrow(b) > 0)
  tibble(
    pisteita_keha = nrow(a), pisteita_verrokki = nrow(b),
    keha_yli6 = mean(a$vaik_yli6), verrokki_yli6 = mean(b$vaik_yli6),
    did_yli6 = mean(a$vaik_yli6) - mean(b$vaik_yli6),
    keha_ka = mean(a$vaik_ka), verrokki_ka = mean(b$vaik_ka),
    did_ka = mean(a$vaik_ka) - mean(b$vaik_ka))
}

v_syys   <- vaikutus(yoy, VK_SYYSKUU)
v_marras <- vaikutus(yoy, VK_MARRAS)

# --- ENNUSTE 1 ---------------------------------------------------------------

viiva("ENNUSTE 1: Keha I:n ylitysosuus marraskuussa 2026 alempi kuin 2025")
cat("Luottamus kirjattaessa: 85 %\n\n")

e1 <- pohja |>
  filter(lam_id %in% intersect(vakaat, kehaI), isoweek(pvm) %in% VK_MARRAS) |>
  mutate(vuosi = year(pvm)) |>
  tunnusluvut(lam_id, vuosi) |>
  select(lam_id, vuosi, yli6) |>
  pivot_wider(names_from = vuosi, values_from = yli6, names_prefix = "yli6_") |>
  mutate(muutos = yli6_2026 - yli6_2025) |>
  left_join(kontek |> select(lam_id, nimi), by = "lam_id")

print(as.data.frame(e1 |> mutate(across(where(is.numeric), \(x) round(x, 2)))))

t1 <- wilcox.test(e1$yli6_2026, e1$yli6_2025, paired = TRUE, exact = FALSE)

cat(sprintf("\nKeskiarvo 2025: %.2f %%  2026: %.2f %%  muutos: %+.2f pp\n",
            mean(e1$yli6_2025), mean(e1$yli6_2026), mean(e1$muutos)))
cat(sprintf("Pisteita joilla laski: %d / %d\n", sum(e1$muutos < 0), nrow(e1)))
cat(sprintf("Wilcoxon parittainen: p = %.4f\n", t1$p.value))
cat("TOTEUTUIKO:", if (mean(e1$muutos) < 0) "KYLLA" else "EI", "\n")

# --- ENNUSTE 2 ---------------------------------------------------------------

viiva("ENNUSTE 2: Erotusten erotus marraskuussa edelleen negatiivinen")
cat("Luottamus kirjattaessa: 80 %\n\n")

d_marras_kaikki <- did(v_marras)
d_marras_ilman  <- did(v_marras, epailyttavat)

cat("Kaikki vakaat pisteet:\n")
print(as.data.frame(d_marras_kaikki |>
                      mutate(across(where(is.numeric), \(x) round(x, 2)))))

cat("\nIlman rajoitusmuutospisteita:\n")
print(as.data.frame(d_marras_ilman |>
                      mutate(across(where(is.numeric), \(x) round(x, 2)))))

# Nimet eivat ole k ja t, koska ne varjostaisivat R:n omia funktioita.
marras_keha <- v_marras |>
  filter(ryhma == "Kehä I", !lam_id %in% epailyttavat)
marras_verr <- v_marras |>
  filter(ryhma == "Verrokki", !lam_id %in% epailyttavat)
t2 <- wilcox.test(marras_keha$vaik_yli6, marras_verr$vaik_yli6, exact = FALSE)

cat(sprintf("\nWilcoxon ryhmien valilla: W = %.0f, p = %.3f\n",
            t2$statistic, t2$p.value))
cat("TOTEUTUIKO:", if (d_marras_ilman$did_yli6 < 0) "KYLLA" else "EI", "\n")

# --- ENNUSTE 3 ---------------------------------------------------------------

viiva("ENNUSTE 3: Vaikutus pienempi marraskuussa kuin syyskuussa")
cat("Luottamus kirjattaessa: 60 %\n\n")

d_syys_ilman <- did(v_syys, epailyttavat)

vertailu <- bind_rows(
  d_syys_ilman   |> mutate(jakso = "Syyskuu (vk 36-39)"),
  d_marras_ilman |> mutate(jakso = "Marraskuu (vk 45-48)")) |>
  select(jakso, pisteita_keha, pisteita_verrokki, keha_yli6, verrokki_yli6,
         did_yli6, did_ka)

print(as.data.frame(vertailu |>
                      mutate(across(where(is.numeric), \(x) round(x, 2)))))

pienempi <- abs(d_marras_ilman$did_yli6) < abs(d_syys_ilman$did_yli6)
cat(sprintf("\n|marraskuu| = %.2f, |syyskuu| = %.2f\n",
            abs(d_marras_ilman$did_yli6), abs(d_syys_ilman$did_yli6)))
cat("TOTEUTUIKO:", if (pienempi) "KYLLA" else "EI", "\n")
cat("HUOM: talvirajoitukset ja keli sekoittavat tata vertailua.\n")

# --- ENNUSTE 4 ---------------------------------------------------------------

viiva("ENNUSTE 4: Leppasolmun nopea kaista yli kaksinkertainen muihin")
cat("Luottamus kirjattaessa: 70 %\n\n")

k116 <- pohja |>
  filter(lam_id == 116L) |>
  mutate(vuosi = year(pvm), vk = isoweek(pvm)) |>
  filter(vk %in% c(VK_PERUS, VK_MARRAS)) |>
  mutate(j = if_else(vk %in% VK_PERUS, "perus", "marras")) |>
  tunnusluvut(suunta, kaista, vuosi, j) |>
  select(suunta, kaista, vuosi, j, ka, yli6) |>
  pivot_wider(names_from = c(vuosi, j), values_from = c(ka, yli6)) |>
  filter(!is.na(yli6_2025_perus), !is.na(yli6_2025_marras)) |>
  mutate(d26 = yli6_2026_marras - yli6_2026_perus,
         d25 = yli6_2025_marras - yli6_2025_perus,
         did = d26 - d25) |>
  mutate(nopea = ka_2026_perus == max(ka_2026_perus), .by = suunta)

print(as.data.frame(k116 |>
  transmute(suunta, kaista, nopea,
            ka_perus = round(ka_2026_perus, 1),
            d26 = round(d26, 2), d25 = round(d25, 2), did = round(did, 2))))

nopeat <- mean(k116$did[k116$nopea])
hitaat <- mean(k116$did[!k116$nopea])
suhde <- nopeat / hitaat

cat(sprintf("\nNopeat kaistat: %.2f pp | muut: %.2f pp | suhde: %.2f\n",
            nopeat, hitaat, suhde))
cat("TOTEUTUIKO:",
    if (!is.na(suhde) && suhde > 2 && nopeat < 0) "KYLLA" else "EI", "\n")

# --- ENNUSTE 5 ---------------------------------------------------------------

viiva("ENNUSTE 5: Vahintaan yksi Keha I:n piste on tietyomaa, ei valvontaa")
cat("Luottamus kirjattaessa: 75 %\n\n")

epaillyt <- syksy |>
  filter(ryhma == "Kehä I", !kelpaa) |>
  select(lam_id, nimi, ajon_pv_2025, ajon_pv_2026, muutos_pros, paivia_2026)

print(as.data.frame(epaillyt |>
                      mutate(across(where(is.numeric), \(x) round(x, 1)))))

cat("\nTOTEUTUIKO:", if (nrow(epaillyt) > 0) "KYLLA" else "EI", "\n")

# --- Yhteenveto --------------------------------------------------------------

viiva("YHTEENVETO")

tulokset <- tibble(
  nro = 1:5,
  ennuste = c(
    "Keha I:n ylitysosuus marraskuussa alempi kuin 2025",
    "Erotusten erotus marraskuussa edelleen negatiivinen",
    "Vaikutus pienempi marraskuussa kuin syyskuussa",
    "Leppasolmun nopea kaista yli kaksinkertainen",
    "Vahintaan yksi Keha I:n piste on tietyomaa"),
  luottamus = c(85, 80, 60, 70, 75),
  toteutui = c(
    mean(e1$muutos) < 0,
    d_marras_ilman$did_yli6 < 0,
    pienempi,
    !is.na(suhde) && suhde > 2 && nopeat < 0,
    nrow(epaillyt) > 0))

print(as.data.frame(tulokset))

cat(sprintf("\nOsui: %d / 5\n", sum(tulokset$toteutui)))
cat(sprintf("Luottamuksilla painotettu odotusarvo: %.1f / 5\n",
            sum(tulokset$luottamus) / 100))

# Brier-pistemaara: pienempi on parempi, 0 on taydellinen.
brier <- mean((tulokset$luottamus / 100 - as.numeric(tulokset$toteutui))^2)
cat(sprintf("Brier-pistemaara: %.3f (0 = taydellinen, 0.25 = arvaus)\n", brier))

qd_save(tulokset, file.path(DATA_DIR, "ennustetulokset.qs2"))
qd_save(bind_rows(v_syys |> mutate(jakso = "syyskuu"),
                  v_marras |> mutate(jakso = "marraskuu")),
        file.path(DATA_DIR, "vaikutukset_jaksoittain.qs2"))

viiva("VALMIS")
cat("Liita koko tuloste.\n")
