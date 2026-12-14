# Simulaatiofunktiot postaukseen "Kuinka paljon sähköä kunnan tekoäly vie?"
# Kaikki energiat wattitunteina (Wh) per työntekijä per työpäivä.
# Lähteet ja oletukset on kirjattu postauksen taulukkoon `parametrit`.

select <- dplyr::select
filter <- dplyr::filter

# --- Lognormaalin parametrit mediaanista ja kvartiiliväliltä (IQR) -----------
# Normaalijakauman 75 %:n kvantiili on 0.6745, joten IQR = 2 * 0.6745 * sdlog.
lnorm_median_iqr <- function(median, q25, q75) {
  stopifnot(is.numeric(median), median > 0, q25 > 0, q75 > q25,
            q25 < median, median < q75)
  list(meanlog = log(median),
       sdlog   = (log(q75) - log(q25)) / (2 * qnorm(0.75)))
}

# Lognormaali 90 %:n välistä (5. ja 95. persentiili)
lnorm_from_90 <- function(lo, hi) {
  stopifnot(lo > 0, hi > lo)
  list(meanlog = (log(lo) + log(hi)) / 2,
       sdlog   = (log(hi) - log(lo)) / (2 * qnorm(0.95)))
}

# --- Käyttäjäluokkien kehotteet per työpäivä ---------------------------------
# viikko_viestit : viestejä viikossa per viikoittain aktiivinen käyttäjä
# viikkokayttajan_paivat : montako työpäivää viikossa "viikoittainen" käyttäjä käyttää
# Ratkaistaan päivittäiskäyttäjän keskiarvo mu_d niin, että aktiivisten
# (päivittäin + viikoittain) painotettu keskiarvo = viikko_viestit / 5.
kehotteet_luokittain <- function(osuudet, viikko_viestit = 18e9 / 700e6,
                                 viikkokayttajan_paivat = 1.5,
                                 kuukausikayttajan_paivat_kk = 1,
                                 tyopaivia_kk = 21) {
  stopifnot(all(c("paivittain", "viikoittain") %in% names(osuudet)),
            viikkokayttajan_paivat > 0, viikkokayttajan_paivat <= 5)
  tavoite <- viikko_viestit / 5
  p_d <- osuudet[["paivittain"]]; p_w <- osuudet[["viikoittain"]]
  suhde_w <- viikkokayttajan_paivat / 5
  mu_d <- tavoite * (p_d + p_w) / (p_d + p_w * suhde_w)
  c(paivittain  = mu_d,
    viikoittain = mu_d * suhde_w,
    kuukausittain = mu_d * kuukausikayttajan_paivat_kk / tyopaivia_kk,
    kokeillut = 0,
    ei_koskaan = 0)
}

# --- Tekoälyn energia per työntekijä-päivä ------------------------------------
# n_tyontekijat : simuloitavien työntekijöiden määrä
# osuudet_draw  : matriisi (n_tyontekijat x 5) tai nimetty vektori luokkaosuuksista
# kehote        : list(meanlog, sdlog) yhden kehotteen energialle (Wh)
# nb_size       : negatiivisen binomijakauman muotoparametri (pienempi = vinompi)
# kerroin       : kehotemäärän kerroin (esim. agentit)
sim_tekoaly <- function(n_tyontekijat, osuudet, kehote, nb_size = 1,
                        kerroin = 1, pakota_luokka = NULL, ...) {
  luokat <- c("paivittain", "viikoittain", "kuukausittain", "kokeillut", "ei_koskaan")
  stopifnot(n_tyontekijat >= 1, nb_size > 0, kerroin > 0,
            setequal(names(osuudet), luokat),
            abs(sum(osuudet) - 1) < 1e-6)
  mu <- kehotteet_luokittain(osuudet, ...)[luokat] * kerroin
  luokka <- if (is.null(pakota_luokka)) {
    sample(luokat, n_tyontekijat, replace = TRUE, prob = osuudet[luokat])
  } else {
    stopifnot(pakota_luokka %in% luokat)
    rep(pakota_luokka, n_tyontekijat)
  }
  mu_i <- unname(mu[luokka])
  n_i  <- ifelse(mu_i > 0, rnbinom(n_tyontekijat, size = nb_size, mu = mu_i), 0L)
  stopifnot(!anyNA(n_i), all(n_i >= 0))
  N <- sum(as.numeric(n_i))
  energia <- numeric(n_tyontekijat)
  if (N > 0) {
    e <- rlnorm(N, kehote$meanlog, kehote$sdlog)
    id <- rep.int(seq_len(n_tyontekijat), n_i)
    s <- rowsum(e, id, reorder = TRUE)
    energia[as.integer(rownames(s))] <- s[, 1]
  }
  tibble::tibble(luokka = luokka, kehotteita = n_i, wh = energia)
}

# --- Laitteet -----------------------------------------------------------------
sim_lappari <- function(n, teho, tunnit) {
  stopifnot(n >= 1, tunnit > 0)
  rlnorm(n, teho$meanlog, teho$sdlog) * tunnit
}

# naytto_w: empiirinen vektori EPREL-rekisterin näyttöjen tehoista (W)
sim_naytto <- function(n, naytto_w, tunnit) {
  stopifnot(n >= 1, length(naytto_w) >= 30, all(naytto_w > 0), tunnit > 0)
  sample(naytto_w, n, replace = TRUE) * tunnit
}

# Kahvi: lämmitysenergia fysiikasta + lämpölevyn ylläpito jaettuna pannulle
sim_kahvi <- function(n, kupit_lambda, kupin_vesi_kg = 0.125,
                      dT = c(80, 90), hyotysuhde = c(0.80, 0.95),
                      lampolevy_w = c(40, 100), lampolevy_min = c(30, 40),
                      pannun_kupit = c(6, 10)) {
  stopifnot(n >= 1, kupit_lambda > 0, kupin_vesi_kg > 0)
  c_vesi <- 4186 # J / (kg K)
  kupit <- rpois(n, kupit_lambda)
  lammitys_wh <- kupin_vesi_kg * c_vesi * runif(n, dT[1], dT[2]) / 3600 /
    runif(n, hyotysuhde[1], hyotysuhde[2])
  yllapito_wh <- runif(n, lampolevy_w[1], lampolevy_w[2]) *
    runif(n, lampolevy_min[1], lampolevy_min[2]) / 60 /
    runif(n, pannun_kupit[1], pannun_kupit[2])
  kupit * (lammitys_wh + yllapito_wh)
}

# --- Yhteenveto jakaumasta ----------------------------------------------------
jakauma_yhteenveto <- function(x) {
  stopifnot(is.numeric(x), !anyNA(x))
  tibble::tibble(
    keskiarvo = mean(x), mediaani = median(x),
    p10 = quantile(x, 0.10, names = FALSE),
    p90 = quantile(x, 0.90, names = FALSE),
    p99 = quantile(x, 0.99, names = FALSE),
    osuus_nolla = mean(x == 0)
  )
}
