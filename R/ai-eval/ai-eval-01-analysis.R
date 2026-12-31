# AI evaluation osa 1: pistemäärien ja sijoitusten epävarmuus
library(here)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(qs2)
select <- dplyr::select
filter <- dplyr::filter
set.seed(20270112)

B <- 4000  # bayesilaisen bootstrapin kierrokset
R <- 500   # split-half-toistot

dat_dir <- here("data", "ai-eval")
mmlu   <- qd_read(file.path(dat_dir, "ai-eval-mmlu-pro.qs2"))
gpqa   <- qd_read(file.path(dat_dir, "ai-eval-gpqa.qs2"))
models <- qd_read(file.path(dat_dir, "ai-eval-models.qs2")) |> filter(haettu)

# Tarkistukset ----------------------------------------------------------
stopifnot(n_distinct(mmlu$model) == nrow(models),
          all(count(mmlu, model)$n == 12032),
          all(mmlu$acc %in% 0:1))

gpqa_koot <- gpqa |> count(model, subset) |> distinct(subset, n)
print(gpqa_koot)
stopifnot(nrow(gpqa_koot) == 3)   # sama koko kaikilla malleilla
stopifnot(setequal(gpqa_koot$n, c(546, 448, 198)))

# Matriisit: rivi = kysymys, sarake = malli ------------------------------
to_matrix <- function(df, value) {
  wide <- df |>
    select(model, doc_id, all_of(value)) |>
    pivot_wider(names_from = model, values_from = all_of(value)) |>
    arrange(doc_id)
  m <- as.matrix(select(wide, -doc_id))
  stopifnot(!anyNA(m))
  m
}
A_mmlu <- to_matrix(mmlu, "acc")
A_gpqa <- to_matrix(filter(gpqa, subset == "extended"), "acc_norm")
stopifnot(nrow(A_mmlu) == 12032, nrow(A_gpqa) == 546,
          setequal(colnames(A_mmlu), colnames(A_gpqa)))
A_gpqa <- A_gpqa[, colnames(A_mmlu)]

# Järjestys havaitun MMLU-Pro-tarkkuuden mukaan
ord     <- order(-colMeans(A_mmlu))
A_mmlu  <- A_mmlu[, ord]
A_gpqa  <- A_gpqa[, ord]
mallit  <- colnames(A_mmlu)

# 1. Beta-binomiaaliposteriorit -----------------------------------------
post_summary <- function(A, bench) {
  n <- nrow(A)
  k <- colSums(A)
  tibble(model = colnames(A), benchmark = bench, n = n, k = k,
         acc = k / n,
         lo  = qbeta(0.025, 1 + k, 1 + n - k),
         hi  = qbeta(0.975, 1 + k, 1 + n - k))
}
posteriorit <- bind_rows(post_summary(A_mmlu, "MMLU-Pro"),
                         post_summary(A_gpqa, "GPQA"))

# GPQA: välin leveys, jos 1 192 vastausta käsiteltäisiin erillisinä
gpqa_naiivi <- gpqa |>
  group_by(model) |>
  summarise(n = n(), k = sum(acc_norm), .groups = "drop") |>
  mutate(lo = qbeta(0.025, 1 + k, 1 + n - k),
         hi = qbeta(0.975, 1 + k, 1 + n - k))
leveyssuhde <- median(
  (posteriorit |> filter(benchmark == "GPQA") |> mutate(w = hi - lo) |> pull(w)) /
    (gpqa_naiivi |> slice(match(mallit, model)) |> mutate(w = hi - lo) |> pull(w))
)

# 2. Bayesilainen bootstrap kysymysten yli ------------------------------
bayes_boot <- function(A, B, chunk = 100) {
  n   <- nrow(A)
  Ad  <- A * 1.0
  out <- matrix(NA_real_, B, ncol(A), dimnames = list(NULL, colnames(A)))
  for (s in seq(1, B, by = chunk)) {
    idx <- s:min(s + chunk - 1, B)
    W <- matrix(rexp(length(idx) * n), nrow = length(idx))
    W <- W / rowSums(W)
    out[idx, ] <- W %*% Ad
  }
  out
}
draws_mmlu <- bayes_boot(A_mmlu, B)
draws_gpqa <- bayes_boot(A_gpqa, B)
stopifnot(abs(colMeans(draws_mmlu) - colMeans(A_mmlu)) < 0.002)

rank_draws <- function(draws) {
  r <- t(apply(-draws, 1, rank, ties.method = "min"))
  colnames(r) <- colnames(draws)
  r
}
ranks_mmlu <- rank_draws(draws_mmlu)
gpqa_ord   <- order(-colMeans(A_gpqa))
A_gpqa_o   <- A_gpqa[, gpqa_ord]
draws_gpqa_o <- draws_gpqa[, gpqa_ord]
ranks_gpqa <- rank_draws(draws_gpqa_o)

rank_summary <- function(ranks, bench) {
  tibble(model     = colnames(ranks),
         benchmark = bench,
         rank_obs  = seq_len(ncol(ranks)),
         rank_med  = apply(ranks, 2, median),
         rank_lo   = apply(ranks, 2, quantile, 0.025),
         rank_hi   = apply(ranks, 2, quantile, 0.975),
         p_top1    = colMeans(ranks == 1),
         p_top10   = colMeans(ranks <= 10))
}
sijoitukset <- bind_rows(rank_summary(ranks_mmlu, "MMLU-Pro"),
                         rank_summary(ranks_gpqa, "GPQA"))

# 3. Parivertailut kärkikahdenkymmenikössä ------------------------------
pair_tests <- function(A, draws, top = 20) {
  m <- colnames(A)[seq_len(top)]
  combn(m, 2, simplify = FALSE) |>
    map(\(p) {
      a <- A[, p[1]]
      b <- A[, p[2]]
      n10 <- sum(a == 1 & b == 0)
      n01 <- sum(a == 0 & b == 1)
      pval <- if (n10 + n01 == 0) 1 else binom.test(n10, n10 + n01, 0.5)$p.value
      d <- draws[, p[1]] - draws[, p[2]]
      tibble(model_a = p[1], model_b = p[2],
             pos_a = match(p[1], m), pos_b = match(p[2], m),
             diff = mean(a) - mean(b), n10 = n10, n01 = n01,
             p_mcnemar = pval,
             diff_lo = unname(quantile(d, 0.025)),
             diff_hi = unname(quantile(d, 0.975)),
             p_a_parempi = mean(d > 0))
    }) |>
    list_rbind() |>
    mutate(p_holm = p.adjust(p_mcnemar, "holm"),
           vierekkaiset = pos_b - pos_a == 1)
}
parit_mmlu <- pair_tests(A_mmlu, draws_mmlu)
parit_gpqa <- pair_tests(A_gpqa_o, draws_gpqa_o)

# 4. Counterfactual: testi arvottu uudelleen ----------------------------
counterfactual <- function(ranks, A) {
  obs_top10 <- colnames(A)[1:10]
  tibble(
    sama_karki     = mean(ranks[, 1] == 1),
    top10_paysyy   = apply(ranks, 1, \(r) sum(names(r)[r <= 10] %in% obs_top10)),
  ) |>
    summarise(sama_karki = first(sama_karki),
              top10_paysyy_ka = mean(top10_paysyy),
              top10_kokonaan_sama = mean(top10_paysyy == 10))
}
cf <- bind_rows(counterfactual(ranks_mmlu, A_mmlu) |> mutate(benchmark = "MMLU-Pro"),
                counterfactual(ranks_gpqa, A_gpqa_o) |> mutate(benchmark = "GPQA"))

stopifnot(identical(colnames(ranks_gpqa)[1], names(which.max(colMeans(A_gpqa)))))

# 5. Ennuste: split-half ------------------------------------------------
split_half <- function(A, R) {
  map(seq_len(R), \(r) {
    idx <- sample(nrow(A), nrow(A) %/% 2)
    a1 <- colMeans(A[idx, ])
    a2 <- colMeans(A[-idx, ])
    tibble(r = r,
           spearman      = cor(a1, a2, method = "spearman"),
           karki_pysyy   = which.max(a1) == which.max(a2),
           top10_paallekkain = length(intersect(order(-a1)[1:10], order(-a2)[1:10])))
  }) |> list_rbind()
}
sh <- bind_rows(split_half(A_mmlu, R) |> mutate(benchmark = "MMLU-Pro"),
                split_half(A_gpqa, R) |> mutate(benchmark = "GPQA"))

# 6. Ennustaako MMLU-Pro GPQA:ta? ---------------------------------------
cross_rho <- map_dbl(seq_len(B), \(b) cor(draws_mmlu[b, ], draws_gpqa[b, ],
                                          method = "spearman"))

# Tallennus -------------------------------------------------------------
tulokset <- list(
  posteriorit = posteriorit, gpqa_leveyssuhde = leveyssuhde,
  sijoitukset = sijoitukset,
  parit_mmlu = parit_mmlu, parit_gpqa = parit_gpqa,
  counterfactual = cf, split_half = sh,
  cross_rho = cross_rho,
  rank_draws_mmlu = ranks_mmlu[, 1:20], rank_draws_gpqa = ranks_gpqa[, 1:20],
  models = models, B = B, R = R
)
qs_save(tulokset, file.path(dat_dir, "ai-eval-01-results.qs2"))

# Yhteenveto tarkistettavaksi -------------------------------------------
cat("\n== Kärki 15, MMLU-Pro ==\n")
sijoitukset |>
  filter(benchmark == "MMLU-Pro", rank_obs <= 15) |>
  left_join(posteriorit |> filter(benchmark == "MMLU-Pro"),
            by = c("model", "benchmark")) |>
  transmute(rank_obs, malli = sub(".*/", "", model),
            acc = round(acc, 3), lo = round(lo, 3), hi = round(hi, 3),
            rank_lo, rank_hi, p_top10 = round(p_top10, 2)) |>
  print(n = 15)

cat("\n== Erotettavissa olevat vierekkäiset parit (Holm < 0,05), kärki 20 ==\n")
bind_rows(parit_mmlu |> mutate(benchmark = "MMLU-Pro"),
          parit_gpqa |> mutate(benchmark = "GPQA")) |>
  filter(vierekkaiset) |>
  group_by(benchmark) |>
  summarise(pareja = n(), merkitseviä = sum(p_holm < 0.05)) |>
  print()

cat("\n== Counterfactual ==\n"); print(cf)
cat("\n== Split-half ==\n")
sh |> group_by(benchmark) |>
  summarise(spearman = median(spearman),
            karki_pysyy = mean(karki_pysyy),
            top10_paallekkain = mean(top10_paallekkain)) |>
  print()
cat("\nMMLU-Pro vs GPQA, Spearman: mediaani", round(median(cross_rho), 2),
    "95 % väli", paste(round(quantile(cross_rho, c(0.025, 0.975)), 2), collapse = "–"), "\n")
cat("GPQA-välin leveys yksilöllisillä kysymyksillä / naiivisti:",
    round(leveyssuhde, 2), "\n")