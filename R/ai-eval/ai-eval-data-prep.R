# Open LLM Leaderboard v2: kysymyskohtaiset tulokset (MMLU-Pro, GPQA)
# Yhteinen data koko AI evaluation -sarjalle
library(here)
library(httr2)
library(dplyr)
library(purrr)
library(tibble)
library(nanoparquet)
library(DBI)
library(duckdb)
library(qs2)
select <- dplyr::select
filter <- dplyr::filter

TEST_RUN   <- FALSE # TRUE = vain 3 mallia koeajoon
N_TOP      <- 60    # parhaat mallit kokonaiskeskiarvon mukaan
N_OFFICIAL <- 30    # parhaat viralliset mallit

raw_dir   <- here("data", "ai-eval", "raw")
cache_dir <- file.path(raw_dir, "per_model")
out_dir   <- here("data", "ai-eval")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

hf_token <- Sys.getenv("HF_TOKEN")
stopifnot(nzchar(hf_token))
hf_req <- function(url) {
  request(url) |>
    req_user_agent("kristianvepsalainen.com open research") |>
    req_retry(max_tries = 3) |>
    req_error(is_error = \(resp) FALSE) |>
    req_auth_bearer_token(hf_token)
}

# 1. Mallien valinta -----------------------------------------------------
contents <- read_parquet(file.path(raw_dir, "contents.parquet"))
stopifnot(all(c("fullname", "Average ⬆️", "MMLU-PRO Raw", "GPQA Raw", "Flagged",
                "Available on the hub", "Official Providers") %in% names(contents)))

kandidaatit <- contents |>
  filter(!coalesce(Flagged, FALSE), coalesce(`Available on the hub`, FALSE)) |>
  arrange(desc(`Average ⬆️`)) |>
  distinct(fullname, .keep_all = TRUE) |>
  mutate(rank_overall = row_number())

models <- bind_rows(
  kandidaatit |> slice_head(n = N_TOP) |> mutate(valinta = "top"),
  kandidaatit |> filter(coalesce(`Official Providers`, FALSE)) |>
    slice_head(n = N_OFFICIAL) |> mutate(valinta = "official")
) |>
  group_by(fullname) |>
  summarise(valinta = paste(sort(unique(valinta)), collapse = "+"),
            .groups = "drop") |>
  left_join(kandidaatit |>
              select(fullname, rank_overall,
                     average = `Average ⬆️`,
                     mmlu_pro_raw = `MMLU-PRO Raw`, gpqa_raw = `GPQA Raw`,
                     params_b = `#Params (B)`, type = Type, merged = Merged,
                     official = `Official Providers`, precision = Precision,
                     submission_date = `Submission Date`),
            by = "fullname") |>
  arrange(rank_overall)

stopifnot(!anyDuplicated(models$fullname), !anyNA(models$mmlu_pro_raw))
cat("Malleja valittu:", nrow(models), "\n")
print(count(models, valinta))

models_run <- if (TEST_RUN) slice_head(models, n = 3) else models

# 2. Apufunktiot ---------------------------------------------------------
con <- dbConnect(duckdb())

download_tmp <- function(url) {
  tmp  <- tempfile(fileext = ".parquet")
  resp <- hf_req(url) |> req_perform(path = tmp)
  if (resp_status(resp) != 200) {
    unlink(tmp)
    stop("lataus epäonnistui, status ", resp_status(resp))
  }
  tmp
}

read_details <- function(path, cols) {
  dbGetQuery(con, sprintf("SELECT %s FROM read_parquet('%s')", cols, path)) |>
    as_tibble()
}

softmax <- function(ll) {
  p <- exp(ll - max(ll))
  p / sum(p)
}

mmlu_cols <- "doc_id, doc.question_id AS question_id, doc.category AS category,
  doc.answer_index AS answer_index, acc,
  list_transform(filtered_resps, lambda x: TRY_CAST(x[1] AS DOUBLE)) AS loglik"

list_files <- function(model) {
  resp <- hf_req("https://datasets-server.huggingface.co/parquet") |>
    req_url_query(dataset = paste0("open-llm-leaderboard/",
                                   gsub("/", "__", model), "-details")) |>
    req_perform()
  if (resp_status(resp) != 200) stop("tiedostolista, status ", resp_status(resp))
  files <- resp_body_json(resp, simplifyVector = TRUE)$parquet_files
  if (!is.data.frame(files) || nrow(files) == 0) {
    stop("aineistolle ei ole parquet-tiedostoja")
  }
  as_tibble(files)
}

fetch_model <- function(model, split_name = "latest") {
  base  <- gsub("/", "__", model)
  cache <- file.path(cache_dir,
                     if (split_name == "latest") paste0(base, ".qs2")
                     else paste0(base, "__", split_name, ".qs2"))
  if (file.exists(cache)) return(qs_read(cache))
  
  files <- list_files(model) |> filter(.data$split == split_name)
  if (nrow(files) == 0) stop("ajoa ", split_name, " ei löydy")
  
  # MMLU-Pro
  f <- files |> filter(grepl("__leaderboard_mmlu_pro$", config))
  if (nrow(f) < 1) stop("MMLU-Pro puuttuu")
  mmlu <- map(f$url, \(u) {
    tmp <- download_tmp(u)
    on.exit(unlink(tmp))
    read_details(tmp, mmlu_cols)
  }) |>
    list_rbind() |>
    mutate(across(c(doc_id, question_id, answer_index, acc), as.integer))
  
  stopifnot(nrow(mmlu) == 12032, !anyDuplicated(mmlu$doc_id))
  
  mmlu <- mmlu |>
    mutate(
      pred_index = map_int(loglik, \(ll) which.max(ll) - 1L),
      p_max      = map_dbl(loglik, \(ll) max(softmax(ll))),
      p_correct  = map2_dbl(loglik, answer_index, \(ll, a) softmax(ll)[a + 1]),
      model      = model
    )
  # Tarkistus: mallin valinta (suurin todennäköisyys) vastaa acc-saraketta
  agree <- mean((mmlu$pred_index == mmlu$answer_index) == (mmlu$acc == 1),
                na.rm = TRUE)
  if (agree < 0.99) stop("loglik ja acc eivät täsmää: ", round(agree, 3))
  mmlu <- mmlu |>
    select(model, doc_id, question_id, category, answer_index,
           acc, pred_index, p_max, p_correct)
  
  # GPQA: kolme osajoukkoa
  g <- files |> filter(grepl("__leaderboard_gpqa_(main|extended|diamond)$", config))
  if (nrow(g) < 3) stop("GPQA-osajoukkoja vain ", nrow(g))
  gpqa <- map2(g$url, g$config, \(u, cfg) {
    tmp <- download_tmp(u)
    on.exit(unlink(tmp))
    read_details(tmp, "doc_id, acc_norm") |>
      mutate(subset = sub(".*__leaderboard_gpqa_", "", cfg))
  }) |>
    list_rbind() |>
    mutate(model = model, doc_id = as.integer(doc_id),
           acc_norm = as.integer(acc_norm))
  
  out <- list(mmlu = mmlu, gpqa = gpqa)
  qs_save(out, cache)
  out
}

# 3. Haku --------------------------------------------------------------
results <- list()
for (i in seq_len(nrow(models_run))) {
  m <- models_run$fullname[i]
  cat(sprintf("[%d/%d] %s ... ", i, nrow(models_run), m))
  res <- tryCatch(fetch_model(m), error = \(e) {
    cat("VIRHE:", conditionMessage(e), "\n")
    NULL
  })
  if (!is.null(res)) {
    results[[m]] <- res
    cat("ok\n")
  }
  Sys.sleep(0.5)
}

failed <- setdiff(models_run$fullname, names(results))
cat("Epäonnistuneita:", length(failed), "\n")
print(failed)

mmlu_all <- map(results, "mmlu") |> list_rbind()
gpqa_all <- map(results, "gpqa") |> list_rbind()

# 4. Tarkistukset virallisia lukuja vasten -----------------------------
laske_check <- function(mmlu_all, gpqa_all) {
  mmlu_all |>
    group_by(model) |>
    summarise(oma_mmlu = mean(acc), .groups = "drop") |>
    left_join(gpqa_all |> group_by(model) |>
                summarise(oma_gpqa = mean(acc_norm), .groups = "drop"),
              by = "model") |>
    left_join(models |> select(model = fullname, mmlu_pro_raw, gpqa_raw),
              by = "model") |>
    mutate(ero_mmlu = oma_mmlu - mmlu_pro_raw,
           ero_gpqa = oma_gpqa - gpqa_raw)
}
poikkeaa <- function(chk) {
  chk |>
    filter(abs(ero_mmlu) >= 1e-3 | abs(ero_gpqa) >= 1e-3) |>
    pull(model)
}

check    <- laske_check(mmlu_all, gpqa_all)
mismatch <- poikkeaa(check)
cat("Virallisista luvuista poikkeavia malleja:", length(mismatch), "\n")

# Poikkeaville malleille haetaan kaikki ajot ja valitaan virallista vastaava
runs <- list()
for (m in mismatch) {
  splits <- list_files(m) |>
    filter(.data$split != "latest") |>
    distinct(split) |>
    pull(split)
  run_data <- map(splits, \(s) {
    cat("  ", m, s, "\n")
    fetch_model(m, s)
  }) |>
    set_names(splits)
  
  run_means <- tibble(
    model     = m,
    split     = splits,
    mmlu_mean = map_dbl(run_data, \(r) mean(r$mmlu$acc)),
    gpqa_mean = map_dbl(run_data, \(r) mean(r$gpqa$acc_norm))
  )
  runs[[m]] <- run_means
  
  ref       <- models |> filter(fullname == m)
  best_mmlu <- run_means$split[which.min(abs(run_means$mmlu_mean - ref$mmlu_pro_raw))]
  best_gpqa <- run_means$split[which.min(abs(run_means$gpqa_mean - ref$gpqa_raw))]
  
  mmlu_all <- mmlu_all |> filter(model != m) |> bind_rows(run_data[[best_mmlu]]$mmlu)
  gpqa_all <- gpqa_all |> filter(model != m) |> bind_rows(run_data[[best_gpqa]]$gpqa)
}
dbDisconnect(con, shutdown = TRUE)

runs <- list_rbind(runs)
print(runs, n = Inf)

check     <- laske_check(mmlu_all, gpqa_all)
still_off <- poikkeaa(check)
if (length(still_off) > 0) {
  cat("Pudotetaan, koska mikään ajo ei vastaa virallista lukua:\n")
  print(still_off)
  mmlu_all <- mmlu_all |> filter(!model %in% still_off)
  gpqa_all <- gpqa_all |> filter(!model %in% still_off)
  check    <- laske_check(mmlu_all, gpqa_all)
}
print(check |> summarise(mallit = n(),
                         max_ero_mmlu = max(abs(ero_mmlu)),
                         max_ero_gpqa = max(abs(ero_gpqa))))
stopifnot(length(poikkeaa(check)) == 0)

items <- mmlu_all |> distinct(doc_id, question_id, category)
stopifnot(nrow(items) == 12032,
          !anyDuplicated(items$doc_id),
          !anyDuplicated(items$question_id))

avainmuutokset <- mmlu_all |>
  distinct(doc_id, question_id, answer_index) |>
  group_by(doc_id, question_id) |>
  filter(n() > 1) |>
  ungroup()
cat("Kysymyksiä, joiden vastausavain vaihtelee malleittain:",
    n_distinct(avainmuutokset$doc_id), "\n")
print(avainmuutokset)

# 5. Tallennus (vain täydessä ajossa) ----------------------------------
if (!TEST_RUN) {
  qd_save(mmlu_all |>
            select(model, doc_id, answer_index, acc, pred_index, p_max, p_correct),
          file.path(out_dir, "ai-eval-mmlu-pro.qs2"))
  qd_save(items, file.path(out_dir, "ai-eval-mmlu-pro-items.qs2"))
  qd_save(gpqa_all, file.path(out_dir, "ai-eval-gpqa.qs2"))
  qd_save(models |> mutate(haettu = fullname %in% unique(mmlu_all$model)),
          file.path(out_dir, "ai-eval-models.qs2"))
  if (is.data.frame(runs) && nrow(runs) > 0) {
    qd_save(runs, file.path(out_dir, "ai-eval-reruns.qs2"))
  }
  print(file.info(list.files(out_dir, "\\.qs2$", full.names = TRUE))["size"])
}