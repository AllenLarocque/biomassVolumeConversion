# Summaries over every key for the boudewyn-family vignette. Sourced by data-raw/knit-vignette.R,
# which passes the tables loaded by merchVolumeTables(); nothing here downloads.
#
# familyCoverage(tables): for each registered Boudewyn member, how many keys
#   (canfi_species/juris_id/ecozone) of its own table set's Table 3 it converts, and the failing
#   keys by jurisdiction. Each key is tried on its own, at AGB 100 t/ha and age 100 (to-volume
#   members) or at 100 m3/ha (to-biomass members); see .coverKeys().
# familyBCSummary(tables): for every BC key of the current Table 3, the largest
#   boudewynSplit / boudewynInverse volume ratio over AGB 5-300 t/ha, the AGB where it occurs and
#   the stage (forward attribution) with the largest step ratio there; also the smallest ratio, its
#   AGB and the stage with the smallest step ratio there.

library(data.table)

.familyKeys <- function(tables, set) {
  unique(tables[[set]]$table3[, .(canfi_species, juris_id, ecozone)])
}

.tryMember <- function(method, key, tables, direction) {
  x <- if (direction == "toVolume") {
    data.table::data.table(AGB = 100, age = 100L, key)
  } else {
    data.table::data.table(vol = 100, key)
  }
  tryCatch({
    suppressWarnings(if (direction == "toVolume") merchVolume(x, method, tables = tables)
                     else standBiomass(x, method, tables = tables))
    NA_character_
  }, error = function(e) conditionMessage(e))
}

# Error message per key (NA: converted). Keys are independent, so a batch that converts is
# converted key by key too; a batch that fails is halved until the failing keys are single. This
# gives the same result as trying every key on its own, much faster.
.coverKeys <- function(method, keys, tables, direction) {
  err <- rep(NA_character_, nrow(keys))
  rec <- function(idx) {
    e <- .tryMember(method, keys[idx], tables, direction)
    if (is.na(e)) return(invisible())
    if (length(idx) == 1L) {
      err[idx] <<- e
      return(invisible())
    }
    h <- length(idx) %/% 2L
    rec(idx[seq_len(h)])
    rec(idx[-seq_len(h)])
  }
  rec(seq_len(nrow(keys)))
  err
}

familyCoverage <- function(tables) {
  members <- data.table::data.table(
    method = c("boudewynSplit", "boudewynHybrid", "boudewynInverse", "boudewynInverse2007",
               "boudewynForward", "boudewynForward2007"),
    direction = c(rep("toVolume", 4L), rep("toBiomass", 2L)),
    set = c("nfi_current", "nfi_current", "nfi_current", "nfi_2007", "nfi_current", "nfi_2007"))
  res <- lapply(seq_len(nrow(members)), function(i) {
    m <- members[i]
    keys <- .familyKeys(tables, m$set)
    err <- .coverKeys(m$method, keys, tables, m$direction)
    data.table::data.table(method = m$method, direction = m$direction, set = m$set, keys,
                           ok = is.na(err), error = err)
  })
  perKey <- data.table::rbindlist(res)
  overall <- perKey[, .(keys = .N, converted = sum(ok), failed = sum(!ok)),
                    by = .(method, direction, set)]
  byJuris <- perKey[ok == FALSE, .(failed = .N), by = .(method, juris_id)]
  totals <- perKey[, .(keys = .N), by = .(method, juris_id)]
  byJuris <- merge(byJuris, totals, by = c("method", "juris_id"))
  data.table::setorder(byJuris, method, -failed)
  list(perKey = perKey, overall = overall, byJuris = byJuris)
}

familyBCSummary <- function(tables, agb = seq(5, 300, by = 0.5), age = 100L) {
  keys <- .familyKeys(tables, "nfi_current")[juris_id == "BC"]
  out <- lapply(seq_len(nrow(keys)), function(j) {
    k <- keys[j]
    x <- data.table::data.table(AGB = agb, age = age, k)
    a <- tryCatch(suppressWarnings(attributeStages(x, "boudewynInverse", "boudewynSplit",
                                                   tables = tables)),
                  error = function(e) conditionMessage(e))
    if (is.character(a))
      return(data.table::data.table(k, ok = FALSE, error = a))
    tot <- unique(a[, .(row, AGB, total)])
    tot <- tot[is.finite(total) & total > 0]
    if (!nrow(tot)) return(data.table::data.table(k, ok = FALSE, error = "no finite ratio"))
    w <- tot[which.max(total)]
    st <- a[row == w$row & is.finite(ratio) & ratio > 0]
    s <- st[step != "volume"][which.max(ratio)]   # both routes share eq. 1: volume step is 1
    wm <- tot[which.min(total)]
    sm <- a[row == wm$row & is.finite(ratio) & ratio > 0]
    data.table::data.table(k, ok = TRUE, error = NA_character_, AGB = w$AGB, ratio = w$total,
                           volInverse = st[1L, volBefore], volSplit = st[.N, volAfter],
                           lowConfidence = st[1L, lowConfidence],
                           stage = s$step, stageRatio = s$ratio,
                           stemRatio = st[step == "stem", ratio],
                           merchRatio = st[step == "merch", ratio],
                           minAGB = wm$AGB, minRatio = wm$total,
                           minStage = sm[step != "volume"][which.min(ratio), step],
                           lastOver6pct = tot[abs(total - 1) > 0.06, if (.N) max(AGB) else NA_real_])
  })
  data.table::rbindlist(out, fill = TRUE)
}
