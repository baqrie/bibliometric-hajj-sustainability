# 09_exclusion_sensitivity.R
# Sensitivity check for the second-round revision:
# drop the 34 validation-sample records known to be out of scope or without
# environmental analysis, and re-run the headline results on the remaining 394.
#
# Run from the folder that holds db/ and results/:
#   Rscript /r_bridge/09_exclusion_sensitivity.R
#
# Inputs (db/):
#   final_corpus_normalized_428.csv  - the 428-record corpus (column SUBGROUP = rule R8 label)
#   exclusion_34.csv                 - EIDs from Supplementary Table S5a:
#                                      final eligibility FALSE_POSITIVE (22 EVENT, 8 CITY)
#                                      or final scope link NONE (4 records)
#   final_corpus_normalized_394.csv  - the 428 minus those 34; checked here, never rewritten
# Outputs: results/revision/exclusion_34/
# Part A needs base R only; it uses cliff() and boot_ci() of 05_revision_diagnostics.R.
# Part B needs bibliometrix; it uses the corpus load, map settings, separation()
# and ari() of 06_map_sensitivity.R. The 394 set is run only after the 428
# baseline has reproduced the article.

CORPUS <- "db/final_corpus_normalized_428.csv"
EXCL   <- "db/exclusion_34.csv"
KEPT   <- "db/final_corpus_normalized_394.csv"
OUT    <- "results/revision/exclusion_34"
RETRIEVAL_YEAR <- 2026
set.seed(2026)

# New outputs only: stop if any of them already exists.
stopifnot(dir.exists("results/revision"))
OUT_FILES <- file.path(OUT, c("exclusion_sensitivity_partA.csv", "exclusion_sensitivity_partB.csv",
                              "exclusion_sensitivity_terms.csv", "exclusion_sensitivity_summary.csv",
                              "baseline_check_428.csv"))
if (any(file.exists(OUT_FILES)))
  stop("refusing to overwrite ", paste(OUT_FILES[file.exists(OUT_FILES)], collapse = ", "))
dir.create(OUT, showWarnings = FALSE)

R_BRIDGE <- local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(gsub("~\\+~", " ", f[1]))) else "pipeline_patch_2026-10-08/r_bridge"
})
load_defs <- function(script, keep) {
  target <- function(e) {
    if (!is.call(e) || !is.name(e[[1]]) || !as.character(e[[1]]) %in% c("<-", "=")) return(NA_character_)
    lhs <- e[[2]]; while (is.call(lhs)) lhs <- lhs[[2]]
    as.character(lhs)
  }
  for (e in parse(file.path(R_BRIDGE, script), keep.source = FALSE)) {
    check <- is.call(e) && identical(e[[1]], as.name("stopifnot")) && any(all.names(e) %in% keep)
    if (target(e) %in% keep || check) eval(e, globalenv())
  }
  missing <- keep[!vapply(keep, exists, NA, envir = globalenv(), inherits = FALSE)]
  if (length(missing)) stop(script, " does not define ", paste(missing, collapse = ", "))
}

d    <- read.csv(CORPUS, check.names = FALSE, stringsAsFactors = FALSE)
excl <- read.csv(EXCL, stringsAsFactors = FALSE)
stopifnot(nrow(d) == 428, all(excl$EID %in% d$EID), nrow(excl) == 34)

d$cites <- as.numeric(d[["Cited by"]]); d$cites[is.na(d$cites)] <- 0
d$age   <- RETRIEVAL_YEAR - d$Year + 1
d$event <- d$SUBGROUP == "EVENT"

# ---------------------------------------------------------------- Part A
# cliff() and boot_ci() are defined in 05_revision_diagnostics.R, which is loaded here.
load_defs("05_revision_diagnostics.R", c("SEED", "cliff", "boot_ci"))

summarise_set <- function(s, label) {
  ev <- s[s$event, ]; ct <- s[!s$event, ]
  mw     <- wilcox.test(ev$cites, ct$cites, exact = FALSE)
  mw_age <- wilcox.test(ev$cites / ev$age, ct$cites / ct$age, exact = FALSE)
  dl     <- cliff(ev$cites, ct$cites); ci <- boot_ci(ev$cites, ct$cites)
  qp <- glm(cites ~ event + log(age) + `Document Type`, data = s,
            family = quasipoisson)
  rr <- exp(coef(qp)["eventTRUE"]); rr_ci <- exp(confint.default(qp)["eventTRUE", ])
  data.frame(
    set = label, n = nrow(s), event = nrow(ev), city = nrow(ct),
    ratio = round(nrow(ct) / nrow(ev), 2),
    median_event = median(ev$cites), median_city = median(ct$cites),
    U = unname(mw$statistic), p_raw = round(mw$p.value, 3),
    p_age = round(mw_age$p.value, 3),
    cliff = round(dl, 3), cliff_lo = round(ci[1], 2), cliff_hi = round(ci[2], 2),
    rate_ratio = round(rr, 2), rr_lo = round(rr_ci[1], 2), rr_hi = round(rr_ci[2], 2),
    share_2021_event = round(100 * mean(ev$Year >= 2021), 1),
    share_2021_city  = round(100 * mean(ct$Year >= 2021), 1)
  )
}

base <- summarise_set(d, "Baseline (428)")
kept <- d[!d$EID %in% excl$EID, ]

# The 394-record file must hold exactly these records, with the same values.
k394 <- read.csv(KEPT, check.names = FALSE, stringsAsFactors = FALSE)
stopifnot(nrow(k394) == 394, setequal(k394$EID, kept$EID))
for (col in c("Author Keywords", "Cited by", "Year", "Document Type", "SUBGROUP"))
  if (!isTRUE(all.equal(k394[[col]], kept[[col]][match(k394$EID, kept$EID)], check.attributes = FALSE)))
    stop(KEPT, ": column '", col, "' differs from ", CORPUS)

# ---------------------------------------------------------------- Part B
# Thematic map (Section 2.7, Table S4a) and MCA with 06's corpus load and
# normalization, run_tm() (minfreq 4, n 250, Louvain) and run_mca() (minDegree 4,
# k.max 5), both with the R14 terms removed, and 06's separation() and ari().
HAS_BIB <- requireNamespace("bibliometrix", quietly = TRUE)
if (HAS_BIB) {
  suppressPackageStartupMessages(library(bibliometrix))
  R14 <- c("MAKKAH", "MADINAH", "SAUDI ARABIA", "JEDDAH", "RIYADH")
  load_defs("06_map_sensitivity.R",
            c("SEED", "load_map", "normalize_field", "M0", "kw_map", "geo_canon", "GEO_PUBLISHED",
              "EVENT_MARKERS", "CITY_MARKERS", "ari", "separation", "tm_membership", "run_tm",
              "floor_of", "run_mca"))
  stopifnot(setequal(GEO_PUBLISHED, R14), setequal(toupper(M0$UT), toupper(d$EID)))
  M394 <- M0[!toupper(M0$UT) %in% toupper(excl$EID), ]   # the way 06 subsets M0 (variant F)
  stopifnot(nrow(M394) == 394)

  map_row <- function(set, method, M, memb, base_memb) {
    shared <- intersect(names(memb), names(base_memb))
    sp <- separation(memb, EVENT_MARKERS, CITY_MARKERS)
    data.frame(set = set, method = method, records = nrow(M),
               occurrence_floor = if (method == "thematic map") floor_of(4, nrow(M)) else NA,
               terms = length(memb), clusters = length(unique(memb)),
               shared_terms_with_baseline = length(shared),
               ARI_vs_baseline = round(ari(memb[shared], base_memb[shared]), 3),
               event_city_separation = round(sp[["sep"]], 3), marker_pairs = sp[["n_pairs"]])
  }
  wide <- function(r, prefix) {
    w <- r[c("terms", "clusters", "event_city_separation", "marker_pairs", "ARI_vs_baseline")]
    names(w) <- paste0(prefix, c("terms", "clusters", "separation", "marker_pairs", "ARI_vs_baseline"))
    rownames(w) <- NULL
    w
  }
  tm428  <- run_tm(M0)
  mca428 <- run_mca(M0)$memb
  partB  <- rbind(map_row("Baseline (428)", "thematic map", M0, tm428, tm428),
                  map_row("Baseline (428)", "MCA", M0, mca428, mca428))
} else message("[09] bibliometrix is not installed: Part B skipped")

# ---------------------------------------------------------------- Baseline check
# The 428 set must reproduce the article (and 06's published MCA row) before
# anything is computed for the 394 set.
article <- c(event = 121, city = 307, ratio = 2.54, median_event = 11, median_city = 8,
             U = 18904, p_raw = 0.774, p_age = 0.253, cliff = 0.018, cliff_lo = -0.11,
             cliff_hi = 0.14, rate_ratio = 0.88, rr_lo = 0.66, rr_hi = 1.18,
             share_2021_event = 54.5, share_2021_city = 67.4)
b428 <- base
if (HAS_BIB) {
  article <- c(article, tm_terms = 174, tm_clusters = 11, tm_separation = 0.889, tm_marker_pairs = 54,
               mca_terms = 52, mca_clusters = 4, mca_separation = 1, mca_marker_pairs = 48)
  b428 <- cbind(base, wide(partB[1, ], "tm_"), wide(partB[2, ], "mca_"))
}
check <- data.frame(item = names(article), article = unname(article),
                    this_run = unname(unlist(b428[names(article)])))
check$status <- ifelse(!is.na(check$this_run) & abs(check$this_run - check$article) < 1e-9, "MATCH", "DIFF")
write.csv(check, file.path(OUT, "baseline_check_428.csv"), row.names = FALSE)
print(check, row.names = FALSE)
if (any(check$status != "MATCH"))
  stop("the 428 baseline does not reproduce the article; the 394 set was not run")

# ---------------------------------------------------------------- 394 set
red  <- summarise_set(kept, "Known out-of-scope and non-environmental records removed (394)")
res  <- rbind(base, red); rownames(res) <- NULL
print(t(res), quote = FALSE)
write.csv(res, file.path(OUT, "exclusion_sensitivity_partA.csv"), row.names = FALSE)

summ <- cbind(set = c("Baseline (428)", "Excluded (394)"), res[-1])
if (HAS_BIB) {
  tm394  <- run_tm(M394)
  mca394 <- run_mca(M394)$memb
  partB  <- rbind(partB[1, ], map_row("Excluded (394)", "thematic map", M394, tm394, tm428),
                  partB[2, ], map_row("Excluded (394)", "MCA", M394, mca394, mca428))
  rownames(partB) <- NULL
  print(partB, row.names = FALSE)
  write.csv(partB, file.path(OUT, "exclusion_sensitivity_partB.csv"), row.names = FALSE)
  terms <- do.call(rbind, unname(Map(function(set, method, memb)
    data.frame(set = set, method = method, term = names(memb), cluster = unname(memb)),
    partB$set, partB$method, list(tm428, tm394, mca428, mca394))))
  write.csv(terms, file.path(OUT, "exclusion_sensitivity_terms.csv"), row.names = FALSE)
  summ <- cbind(summ, rbind(cbind(wide(partB[1, ], "tm_"), wide(partB[3, ], "mca_")),
                            cbind(wide(partB[2, ], "tm_"), wide(partB[4, ], "mca_"))))
}
write.csv(summ, file.path(OUT, "exclusion_sensitivity_summary.csv"), row.names = FALSE)
print(t(summ), quote = FALSE)
cat("\n", R.version.string, if (HAS_BIB) paste("| bibliometrix", packageVersion("bibliometrix")), "\n")
