# =============================================================
# ERA → FOMD harmonization pipeline (all 4 snapshots)
# =============================================================
# Sources: majestic_hippo (2020), skinny_cow (2022),
#          courageous_camel (2024 draft), industrious_elephant (2023)
# Output : C:/Users/mlolita/Downloads/  (filenames suffixed with VERSION_TAG)
#   ERA_crop_data_short_<v>.csv        (FOMD-shaped harmonized data)
#   ERA_to_FOMD_field_map_<v>.csv      (column-mapping doc for Andrea)
#   ERA_missing_from_FOMD_<v>.csv      (ERA gaps documented)
#   ERA_FOMD_changes_<v>.csv           (per-field before/after audit)
#   ERA_harmonization_log_<v>.txt      (run log)
#   era_cache/*.RData                  (downloaded snapshots — inputs, unversioned)
#   era_cache/inventory_*.csv          (per-snapshot table/column inventory)
# =============================================================

suppressPackageStartupMessages({
  library(s3fs)
  library(data.table)
  library(stringr)
  library(tidyr)   # for tidyr::crossing inside expand_wildcards
})

CACHE_DIR   <- "C:/Users/mlolita/Downloads/era_cache"
OUT_DIR     <- "C:/Users/mlolita/Downloads"
VERSION_TAG <- "v32"  # bump for each release; appended to every output filename
LOG_FILE    <- file.path(OUT_DIR, sprintf("ERA_harmonization_log_%s.txt", VERSION_TAG))

dir.create(CACHE_DIR, showWarnings = FALSE, recursive = TRUE)

log_lines <- character()
log_msg <- function(...) {
  msg <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", paste0(..., collapse = ""))
  log_lines <<- c(log_lines, msg)
  cat(msg, "\n")
}

# =============================================================
# Step 1 — Download & cache snapshots
# =============================================================
log_msg("=== Step 1: Download & cache ===")

s3 <- s3fs::S3FileSystem$new(anonymous = TRUE)

snap_urls <- c(
  mh = "s3://digital-atlas/era/data/majestic_hippo_2020_2025-07-24.1.RData",
  sc = "s3://digital-atlas/era/data/skinny_cow_2022-2025-06-05.1.RData",
  cc = "s3://digital-atlas/era/data/courageous_camel_2024_draft_2025-07-30.1.RData",
  ie = "s3://digital-atlas/era/data/industrious_elephant_2023-2025-08-11.1.RData"
)
local_paths <- setNames(
  file.path(CACHE_DIR, paste0(names(snap_urls), ".RData")),
  names(snap_urls)
)

for (k in names(snap_urls)) {
  if (!file.exists(local_paths[k])) {
    log_msg("Downloading ", k, " ...")
    s3$file_download(snap_urls[k], local_paths[k], overwrite = TRUE)
  } else {
    log_msg("Cached: ", local_paths[k])
  }
}

# Load each into its own environment
envs <- lapply(local_paths, function(p) {
  e <- new.env(parent = emptyenv())
  load(p, envir = e)
  e
})
for (k in names(envs)) {
  log_msg(k, " → top-level objects: ", paste(ls(envs[[k]]), collapse = ", "))
}

# Discover Tables-object name per snapshot
get_tables <- function(env) {
  objs <- ls(env)
  for (o in objs) {
    obj <- env[[o]]
    if (is.list(obj) && length(obj) > 5 && all(sapply(obj[1:5], is.data.frame))) {
      return(obj)
    }
  }
  # Fallback: try common names
  for (nm in c("Tables", "Tables_2020", "Tables_2022", "Tables_2024", "Tables_2023")) {
    if (!is.null(env[[nm]])) return(env[[nm]])
  }
  NULL
}

snap_tables <- lapply(envs, get_tables)
for (k in names(snap_tables)) {
  if (is.null(snap_tables[[k]])) {
    log_msg("WARNING: could not locate Tables object in ", k)
  } else {
    log_msg(k, " Tables: ", length(snap_tables[[k]]), " sub-tables")
  }
}

# =============================================================
# Step 2 — Per-snapshot inventory CSV
# =============================================================
log_msg("\n=== Step 2: Inventory ===")

for (k in names(snap_tables)) {
  Tab <- snap_tables[[k]]
  if (is.null(Tab)) next
  inv <- rbindlist(lapply(names(Tab), function(tn) {
    tab <- Tab[[tn]]
    if (!is.data.frame(tab)) return(NULL)
    data.table(snapshot = k, table = tn,
               n_rows = nrow(tab), n_cols = ncol(tab),
               columns = paste(names(tab), collapse = "; "))
  }))
  fwrite(inv, file.path(CACHE_DIR, sprintf("inventory_%s.csv", k)))
  log_msg(k, " inventory: ", nrow(inv), " tables")
}

# =============================================================
# Step 3 — Helper functions
# =============================================================

# --- Helpers ported from the original ERA paper-script ----------------------
# nn: TRUE where x is a real, non-empty, non-"NA" value (used throughout)
nn <- function(x) !is.na(x) & trimws(as.character(x)) != "" &
                  toupper(trimws(as.character(x))) != "NA"
# norm_star: normalize ERA multi-value separators ("..", "...", "***") to "*"
# (used for multi-species animal_diversity and product fields)
norm_star <- function(x) {
  x <- gsub("\\.{2,}", "*", as.character(x))
  x <- gsub("\\*{2,}", "*", x)
  gsub("\\s*\\*\\s*", "*", x)
}
# blank_weed_zero: mh's Data.Out encodes a MISSING weed frequency / unit as the
#   literal "0" (the "0" even leaks into the time-unit, which is meaningless, and
#   co-occurs with a real method like Manual/Hand Hoe — so it is a placeholder,
#   not a true "zero weedings"). Treat a cell whose only content (after splitting
#   the "..." practice-aggregation) is 0 / NA / blank as missing. Real values,
#   including aggregated ones like "3...2...3...2", are left untouched.
blank_weed_zero <- function(x) {
  x <- as.character(x)
  keep <- !is.na(x) & vapply(strsplit(x, "\\.{2,}"), function(tk) {
    tk <- trimws(tk)
    any(!is.na(tk) & tk != "" & tk != "0" & toupper(tk) != "NA")
  }, logical(1))
  ifelse(keep, x, NA_character_)
}
# clean_practice_codes: several subpractice / method columns carry an ERA
#   practice CODE in a trailing parenthesis — e.g. residues
#   "Incorp. - Herb Non-N-fixing (b41.2)..0..0..0", pH "Liming or Ca Addition (b32)",
#   irrigation "Deficit (b37)" / "Drip (b34)" / "Other (b53)", water-harvesting
#   "Ridge & Furrow (b71.2)" / "Bunds (b71.1)" — and mh additionally pads empty
#   slots with "0" joined by "..". Split on the ".." aggregation, drop 0/NA/empty
#   tokens, strip the code parenthesis (lowercase letter + digit, e.g. "(b41.2)",
#   "(h7)") from each term, de-duplicate, then rejoin with "..". Legitimate
#   parentheticals like "(N fixing)", "(control)", "(Complete)", "(Furrow)",
#   "(Other)" start with a letter NOT followed by a digit and are kept. Genuine
#   multi-practice combos (A..B) stay joined; comma-joined combos (mkcat ", ")
#   are a single token and keep their ", ".
clean_practice_codes <- function(x) {
  x <- as.character(x)
  vapply(strsplit(x, "\\.{2,}"), function(tk) {
    tk <- trimws(tk)
    tk <- tk[!is.na(tk) & tk != "" & tk != "0" & toupper(tk) != "NA"]
    if (length(tk) == 0) return(NA_character_)
    tk <- trimws(gsub("\\s*\\([a-z][0-9][0-9.]*\\)", "", tk))
    tk <- unique(tk[tk != ""])
    if (length(tk) == 0) NA_character_ else paste(tk, collapse = "..")
  }, character(1))
}
# blank_zero_amount: a residue material amount of 0 (or "0.00") is a
#   no-application placeholder. Blank a cell whose only tokens (split on ";" or
#   "..") are numerically zero / NA / empty; keep cells with any real value so
#   "2.75; 0.00" is retained while "0" and "0.00" become NA.
blank_zero_amount <- function(x) {
  x <- as.character(x)
  keep <- !is.na(x) & vapply(strsplit(x, ";|\\.{2,}"), function(tk) {
    tk <- trimws(tk); tk <- tk[!is.na(tk) & tk != "" & toupper(tk) != "NA"]
    num <- suppressWarnings(as.numeric(tk))
    length(tk) > 0 && any(is.na(num) | num != 0)
  }, logical(1))
  ifelse(keep, x, NA_character_)
}
# clean_var_metric: normalize the outcome error-type label (C/T.ED.Error.Type).
#   Strips junk trailing the canonical "X (Long Name)" form — e.g.
#   "SE (Standard Error)'" / "SE (Standard Error)Figure 2" -> "SE (Standard Error)" —
#   and title-cases the lone lowercase "mean squared error". (Orphan labels with
#   no error value are blanked separately at the derived step.)
clean_var_metric <- function(x) {
  x <- trimws(as.character(x))
  x <- ifelse(grepl("\\)", x), sub("\\).*$", ")", x), x)
  x <- ifelse(tolower(x) == "mean squared error", "Mean Squared Error", x)
  ifelse(is.na(x) | x == "", NA_character_, x)
}
# (1) collapse_unique_chr: concatenate unique non-NA values with "; "
collapse_unique_chr <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  x <- unique(as.character(x))
  x <- x[x != ""]
  if (length(x) == 0) return(NA_character_)
  paste(x, collapse = "; ")
}

# (2) aggregate_to_keys: when a (key) tuple has multiple source rows,
#     collapse non-key columns with "; ". Preserves info instead of dropping.
aggregate_to_keys <- function(df, keys) {
  df <- as.data.table(df)
  non_keys <- setdiff(names(df), keys)
  if (length(non_keys) == 0) return(unique(df, by = keys))
  df[, lapply(.SD, collapse_unique_chr), by = keys, .SDcols = non_keys]
}

# (2a) collapse_aligned: like collapse_unique_chr but KEEPS row order and length
#   (no de-dup) so paired value/unit/amount columns stay aligned 1:1 — units
#   repeat per component. NA/blank -> "" placeholder so token counts match; all
#   empty -> NA.
collapse_aligned <- function(x) {
  x <- trimws(as.character(x)); x[is.na(x) | toupper(x) == "NA"] <- ""
  if (all(x == "")) return(NA_character_)
  paste(x, collapse = "; ")
}

# (2b) prep_detail_aligned: pre-aggregate a detail table to ONE ROW PER KEY,
#   keeping specified column GROUPS row-aligned. For each group, within a key we
#   keep the source rows where ANY group column is non-empty, then collapse each
#   group column with collapse_aligned (equal token counts, units repeat). Every
#   other non-key column is de-duped with collapse_unique_chr (current behaviour,
#   e.g. category/summary columns). Run BEFORE safe_join so the join sees unique
#   keys and does not re-aggregate (which would re-introduce the misalignment).
prep_detail_aligned <- function(df, keys, groups) {
  df <- as.data.table(copy(df))
  keys <- intersect(keys, names(df))
  if (!nrow(df) || !length(keys)) return(df)
  grouped_cols <- intersect(unique(unlist(groups)), names(df))
  other <- setdiff(names(df), c(keys, grouped_cols))
  out <- if (length(other)) df[, lapply(.SD, collapse_unique_chr), by = keys, .SDcols = other]
         else unique(df[, ..keys])
  ne <- function(v) { v <- trimws(as.character(v)); !is.na(v) & v != "" & toupper(v) != "NA" }
  for (g in groups) {
    g <- intersect(g, names(df)); if (!length(g)) next
    gg <- df[, {
      sd <- .SD[Reduce(`|`, lapply(.SD, ne))]   # rows with any content in this group
      sd <- unique(sd)                          # drop EXACT-duplicate component rows
      if (!nrow(sd)) as.list(setNames(rep(NA_character_, length(g)), g))
      else as.list(vapply(sd, collapse_aligned, character(1)))
    }, by = keys, .SDcols = g]
    out <- merge(out, gg, by = keys, all.x = TRUE)
  }
  out
}

# (2c) dedup_aligned_tuples: FINAL pass on the output. Within each cell, across a
#   set of ALREADY-ALIGNED columns (e.g. fert type/unit/amount), drop EXACT-
#   duplicate components — redundant doubling that later re-aggregation layers
#   (the detail join's wildcard expansion + the C/T pairing's whole-cell
#   collapse_unique) can re-introduce. Only acts on rows where the aligned
#   columns have EQUAL token counts (true doubling); rows with unequal counts are
#   left untouched. Modifies dt in place.
dedup_aligned_tuples <- function(dt, group) {
  group <- intersect(group, names(dt)); if (length(group) < 2) return(invisible(dt))
  has <- Reduce(`|`, lapply(group, function(c) grepl(";", dt[[c]], fixed = TRUE)))
  idx <- which(has); if (!length(idx)) return(invisible(dt))
  cells <- lapply(group, function(c) as.character(dt[[c]][idx]))
  out <- lapply(cells, function(x) x)
  changed <- rep(FALSE, length(idx))
  npos1 <- function(s) if (is.na(s) || trimws(s) == "") 0L else lengths(gregexpr(";", s, fixed = TRUE)) + 1L
  for (j in seq_along(idx)) {
    pl <- vapply(cells, function(x) npos1(x[j]), integer(1))
    n <- max(pl)
    if (n < 2 || any(pl != 0L & pl != n)) next   # only equal-count doubling; pad blank cols
    toks <- lapply(cells, function(x) { t <- trimws(strsplit(x[j], ";", fixed = TRUE)[[1]]); length(t) <- n; t[is.na(t)] <- ""; t })
    key <- do.call(paste, c(toks, sep = ""))
    keep <- !duplicated(key)
    if (all(keep)) next
    for (k in seq_along(group)) out[[k]][j] <- paste(toks[[k]][keep], collapse = "; ")
    changed[j] <- TRUE
  }
  if (any(changed)) for (k in seq_along(group))
    set(dt, i = idx[changed], j = group[k], value = out[[k]][changed])
  invisible(dt)
}

# (2d) pad_aligned_group: ensure every column in an aligned group has the SAME
#   number of ";"-separated tokens per row, padding short columns with blank
#   placeholders so name/amount/unit line up 1:1. Fixes the case where an entire
#   column (e.g. all amounts/units missing for a multi-component cell) collapsed
#   to a single NA while its siblings carry several components. Pads at the end
#   (best-effort when only SOME components are missing). Modifies dt in place.
pad_aligned_group <- function(dt, group) {
  group <- intersect(group, names(dt)); if (length(group) < 2) return(invisible(dt))
  ntok <- function(s) { s <- as.character(s); ifelse(is.na(s) | trimws(s) == "", 0L,
                                                      lengths(strsplit(s, ";", fixed = TRUE))) }
  counts <- sapply(group, function(c) ntok(dt[[c]]))
  if (is.null(dim(counts))) return(invisible(dt))
  n <- apply(counts, 1, max)
  idx <- which(n >= 2 & apply(counts, 1, function(r) any(r < max(r))))
  if (!length(idx)) return(invisible(dt))
  for (c in group) {
    col <- as.character(dt[[c]][idx]); cn <- ntok(dt[[c]][idx]); tgt <- n[idx]
    short <- which(cn < tgt); if (!length(short)) next
    newv <- vapply(short, function(j) {
      t <- if (is.na(col[j]) || trimws(col[j]) == "") character(0)
           else trimws(strsplit(col[j], ";", fixed = TRUE)[[1]])
      length(t) <- tgt[j]; t[is.na(t)] <- ""
      paste(t, collapse = "; ")
    }, character(1))
    set(dt, i = idx[short], j = c, value = newv)
  }
  invisible(dt)
}

# (2b) prep_fert_method: tag each Fert.Method COMPONENT row (one fertilizer
#   per row) by inorganic/organic family and emit family-specific columns
#   BEFORE the join collapses the table. This is required because the join's
#   collapse_unique_chr de-duplicates each column independently, so the post-
#   join "; "-joined F.Category / F.Type / F.Unit / F.Amount lists lose
#   positional alignment for treatments with multiple components (e.g.
#   Urea + DAP + Manure). Splitting at the source keeps each family's
#   type/unit/amount correctly grouped after aggregation. F.Category is kept
#   (it feeds *_subpractice).
INORG_FERT_CATS <- c("Inorganic", "MicroNutrient")
ORG_FERT_CATS   <- c("Manure", "Compost", "Biochar", "Organic_Other", "Ash", "Biosolid")

prep_fert_method <- function(ft) {
  ft <- as.data.table(ft)
  if (!("F.Category" %in% names(ft))) return(ft)
  cat <- trimws(as.character(ft$F.Category))
  is_inorg <- cat %in% INORG_FERT_CATS
  is_org   <- cat %in% ORG_FERT_CATS
  gv <- function(col) if (col %in% names(ft)) as.character(ft[[col]]) else NA_character_
  ty <- gv("F.Type"); un <- gv("F.Unit"); am <- gv("F.Amount")
  ft[, F.InorgCategory := ifelse(is_inorg, cat, NA_character_)]
  ft[, F.InorgType     := ifelse(is_inorg, ty,  NA_character_)]
  ft[, F.InorgUnit     := ifelse(is_inorg, un,  NA_character_)]
  ft[, F.InorgAmount   := ifelse(is_inorg, am,  NA_character_)]
  ft[, F.OrgCategory   := ifelse(is_org,   cat, NA_character_)]
  ft[, F.OrgType       := ifelse(is_org,   ty,  NA_character_)]
  ft[, F.OrgUnit       := ifelse(is_org,   un,  NA_character_)]
  ft[, F.OrgAmount     := ifelse(is_org,   am,  NA_character_)]
  ft
}

# (3) wildcard expansion: rows where Site.ID == "All Sites" or Time == "All Times"
#     are sentinel rows that apply to every real site/time. Before joining,
#     expand them to match real (Site.ID, Time) combos from the base.
wildcard_values <- list(
  Site.ID = c("All Sites", "All sites", "all sites"),
  Time    = c("All Times", "All times", "all times")
)

expand_wildcards <- function(src, keys, base) {
  src <- as.data.table(src); base <- as.data.table(base)
  wc_keys_present <- character()
  for (key_col in names(wildcard_values)) {
    if (!(key_col %in% keys) || !(key_col %in% names(src))) next
    wc_vals <- wildcard_values[[key_col]]
    if (any(trimws(as.character(src[[key_col]])) %in% wc_vals, na.rm = TRUE)) {
      wc_keys_present <- c(wc_keys_present, key_col)
    }
  }
  if (length(wc_keys_present) == 0) return(src)

  # Per-row wildcard flag matrix
  wc_flags <- matrix(FALSE, nrow = nrow(src), ncol = length(wc_keys_present))
  colnames(wc_flags) <- wc_keys_present
  for (i in seq_along(wc_keys_present)) {
    kc <- wc_keys_present[i]
    wc_flags[, i] <- trimws(as.character(src[[kc]])) %in% wildcard_values[[kc]]
  }
  any_wc <- rowSums(wc_flags) > 0
  if (!any(any_wc)) return(src)

  src_real <- src[!any_wc]
  src_wc   <- src[ any_wc]
  wc_flags_wc <- wc_flags[any_wc, , drop = FALSE]

  wc_pattern <- apply(wc_flags_wc, 1, function(r) paste(wc_keys_present[r], collapse = "+"))

  expanded_parts <- list()
  for (pat in unique(wc_pattern)) {
    pattern_rows <- src_wc[wc_pattern == pat]
    wc_cols     <- strsplit(pat, "\\+")[[1]]
    non_wc_keys <- setdiff(keys, wc_cols)

    pattern_trimmed <- pattern_rows[, !(names(pattern_rows) %in% wc_cols), with = FALSE]
    join_by_cols <- intersect(non_wc_keys, names(pattern_trimmed))

    real_combos <- unique(base[, c(join_by_cols, wc_cols), with = FALSE])
    if (length(wc_cols) > 0) {
      keep <- rep(TRUE, nrow(real_combos))
      for (kc in wc_cols) keep <- keep & !is.na(real_combos[[kc]])
      real_combos <- real_combos[keep]
    }
    if (nrow(real_combos) == 0) next

    if (length(join_by_cols) > 0) {
      expanded <- merge(pattern_trimmed, real_combos, by = join_by_cols,
                        allow.cartesian = TRUE)
    } else {
      expanded <- as.data.table(tidyr::crossing(
        as.data.frame(pattern_trimmed), as.data.frame(real_combos)
      ))
    }
    expanded_parts[[pat]] <- expanded
  }
  rbindlist(c(list(src_real), expanded_parts), use.names = TRUE, fill = TRUE)
}

# (4) safe_join (revised): wildcard-aware, aggregate-aware, multi-key
safe_join <- function(base, src, by, prefix) {
  if (is.null(src) || nrow(src) == 0) return(base)
  src <- as.data.table(src)
  by  <- intersect(by, names(src))
  by  <- intersect(by, names(base))
  if (length(by) == 0) return(base)

  # Drop source rows where ALL key columns are NA (can't join anyway)
  keep <- rep(TRUE, nrow(src))
  for (k in by) keep <- keep & !is.na(src[[k]])
  src <- src[keep]
  if (nrow(src) == 0) return(base)

  # Wildcard expand if needed
  src <- expand_wildcards(src, by, base)

  add_cols <- setdiff(names(src), c(by, names(base)))
  if (length(add_cols) == 0) return(base)
  src <- src[, c(by, add_cols), with = FALSE]

  # If duplicate keys exist, aggregate (concatenate with "; ")
  dup_n <- nrow(src) - uniqueN(src, by = by)
  if (dup_n > 0) src <- aggregate_to_keys(src, by)

  setnames(src, add_cols, paste0(prefix, ".", add_cols))

  n_before <- nrow(base)
  out <- merge(base, src, by = by, all.x = TRUE, allow.cartesian = TRUE)
  if (nrow(out) != n_before) {
    # Join expanded rows unexpectedly — fall back to base (safer than blow-up)
    return(base)
  }
  out
}

# Specifications: source-table -> (join keys, prefix)
# Multi-key joins match the ERA paper-script conventions exactly.
# Tables with Site.ID and/or Time in their natural keys use them, so that
# different (site, time, level-name) tuples in the source preserve their
# distinct values in the joined output. Wildcard expansion (in safe_join)
# handles "All Sites"/"All Times" sentinels.
DETAIL_JOINS <- list(
  list("Site.Out",        c("B.Code","Site.ID"),                              "Site"),
  list("Soil.Out",        c("B.Code","Site.ID"),                              "Soil"),
  list("Times.Out",       c("B.Code","Time"),                                 "Times"),
  list("Times.Clim",      c("B.Code","Site.ID","Time"),                       "Clim"),
  list("Prod.Out",        c("B.Code","P.Product"),                            "Prod"),
  list("Var.Out",         c("B.Code","V.Level.Name"),                         "Var"),
  list("Till.Out",        c("B.Code","Site.ID","Time","Till.Level.Name"),     "Till"),
  list("Plant.Out",       c("B.Code","P.Product","P.Level.Name"),             "PlantOut"),
  list("Plant.Method",    c("B.Code","P.Level.Name"),                         "Plant"),
  list("PD.Codes",        c("B.Code","PD.Level.Name"),                        "PDC"),
  list("PD.Out",          c("B.Code","Site.ID","Time","PD.Level.Name"),       "PD"),
  list("Fert.Out",        c("B.Code","F.Level.Name"),                         "FertOut"),
  list("Fert.Method",     c("B.Code","Site.ID","Time","F.Level.Name"),        "Fert"),
  list("Fert.Comp",       c("B.Code"),                                        "FertComp"),
  list("Chems.Code",      c("B.Code","C.Level.Name"),                         "ChemsC"),
  list("Chems.AI",        c("B.Code"),                                        "ChemsAI"),
  list("Chems.Out",       c("B.Code","Site.ID","C.Level.Name"),               "Chems"),
  list("Weed.Out",        c("B.Code","W.Level.Name"),                         "Weed"),
  list("Res.Out",         c("B.Code","M.Level.Name"),                         "ResOut"),
  list("Res.Method",      c("B.Code","Site.ID","Time","M.Level.Name"),        "Res"),
  list("Res.Comp",        c("B.Code"),                                        "ResComp"),
  list("Res.Composition", c("B.Code"),                                        "ResComp"),  # MH alt name
  list("Har.Out",         c("B.Code","H.Level.Name"),                         "Har"),
  list("pH.Out",          c("B.Code","pH.Level.Name"),                        "pHOut"),
  list("pH.Method",       c("B.Code","pH.Level.Name"),                        "pH"),
  list("Irrig.Codes",     c("B.Code","I.Level.Name"),                         "IrrigC"),
  list("Irrig.Method",    c("B.Code","Site.ID","Time","I.Level.Name"),        "Irrig"),
  list("Irrig.Out",       c("B.Code","I.Level.Name"),                         "Irrig"),    # MH alt name
  list("WH.Out",          c("B.Code","WH.Level.Name"),                        "WH"),
  list("AF.Out",          c("B.Code","AF.Level.Name"),                        "AF"),
  list("AF.Trees",        c("B.Code","AF.Level.Name"),                        "AFT"),
  list("Other.Out",       c("B.Code","O.Level.Name"),                         "Other"),
  list("Base.Out",        c("B.Code"),                                        "Base"),
  list("Int.Out",         c("B.Code","IN.Level.Name"),                        "Int"),
  list("Rot.Out",         c("B.Code","R.Level.Name"),                         "Rot"),
  list("Rot.Seq",         c("B.Code","Time","R.Level.Name"),                  "RotSeq"),
  list("Rot.Seq.Summ",    c("B.Code","R.Level.Name"),                         "RotSum"),
  list("Rot.Levels",      c("B.Code","R.Level.Name"),                         "RotLev"),
  list("Out.Out",         c("B.Code","Out.Subind"),                           "OutDef"),
  list("Out.Econ",        c("B.Code","Site.ID"),                              "Econ"),
  list("Pub.Out",         c("B.Code"),                                        "Pub")
)

CTX_KEYS <- c("B.Code","Site.ID","Time","Out.Subind","P.Product",
              "ED.Product.Comp.L1","ED.Product.Comp")

# ============================================================
# CC-specific harmonization
# CC's Data.Out has no T.Control column. Derive it from T.Name patterns:
#   "Control" / "control" anywhere → Yes
#   "Co||Male", "Co||Females"      → Yes (CC livestock convention)
#   "T1 Control"                   → Yes
#   everything else                → No
# ============================================================
harmonize_cc <- function(Tab, snap_tag = "cc") {
  DT <- as.data.table(Tab$Data.Out)
  log_msg(snap_tag, " (CC-style) Data.Out: ", nrow(DT), " rows, ", ncol(DT),
          " cols, ", uniqueN(DT$B.Code), " studies")

  rename_pairs <- list(
    c("ED.Site.ID",        "Site.ID"),
    c("ED.Outcome",        "Out.Subind"),
    c("ED.Product.Simple", "P.Product")
    # CC already has Time column
  )
  for (rp in rename_pairs) {
    if (rp[1] %in% names(DT) && !(rp[2] %in% names(DT))) setnames(DT, rp[1], rp[2])
  }

  # Derive T.Control from T.Name
  is_control <- function(s) {
    if (is.null(s)) return(logical(0))
    grepl("(?i)\\bcontrol\\b", s, perl = TRUE) |
      grepl("^Co\\|\\|",       s) |
      grepl("^Con(\\b|$)",     s) |
      grepl("^T1 Control",     s, ignore.case = TRUE) |
      grepl("^Control[ +]",    s, ignore.case = TRUE) |
      grepl("^Untreated\\b",   s, ignore.case = TRUE)
  }
  DT[, T.Control := fifelse(is.na(T.Name), NA_character_,
                            fifelse(is_control(T.Name), "Yes", "No"))]

  # CC is livestock-only; synthesize Product.Type so the domain mask works
  if (!("Product.Type" %in% names(DT))) DT[, Product.Type := "Animal"]

  log_msg(snap_tag, " derived T.Control: ",
          sum(DT$T.Control == "Yes", na.rm = TRUE), " Yes, ",
          sum(DT$T.Control == "No",  na.rm = TRUE), " No, ",
          sum(is.na(DT$T.Control)),                 " NA")

  # Enrich with whatever detail tables exist
  for (j in DETAIL_JOINS) {
    nm <- j[[1]]; by <- j[[2]]; pfx <- j[[3]]
    if (nm %in% names(Tab)) DT <- safe_join(DT, Tab[[nm]], by, pfx)
  }

  # CC only: two-step bridge Herd.Out -> MT.Out -> Data.Out, keyed on T.Name
  # so Herd.N / Herd.Rep / Herd.Sex etc. reach the row level.
  if (all(c("Herd.Out","MT.Out") %in% names(Tab))) {
    bridge <- as.data.table(Tab$MT.Out)[, .(B.Code, T.Name, Herd.Level.Name)]
    bridge <- unique(bridge[!is.na(Herd.Level.Name) & !is.na(T.Name)])
    herd <- as.data.table(Tab$Herd.Out)
    keep_cols <- intersect(c("B.Code","Herd.Level.Name","Herd.N","Herd.Rep",
                             "Herd.N.Unit","Herd.Sex","Herd.Stage",
                             "Herd.Start.Weight","Herd.Start.Weight.Unit",
                             "V.Product","V.Var"), names(herd))
    herd <- unique(herd[, ..keep_cols])
    if (nrow(bridge) > 0 && nrow(herd) > 0) {
      herd_by_t <- bridge[herd, on = c("B.Code","Herd.Level.Name"),
                          nomatch = NULL, allow.cartesian = TRUE]
      agg_cols <- setdiff(names(herd_by_t),
                          c("B.Code","T.Name","Herd.Level.Name"))
      if (length(agg_cols) > 0 && nrow(herd_by_t) > 0) {
        herd_by_t <- herd_by_t[, lapply(.SD, collapse_unique_chr),
                                by = .(B.Code, T.Name), .SDcols = agg_cols]
        setnames(herd_by_t, agg_cols, paste0("Herd__", agg_cols))
        # Drop any post-prefix collision with existing columns
        keep <- c("B.Code","T.Name",
                  setdiff(paste0("Herd__", agg_cols), names(DT)))
        herd_by_t <- herd_by_t[, ..keep]
        DT <- merge(DT, herd_by_t, by = c("B.Code","T.Name"), all.x = TRUE)
        log_msg(snap_tag, " Herd.Out bridge: ",
                sum(!is.na(DT$Herd__Herd.N)), " rows enriched with Herd.N")
      }
    }
  }

  log_msg(snap_tag, " after enrichment: ", nrow(DT), " rows, ", ncol(DT), " cols")

  DT <- DT[T.Control %in% c("Yes","No")]
  if (nrow(DT) == 0) return(NULL)

  ctx <- intersect(CTX_KEYS, names(DT))
  C_rows <- DT[T.Control == "Yes"]
  T_rows <- DT[T.Control == "No"]
  if (nrow(C_rows) == 0 || nrow(T_rows) == 0) {
    log_msg(snap_tag, " — no C or no T after regex, cannot pair")
    return(NULL)
  }

  prefix_nonctx <- function(d, p) {
    cols <- setdiff(names(d), ctx); setnames(d, cols, paste0(p, ".", cols)); d
  }
  C_pref <- prefix_nonctx(copy(C_rows), "C")
  T_pref <- prefix_nonctx(copy(T_rows), "T")
  pairs <- merge(C_pref, T_pref, by = ctx, allow.cartesian = TRUE)
  if ("C.T.Name" %in% names(pairs) && "T.T.Name" %in% names(pairs)) {
    pairs <- pairs[is.na(C.T.Name) | is.na(T.T.Name) | C.T.Name != T.T.Name]
  }
  pairs[, snap := snap_tag]
  log_msg(snap_tag, " (CC) comparisons: ", nrow(pairs),
          ", studies: ", uniqueN(pairs$B.Code))
  pairs
}

# MH-specific harmonization: rows are already pre-paired comparisons.
# Each row carries the T-side metrics directly (ED.Mean.T, T.ID, ED.Treatment)
# and is implicitly paired with its study's control. We synthesize C/T columns
# by joining each treatment row back to its study's control row via T.Control = "Yes".
harmonize_mh <- function(Tab, snap_tag = "mh") {
  DT <- as.data.table(Tab$Data.Out)
  log_msg(snap_tag, " (MH-style) Data.Out: ", nrow(DT), " rows, ", ncol(DT),
          " cols, ", uniqueN(DT$B.Code), " studies")

  # Normalize MH column names to IE-style
  rename_pairs <- list(
    c("ED.Site.ID",         "Site.ID"),
    c("T.ID",               "T.Name"),
    c("ED.Outcome",         "Out.Subind"),
    # ED.M.Year handled below as COPY (not rename) so it survives for per-side out_year
    c("ED.Product.Simple",  "P.Product"),
    # MH uses EU.* prefix for product taxonomy; alias to IE-style names
    c("EU.Product.Type",    "Product.Type"),
    c("EU.Product.Subtype", "Product.Subtype"),
    c("EU.Product",         "Product"),
    c("EU.Product.Simple",  "Product.Simple"),
    c("EU.Latin.Name",      "Latin.Name")
  )
  for (rp in rename_pairs) {
    if (rp[1] %in% names(DT) && !(rp[2] %in% names(DT))) {
      setnames(DT, rp[1], rp[2])
    }
  }
  # mh stores the outcome as a "<subindicator>..<unit>" composite in ED.Outcome,
  # but Data.Out's own Out.Subind/Out.Unit are NA for some rows (e.g. Water Use).
  # Fill the outcome NAME and UNIT from ED.Outcome wherever they're missing.
  if ("ED.Outcome" %in% names(DT)) {
    eo      <- as.character(DT$ED.Outcome)
    has_sep <- grepl("..", eo, fixed = TRUE)
    eo_name <- ifelse(nn(eo), ifelse(has_sep, trimws(sub("\\.\\..*$", "", eo)), trimws(eo)), NA_character_)
    eo_unit <- ifelse(has_sep, trimws(sub("^.*?\\.\\.", "", eo)), NA_character_)
    if (!("Out.Subind" %in% names(DT))) DT[, Out.Subind := NA_character_]
    if (!("Out.Unit"   %in% names(DT))) DT[, Out.Unit   := NA_character_]
    iN <- which(!nn(DT$Out.Subind) & nn(eo_name)); if (length(iN)) set(DT, iN, "Out.Subind", eo_name[iN])
    iU <- which(!nn(DT$Out.Unit)   & nn(eo_unit)); if (length(iU)) set(DT, iU, "Out.Unit",   eo_unit[iU])
    log_msg(snap_tag, " ED.Outcome fill: ", length(iN), " Out.Subind, ", length(iU), " Out.Unit recovered")
  }
  # Copy ED.M.Year → Time (rather than rename) so both survive into the
  # paired dataset. Time is a context key (shared C/T) used for pairing;
  # ED.M.Year is preserved as C.ED.M.Year / T.ED.M.Year for per-side out_year.
  if ("ED.M.Year" %in% names(DT) && !("Time" %in% names(DT))) {
    DT[, Time := ED.M.Year]
  }

  # Keep all rows — domain tagged later

  # Enrich Data.Out with detail tables (same as IE)
  for (j in DETAIL_JOINS) {
    nm <- j[[1]]; by <- j[[2]]; pfx <- j[[3]]
    if (nm %in% names(Tab)) {
      DT <- safe_join(DT, Tab[[nm]], by, pfx)
    }
  }
  log_msg(snap_tag, " after enrichment: ", nrow(DT), " rows, ", ncol(DT), " cols")

  # MH-specific: split into controls and treatments using T.Control where present,
  # else use the row's relationship to its study's control via ED.Ratio.Control or T.Name pattern
  ctx <- intersect(CTX_KEYS, names(DT))

  # Strategy: build a control lookup table per (B.Code, Site.ID, Out.Subind, P.Product, ED.Product.Comp)
  # using rows where T.Control == "Yes". Then join each T-row (T.Control == "No" OR T.Control NA)
  # back to its control.
  has_tc <- "T.Control" %in% names(DT)
  if (!has_tc) {
    log_msg(snap_tag, " — no T.Control column, cannot identify controls. Skipping.")
    return(NULL)
  }

  C_rows <- DT[T.Control == "Yes"]
  T_rows <- DT[T.Control != "Yes" | is.na(T.Control)]  # all non-controls

  log_msg(snap_tag, " C-rows (Yes): ", nrow(C_rows), ", T-rows (non-Yes/NA): ", nrow(T_rows),
          ", studies with C: ", uniqueN(C_rows$B.Code),
          ", studies with T: ", uniqueN(T_rows$B.Code))

  if (nrow(C_rows) == 0 || nrow(T_rows) == 0) return(NULL)

  prefix_nonctx <- function(d, p) {
    cols <- setdiff(names(d), ctx)
    setnames(d, cols, paste0(p, ".", cols))
    d
  }
  C_pref <- prefix_nonctx(copy(C_rows), "C")
  T_pref <- prefix_nonctx(copy(T_rows), "T")

  pairs <- merge(C_pref, T_pref, by = ctx, allow.cartesian = TRUE)
  if ("C.T.Name" %in% names(pairs) && "T.T.Name" %in% names(pairs)) {
    pairs <- pairs[is.na(C.T.Name) | is.na(T.T.Name) | C.T.Name != T.T.Name]
  }
  pairs[, snap := snap_tag]
  log_msg(snap_tag, " (MH-style) comparisons: ", nrow(pairs),
          ", studies: ", uniqueN(pairs$B.Code))
  pairs
}

# Harmonize one snapshot end-to-end (IE-style by default).
# Routes:
#   mh → harmonize_mh (Yes vs No|NA pairing because T.Control mostly NA)
#   cc → harmonize_cc (no T.Control column; derive from T.Name regex)
#   ie / sc → IE-style standard Yes/No pairing
harmonize_snapshot <- function(Tab, snap_tag) {
  if (is.null(Tab) || is.null(Tab$Data.Out)) {
    log_msg("Snapshot ", snap_tag, ": no Data.Out, skipping")
    return(NULL)
  }
  # Split Fert.Method components into inorganic/organic families at the SOURCE,
  # before the detail-join collapses the table (see prep_fert_method). Covers
  # all three code paths (generic, mh, cc) dispatched below.
  if ("Fert.Method" %in% names(Tab)) Tab$Fert.Method <- prep_fert_method(Tab$Fert.Method)
  # v15 — Res.Method's M.Unit (the unit paired with the residue amount) is
  # shadowed by Data.Out's own sparse M.Unit during the generic join, so expose
  # it under a non-colliding name that survives into C/T.Res.M.Amt.Unit.
  if ("Res.Method" %in% names(Tab)) {
    .rm <- as.data.table(Tab$Res.Method)
    if ("M.Unit" %in% names(.rm)) { .rm[, M.Amt.Unit := M.Unit]; Tab$Res.Method <- .rm }
  }
  # v17 — pre-aggregate the value-bearing detail tables to one row per join key,
  # keeping each value/unit/amount GROUP row-aligned (units repeat per component)
  # so the post-join "; " lists line up 1:1. Makes safe_join a pass-through for
  # these tables (unique keys). See prep_detail_aligned / collapse_aligned.
  .align <- list(
    list("Fert.Method",    c("B.Code","Site.ID","Time","F.Level.Name"),
         list(c("F.InorgType","F.InorgUnit","F.InorgAmount"),
              c("F.OrgType","F.OrgUnit","F.OrgAmount"))),
    list("Res.Method",     c("B.Code","Site.ID","Time","M.Level.Name"),
         list(c("M.Material","M.Amount","M.Amt.Unit"))),
    list("Res.Comp",       c("B.Code"),
         list(c("M.Material","M.N","M.N.Unit","M.P","M.P.Unit","M.K","M.K.Unit","M.OC","M.OC.Unit"))),
    list("Res.Composition",c("B.Code"),
         list(c("M.Material","M.N","M.N.Unit","M.P","M.P.Unit","M.K","M.K.Unit","M.OC","M.OC.Unit"))),
    list("Weed.Out",       c("B.Code","W.Level.Name"),
         list(c("W.Method","W.Freq","W.Freq.Time"))),
    list("pH.Method",      c("B.Code","pH.Level.Name"),
         list(c("pH.Material","pH.Amount","pH.Unit"))),
    list("Irrig.Method",   c("B.Code","Site.ID","Time","I.Level.Name"),
         list(c("I.Amount","I.Unit"))),
    list("Chems.Out",      c("B.Code","Site.ID","C.Level.Name"),
         list(c("C.Type","C.Name","C.Amount","C.Unit")))
  )
  for (.a in .align) {
    nm <- .a[[1]]
    if (nm %in% names(Tab) && !is.null(Tab[[nm]]) && nrow(as.data.table(Tab[[nm]])))
      Tab[[nm]] <- prep_detail_aligned(Tab[[nm]], .a[[2]], .a[[3]])
  }
  if (snap_tag == "mh") return(harmonize_mh(Tab, snap_tag))
  if (snap_tag == "cc") return(harmonize_cc(Tab, snap_tag))

  DT <- as.data.table(Tab$Data.Out)
  log_msg(snap_tag, " Data.Out: ", nrow(DT), " rows, ", ncol(DT), " cols, ",
          uniqueN(DT$B.Code), " studies")

  # Normalize MH / CC column-name drift to the IE convention
  rename_pairs <- list(
    c("ED.Site.ID",   "Site.ID"),
    c("T.ID",         "T.Name"),
    c("ED.Outcome",   "Out.Subind"),
    # ED.M.Year handled below as COPY so per-side C.ED.M.Year / T.ED.M.Year
    # survive into the paired dataset for out_year (Time stays as context key)
    c("ED.Product.Simple", "P.Product")
  )
  for (rp in rename_pairs) {
    if (rp[1] %in% names(DT) && !(rp[2] %in% names(DT))) {
      setnames(DT, rp[1], rp[2])
    }
  }
  # Copy ED.M.Year → Time (not rename) so both survive after pairing
  if ("ED.M.Year" %in% names(DT) && !("Time" %in% names(DT))) {
    DT[, Time := ED.M.Year]
  }

  # Hard requirement: T.Control must exist; if not, this snapshot uses a
  # different pairing convention we don't support
  if (!("T.Control" %in% names(DT))) {
    log_msg(snap_tag, " — Data.Out has no T.Control column; pairing not supported. Skipping.")
    return(NULL)
  }

  # Keep both crops and livestock — tag domain below; just filter to pairable rows
  DT <- DT[T.Control %in% c("Yes","No")]

  if (nrow(DT) == 0) {
    log_msg(snap_tag, " — no crop pairable rows after filter")
    return(NULL)
  }
  log_msg(snap_tag, " crop+pairable: ", nrow(DT), " rows, ", uniqueN(DT$B.Code), " studies")

  # Diagnostic: which studies have both C and T?
  by_b <- DT[, .(has_C = any(T.Control == "Yes"),
                 has_T = any(T.Control == "No")), by = B.Code]
  log_msg(snap_tag, " study split: ",
          sum(by_b$has_C & by_b$has_T),  " have both C+T, ",
          sum(by_b$has_C & !by_b$has_T), " C-only, ",
          sum(!by_b$has_C & by_b$has_T), " T-only")

  # Enrich with all available detail tables
  for (j in DETAIL_JOINS) {
    nm <- j[[1]]; by <- j[[2]]; pfx <- j[[3]]
    if (nm %in% names(Tab)) {
      DT <- safe_join(DT, Tab[[nm]], by, pfx)
    }
  }
  log_msg(snap_tag, " after enrichment: ", nrow(DT), " rows, ", ncol(DT), " cols")

  # Pair C vs T — start strict, fall back to looser keys if too few studies pair
  pair_with_keys <- function(DT, ctx_keys) {
    ctx <- intersect(ctx_keys, names(DT))
    if (length(ctx) < 2) return(NULL)
    C_rows <- DT[T.Control == "Yes"]
    T_rows <- DT[T.Control == "No"]
    if (nrow(C_rows) == 0 || nrow(T_rows) == 0) return(NULL)
    prefix_nonctx <- function(d, p) {
      cols <- setdiff(names(d), ctx)
      setnames(d, cols, paste0(p, ".", cols))
      d
    }
    C_pref <- prefix_nonctx(copy(C_rows), "C")
    T_pref <- prefix_nonctx(copy(T_rows), "T")
    pairs <- merge(C_pref, T_pref, by = ctx, allow.cartesian = TRUE)
    if ("C.T.Name" %in% names(pairs) && "T.T.Name" %in% names(pairs)) {
      pairs <- pairs[is.na(C.T.Name) | is.na(T.T.Name) | C.T.Name != T.T.Name]
    }
    list(pairs = pairs, ctx = ctx)
  }

  # 3 tiers of context, strict → loose
  tiers <- list(
    strict = CTX_KEYS,
    medium = c("B.Code","Site.ID","Time","Out.Subind","P.Product"),
    loose  = c("B.Code","Site.ID","Out.Subind","P.Product")
  )

  studies_with_pairs <- uniqueN(by_b[has_C & has_T, B.Code])
  result <- NULL
  used_tier <- NA_character_

  for (tier_nm in names(tiers)) {
    r <- pair_with_keys(DT, tiers[[tier_nm]])
    if (is.null(r)) next
    n_studies <- uniqueN(r$pairs$B.Code)
    log_msg(snap_tag, " tier=", tier_nm,
            " keys=(", paste(r$ctx, collapse=","), ")",
            "  pairs=", nrow(r$pairs), "  studies=", n_studies,
            "  / pairable=", studies_with_pairs)
    if (n_studies >= 0.7 * studies_with_pairs) {
      result <- r$pairs
      used_tier <- tier_nm
      break
    } else {
      result <- r$pairs
      used_tier <- tier_nm
    }
  }
  if (is.null(result) || nrow(result) == 0) {
    log_msg(snap_tag, " — pairing produced 0 rows")
    return(NULL)
  }

  result[, snap := snap_tag]
  log_msg(snap_tag, " FINAL pairing tier=", used_tier,
          "  comparisons=", nrow(result),
          "  studies=", uniqueN(result$B.Code))
  result
}

# =============================================================
# Step 4 — Run for all 4 snapshots, concatenate
# =============================================================
log_msg("\n=== Step 3/4: Harmonize each snapshot ===")

results <- lapply(names(snap_tables), function(k) {
  harmonize_snapshot(snap_tables[[k]], k)
})
names(results) <- names(snap_tables)
results <- results[!sapply(results, is.null)]

all_pairs <- rbindlist(results, use.names = TRUE, fill = TRUE)
log_msg("\nCombined: ", nrow(all_pairs), " rows, ", ncol(all_pairs),
        " cols, ", uniqueN(all_pairs$B.Code), " studies")

# =============================================================
# Step 5 — Sentinel cleanup (kill the 2085 bug)
# =============================================================
log_msg("\n=== Step 5: Sentinel cleanup ===")

year_cols <- grep("Year|Date|Start|End|Sample", names(all_pairs), value = TRUE)
# Don't run year-sentinel cleanup on season columns: they hold 1..4 season
# indices which fall under the "< 1900" rule and would be wrongly nulled.
year_cols <- setdiff(year_cols, grep("Season", year_cols, value = TRUE))
sentinel_log <- list()

for (cn in year_cols) {
  v <- all_pairs[[cn]]
  n_bad <- 0L

  if (is.numeric(v)) {
    bad <- !is.na(v) & (v %in% c(9999, 99999, 99998) | v > 2030 | v < 1900)
    n_bad <- sum(bad)
    if (n_bad > 0) all_pairs[bad, (cn) := NA_real_]

  } else if (inherits(v, "Date")) {
    y <- suppressWarnings(as.integer(format(v, "%Y")))
    bad <- !is.na(y) & (y > 2030 | y < 1900)
    n_bad <- sum(bad)
    if (n_bad > 0) all_pairs[bad, (cn) := as.Date(NA)]

  } else if (is.character(v)) {
    y <- suppressWarnings(as.numeric(v))
    bad_num <- !is.na(y) & (y %in% c(9999, 99999, 99998) | y > 2030 | y < 1900)
    junk <- grepl("year|^\\s*$|^NA$", v, ignore.case = TRUE) & !grepl("^[0-9]{4}$", v)
    bad <- bad_num | (junk & !is.na(v))
    n_bad <- sum(bad)
    if (n_bad > 0) all_pairs[bad, (cn) := NA_character_]
  }

  if (n_bad > 0) sentinel_log[[cn]] <- n_bad
}
if (length(sentinel_log) > 0) {
  for (cn in names(sentinel_log))
    log_msg("  ", cn, ": ", sentinel_log[[cn]], " sentinel cells cleared")
} else {
  log_msg("  no sentinel cells found")
}

# =============================================================
# Step 5b — Outcome ontology join (Pillar / Indicator / Subindicator)
# =============================================================
log_msg("\n=== Step 5b: Outcome ontology join ===")

ont_path <- "C:/Users/mlolita/OneDrive - CGIAR/Alliance-Agroecology Knowledge Hub - General/ERA/dataverse_files/03f. Outcome_Codes.tab"
if (file.exists(ont_path)) {
  out_codes <- fread(ont_path)
  ont_keep <- unique(out_codes[!is.na(Subindicator) & Subindicator != "",
                               .(Out.Subind = Subindicator,
                                 OutCodes__Indicator = Indicator,
                                 OutCodes__Pillar    = Pillar,
                                 OutCodes__Subpillar = Subpillar)])
  ont_keep <- ont_keep[, lapply(.SD, function(x) x[1]), by = Out.Subind]
  n_before <- nrow(all_pairs)
  all_pairs <- merge(all_pairs, ont_keep, by = "Out.Subind", all.x = TRUE)
  log_msg("  ontology rows: ", nrow(ont_keep),
          " | matched: ", sum(!is.na(all_pairs$OutCodes__Indicator)),
          " of ", n_before)
} else {
  log_msg("  WARNING: ", ont_path, " not found - out_indicator/out_pillar/out_subpillar will be NA")
  all_pairs[, OutCodes__Indicator := NA_character_]
  all_pairs[, OutCodes__Pillar    := NA_character_]
  all_pairs[, OutCodes__Subpillar := NA_character_]
}

# =============================================================
# Step 5c — Derived / formatted columns for FOMD spec
# =============================================================
log_msg("\n=== Step 5c: Derived columns ===")

# ── Normalize crop-system separators ──────────────────────────
# ERA uses inconsistent separators across columns:
#   R.All.Products → "-"  (e.g. "Maize-Wheat")
#   IN.Prods.All   → ".." (e.g. "Maize..Cowpea")
#   T.Comp         → ".." or "..." (e.g. "Maize..Sorghum")
#   V.Level.Name   → "..." (e.g. "H-311...XR-45")
#   Plant.Density  → "..." (e.g. "216666...307692")
# We standardize to "..." so crop_diversity, crop_variety, and
# crop_density all use the same separator and can be aligned.

# Normalize ".." (exactly 2 dots) to "..." and leave "..." as-is
norm_dots <- function(x) {
  ifelse(is.na(x) | x == "", x,
         gsub("(?<!\\.)\\.{2}(?!\\.)", "...", x, perl = TRUE))
}
# Normalize R.All.Products "-" between crops to "..."
# (crop names in ERA never contain hyphens; hyphens are only separators)
norm_dash <- function(x) {
  ifelse(is.na(x) | x == "", x,
         gsub("-", "...", x, fixed = TRUE))
}
# Count components in a "..."-separated string (0 if NA/empty)
count_parts <- function(x) {
  ifelse(is.na(x) | x == "", 0L,
         lengths(strsplit(x, "...", fixed = TRUE)))
}
# Pad a "..."-separated value so it has exactly n_target components.
# Missing positions are filled with "NA".
# If val is empty/NA and n_target > 0, returns "NA...NA...NA" etc.
pad_to_n <- function(val, n_target) {
  n_have <- count_parts(val)
  out <- val
  # Rows with content that need extra NA padding
  idx_need <- which(!is.na(n_target) & n_target > 1 & n_have > 0 & n_have < n_target)
  if (length(idx_need) > 0) {
    n_extra <- n_target[idx_need] - n_have[idx_need]
    pads <- vapply(n_extra, function(ne) paste(rep("NA", ne), collapse = "..."),
                   character(1))
    out[idx_need] <- paste0(out[idx_need], "...", pads)
  }
  # Rows with no content but n_target > 1  →  all NAs
  idx_empty <- which(!is.na(n_target) & n_target > 1 &
                     (is.na(val) | val == ""))
  if (length(idx_empty) > 0) {
    out[idx_empty] <- vapply(n_target[idx_empty],
                             function(nc) paste(rep("NA", nc), collapse = "..."),
                             character(1))
  }
  out
}

# NA-safe paste, ", " separator
mkcat <- function(...) {
  parts <- list(...); n <- length(parts[[1]])
  out <- rep("", n)
  for (p in parts) {
    pc <- ifelse(is.na(p) | p == "", "", as.character(p))
    out <- ifelse(out == "", pc,
                  ifelse(pc == "", out, paste(out, pc, sep = ", ")))
  }
  ifelse(out == "", NA_character_, out)
}
# NA-safe paste, ".." separator (FOMD trait/residue spec)
mkdot <- function(...) {
  parts <- list(...); n <- length(parts[[1]])
  out <- rep("", n)
  for (p in parts) {
    pc <- ifelse(is.na(p) | p == "", "", as.character(p))
    out <- ifelse(out == "", pc,
                  ifelse(pc == "", out, paste(out, pc, sep = "..")))
  }
  ifelse(out == "", NA_character_, out)
}
# "value(unit)" format
fmt_vu <- function(v, u) {
  v <- as.character(v); u <- as.character(u)
  ifelse(is.na(v) | v == "", NA_character_,
         ifelse(is.na(u) | u == "", v, paste0(v, "(", u, ")")))
}
# Coalesce strings: first non-NA / non-empty
coalesce_chr <- function(...) {
  parts <- list(...); n <- length(parts[[1]])
  out <- rep(NA_character_, n)
  for (p in parts) {
    pc <- as.character(p)
    sel <- is.na(out) & !is.na(pc) & pc != ""
    out[sel] <- pc[sel]
  }
  out
}
# Coalesce numeric
nc <- function(x) suppressWarnings(as.numeric(as.character(x)))
first_non_na_num <- function(...) {
  vs <- list(...); out <- rep(NA_real_, length(vs[[1]]))
  for (v in vs) {
    v <- nc(v); sel <- is.na(out) & !is.na(v); out[sel] <- v[sel]
  }
  out
}

# Ensure source columns exist (filled with NA when a snapshot lacks them)
ensure_col <- function(dt, cn, default = NA) {
  if (!(cn %in% names(dt))) dt[, (cn) := default]
}
needed_cols <- c(
  "C.Time.Season.Start","C.Time.Season.End",
  "C.Till.Level.Name","C.Till.Notes","T.Till.Level.Name","T.Till.Notes",
  "C.Till.T.Depth","T.Till.T.Depth",
  "C.Plant.Plant.Density","C.Plant.Plant.Density.Unit",
  "T.Plant.Plant.Density","T.Plant.Plant.Density.Unit",
  "C.AFT.AF.Tree","C.AFT.AF.Tree.N","C.AFT.AF.Tree.Unit",
  "T.AFT.AF.Tree","T.AFT.AF.Tree.N","T.AFT.AF.Tree.Unit",
  "C.V.Trait1","C.V.Trait2","C.V.Trait3",
  "T.V.Trait1","T.V.Trait2","T.V.Trait3",
  # Note: safe_join uses SINGLE dot as table-prefix separator (e.g. C.ResOut.P1).
  # The Herd.Out bridge inside harmonize_cc uses DOUBLE underscore (C.Herd__Herd.N)
  # so its post-prefixed columns coexist with the single-dot ones from regular joins.
  "C.ResOut.P1","C.ResOut.P2","C.ResOut.P3","C.ResOut.P4",
  "T.ResOut.P1","T.ResOut.P2","T.ResOut.P3","T.ResOut.P4",
  "C.WH.P1","C.WH.P2","C.WH.P3","C.WH.P4",
  "T.WH.P1","T.WH.P2","T.WH.P3","T.WH.P4",
  "C.IN.Prods.All","C.R.All.Products","T.IN.Prods.All","T.R.All.Products",
  # Herd.Out bridge keeps __ separator (set by harmonize_cc)
  "C.Herd__V.Product","T.Herd__V.Product",
  "C.Herd__V.Var","T.Herd__V.Var",
  "C.Herd__Herd.N","T.Herd__Herd.N",
  "C.Herd__Herd.Rep","T.Herd__Herd.Rep",
  "C.Herd__V.Animal.Practice","T.Herd__V.Animal.Practice",
  "C.V.Animal.Practice","T.V.Animal.Practice",
  "C.Final.Reps","T.Final.Reps","C.T.Reps","T.T.Reps",
  "C.ED.Reps","T.ED.Reps",
  "P.Product","C.V.Var","T.V.Var",
  # Plant.Out join: P.Prac.Prac is already in Data.Out so stays unprefixed
  "C.P.Prac.Prac","T.P.Prac.Prac",
  "C.P.Method","T.P.Method",                    # v5 — MH native P.Method (84% coverage)
  "C.PlantOut.P.Method","T.PlantOut.P.Method",
  # Int.Out / Rot.Out: I.Practice / R.Practice are in Data.Out (unprefixed)
  "C.I.Practice","T.I.Practice",
  "C.R.Practice","T.R.Practice",
  "C.R.Start.Season","T.R.Start.Season",
  "C.R.Residue.Codes.All","T.R.Residue.Codes.All",
  "C.R.Residues.All2","T.R.Residues.All2",
  "C.AF.Boundary","C.AF.Silvopasture","C.AF.Parklands","C.AF.Multistrata",
  "T.AF.Boundary","T.AF.Silvopasture","T.AF.Parklands","T.AF.Multistrata",
  # pH.Prac is in Data.Out (ie) but also added with pHOut prefix (mh)
  "C.pH.Prac","T.pH.Prac",
  "C.pHOut.pH.Prac","T.pHOut.pH.Prac",
  # H.Prac is in Data.Out via MT.Out
  "C.H.Prac","T.H.Prac",
  "C.PD.Harvest.Start","C.PD.Harvest.End","C.PD.Harvest.DAS",
  "T.PD.Harvest.Start","T.PD.Harvest.End","T.PD.Harvest.DAS",
  "C.PD.Plant.Start","C.PD.Plant.End",
  "T.PD.Plant.Start","T.PD.Plant.End",
  "C.Site.Loc.Type","T.Site.Loc.Type",
  "C.FertOut.F.Codes","T.FertOut.F.Codes",
  "C.FertOut.F.Amount","T.FertOut.F.Amount",
  "C.FertComp.F.Category","T.FertComp.F.Category",
  "C.F.NO","C.F.PO","C.F.KO","T.F.NO","T.F.PO","T.F.KO",
  "C.ResComp.M.OC","C.ResComp.M.OC.Unit",
  "C.ResComp.M.N","C.ResComp.M.N.Unit",
  "C.M.NO","T.M.NO",                            # v5 — Data.Out native M.NO for residues N coalesce
  "C.M.Unit","T.M.Unit",                        # v26 — unit paired with M.NO (kg/ha or % of Total) -> residues_N_unit
  "C.T.Residue.Prev","T.T.Residue.Prev",        # v26 — residue fate (removed/retained/mulched/incorporated/burned)
  "C.ResComp.M.P","C.ResComp.M.P.Unit",
  "C.ResComp.M.K","C.ResComp.M.K.Unit",
  "T.ResComp.M.OC","T.ResComp.M.OC.Unit",
  "T.ResComp.M.N","T.ResComp.M.N.Unit",
  "T.ResComp.M.P","T.ResComp.M.P.Unit",
  "T.ResComp.M.K","T.ResComp.M.K.Unit",
  # v14 — residue material amount + unit from the Res.Method join
  "C.Res.M.Amount","T.Res.M.Amount",
  "C.Res.M.Amt.Unit","T.Res.M.Amt.Unit",
  # v15 — irrigation strategy/method (code-stripped via clean_practice_codes)
  "C.I.Strategy","T.I.Strategy",
  "C.I.Method","T.I.Method",
  # v16 — outcome error type/value (var_metric cleaned + orphan-blanked)
  "C.ED.Error.Type","T.ED.Error.Type",
  "C.ED.Error","T.ED.Error",
  "C.Econ.Econ.Cat","T.Econ.Econ.Cat",
  "C.Econ.Econ.Var","T.Econ.Econ.Var",                # v4 — econ_inputs new source
  "C.EX.HPlot.Size","T.EX.HPlot.Size",
  "C.EX.Notes","T.EX.Notes",
  "C.ED.Sample.Start","C.ED.Sample.End",
  "T.ED.Sample.Start","T.ED.Sample.End",
  "C.ED.M.Year","T.ED.M.Year",                        # v4 — preserved for per-side out_year
  "C.Final.Start.Season","T.Final.Start.Season",
  "C.T.Animals","T.T.Animals",
  # v4 — new sources for tree diversity, fert subpractice combo, rotseq residues fate
  "C.AF.Tree","T.AF.Tree",                            # mh's unprefixed AF.Tree column
  "C.F.Rate.Pracs","C.F.Timing.Pracs",
  "C.F.Info.Pracs","C.F.Precision.Pracs",
  "T.F.Rate.Pracs","T.F.Timing.Pracs",
  "T.F.Info.Pracs","T.F.Precision.Pracs",
  "C.Fert.F.Category","T.Fert.F.Category",
  "C.Fert.F.Type","T.Fert.F.Type",
  "C.Fert.F.Unit","T.Fert.F.Unit",
  "C.Fert.F.Amount","T.Fert.F.Amount",
  # v13 — weed frequency/unit/method source cols (cleaned by blank_weed_zero)
  "C.W.Freq","T.W.Freq",
  "C.W.Freq.Time","T.W.Freq.Time",
  "C.W.Method","T.W.Method",
  # v13 — family-split fertilizer columns (from prep_fert_method)
  "C.Fert.F.InorgCategory","T.Fert.F.InorgCategory",
  "C.Fert.F.InorgType","T.Fert.F.InorgType",
  "C.Fert.F.InorgUnit","T.Fert.F.InorgUnit",
  "C.Fert.F.InorgAmount","T.Fert.F.InorgAmount",
  "C.Fert.F.OrgCategory","T.Fert.F.OrgCategory",
  "C.Fert.F.OrgType","T.Fert.F.OrgType",
  "C.Fert.F.OrgUnit","T.Fert.F.OrgUnit",
  "C.Fert.F.OrgAmount","T.Fert.F.OrgAmount",
  "C.RotSeq.R.Resid.Fate","T.RotSeq.R.Resid.Fate",    # crop_seq_residues_fate primary
  "C.Product","T.Product",                            # v4 — new C_product/T_product
  "C.Out.Agg.Stat","T.Out.Agg.Stat",                  # v4 — split into C/T
  "C.Out.Unit","T.Out.Unit",                          # v4 — diagnostic Out.Unit C==T
  "C.Out.Depth.Upper","T.Out.Depth.Upper",
  "C.Out.Depth.Lower","T.Out.Depth.Lower",
  # v5 — experiment duration (IE only)
  "C.Exp.Duration",
  "C.exp_start",                                        # v5 — IE experiment start year (97%)
  # v5 — time sources: Times.Out join (CC), Data.Out direct (IE), MT.Out (MH/SC)
  "C.Times.Time.Start.Year","T.Times.Time.Start.Year",
  "C.Times.Time.End.Year","T.Times.Time.End.Year",
  "C.Times.Time.Season","T.Times.Time.Season",
  "C.T.Start.Year","T.T.Start.Year",
  "C.T.Start.Season","T.T.Start.Season",
  "C.Time.Start.Year","T.Time.Start.Year",
  "C.Time.End.Year","T.Time.End.Year",
  # v5 — crop diversity: T.Comp (MH per-treatment composition)
  "C.T.Comp","T.T.Comp",
  # v5 — crop variety: V.Level.Name from MT.Out (multi-crop encoded)
  "C.V.Level.Name","T.V.Level.Name",
  # v5 — crop density: MH native Plant.Density from MT.Out
  "C.Plant.Density","C.Plant.Density.Unit",
  "T.Plant.Density","T.Plant.Density.Unit"
)
for (cn in needed_cols) ensure_col(all_pairs, cn, NA_character_)

# v5 — experiment-level start/end for proper duration
# MH/SC: earliest T.Start.Year and latest ED.M.Year per study (Lolita's request)
all_pairs[, .exp_start_study := NA_character_]
all_pairs[, .exp_end_study   := NA_character_]
all_pairs[snap %in% c("mh","sc"), .exp_start_study := {
  # Split ".." and "-" separated multi-year values (e.g. "2014..2015", "1939-2012")
  # then keep only plausible years (>=1900) to ignore month/season numbers like "-5"
  raw  <- unlist(strsplit(C.T.Start.Year, "..", fixed = TRUE))
  parts <- unlist(strsplit(raw, "-", fixed = TRUE))
  vals <- suppressWarnings(as.numeric(parts))
  vals <- vals[!is.na(vals) & vals >= 1900]
  s <- min(vals, na.rm = TRUE)
  if (is.infinite(s)) NA_character_ else as.character(s)
}, by = .(B.Code)]
all_pairs[snap %in% c("mh","sc"), .exp_end_study := {
  # Split ".." and "-" separated multi-year values (e.g. "2014..2015", "1939-2012")
  # keep only plausible years (>=1900); e.g. "2012-5" → 2012 (drops month 5)
  raw  <- unlist(strsplit(C.ED.M.Year, "..", fixed = TRUE))
  parts <- unlist(strsplit(raw, "-", fixed = TRUE))
  vals <- suppressWarnings(as.numeric(parts))
  vals <- vals[!is.na(vals) & vals >= 1900]
  e <- max(vals, na.rm = TRUE)
  if (is.infinite(e)) NA_character_ else as.character(e)
}, by = .(B.Code)]
# IE: back-calculate experiment start/end from Time.End.Year + Exp.Duration
# exp_start is unreliable (sometimes records measurement year, not experiment start)
# Anchor on Time.End.Year (last data year, reliable) and back-calculate start
all_pairs[, .ie_exp_start := NA_character_]
all_pairs[, .ie_exp_end   := NA_character_]
all_pairs[snap == "ie" & !is.na(C.Time.End.Year) & !is.na(C.Exp.Duration), `:=`(
  .ie_exp_start = {
    end_yr  <- suppressWarnings(as.numeric(C.Time.End.Year))
    dur_raw <- suppressWarnings(as.numeric(C.Exp.Duration))
    # Convert .1/.2 seasonal notation to actual years: .1→+0, .2→+0.5
    dur_frac <- round(dur_raw %% 1, 1)
    dur <- fifelse(dur_frac == 0.2, floor(dur_raw) + 0.5,
           fifelse(dur_frac == 0.1, floor(dur_raw),
                   dur_raw))
    has_half <- round(dur %% 1, 1) == 0.5
    # .5 duration: start = end - dur + 0.5 (always whole year)
    # whole duration: start = end - dur + 1 (inclusive counting)
    s <- fifelse(has_half, end_yr - dur + 0.5, end_yr - dur + 1)
    as.character(as.integer(s))
  },
  .ie_exp_end = {
    end_yr  <- suppressWarnings(as.numeric(C.Time.End.Year))
    dur_raw <- suppressWarnings(as.numeric(C.Exp.Duration))
    # Convert .1/.2 seasonal notation to actual years: .1→+0, .2→+0.5
    dur_frac <- round(dur_raw %% 1, 1)
    dur <- fifelse(dur_frac == 0.2, floor(dur_raw) + 0.5,
           fifelse(dur_frac == 0.1, floor(dur_raw),
                   dur_raw))
    has_half <- round(dur %% 1, 1) == 0.5
    # .5 duration → end year.2 (season 2); whole → end year as-is
    fifelse(has_half,
            paste0(as.integer(end_yr), ".2"),
            as.character(as.integer(end_yr)))
  }
)]

# --- Build derived columns ----------------------------------
# v5 — time_year_start  ←  experiment start year
# IE: back-calculated from Time.End.Year − Exp.Duration (avoids unreliable exp_start)
# CC: Times.Out; MH/SC: earliest T.Start.Year per study
all_pairs[, time_year_start_derived := coalesce_chr(
  .ie_exp_start,                # IE: back-calculated from end − duration
  C.Times.Time.Start.Year,      # CC: from Times.Out join
  .exp_start_study,             # MH/SC: min(T.Start.Year) per study
  C.exp_start,                  # IE fallback: exp_start column (when duration NA)
  C.Time.Start.Year,            # IE fallback: outcome period start
  C.T.Start.Year                # per-row fallback
)]
# v5 — time_year_end  ←  experiment end year
# IE: Time.End.Year with .2 suffix when duration has .5; CC: Times.Out; MH/SC: latest ED.M.Year
all_pairs[, time_year_end_derived := coalesce_chr(
  .ie_exp_end,                  # IE: Time.End.Year (+ .2 if duration has .5)
  C.Times.Time.End.Year,        # CC: from Times.Out join
  .exp_end_study,               # MH/SC: max(ED.M.Year) per study
  C.Time.End.Year,              # IE fallback: outcome period end
  C.ED.M.Year                   # per-row fallback: measurement year
)]
# Clean dash-separated year ranges/months in derived year fields
# e.g. "1939-2012" → "2012" (take latest year); "2012-5" → "2012" (drop month)
for (.col in c("time_year_start_derived", "time_year_end_derived")) {
  idx <- which(grepl("-", all_pairs[[.col]]))
  if (length(idx)) {
    all_pairs[idx, (.col) := vapply(get(.col), function(x) {
      parts <- suppressWarnings(as.numeric(unlist(strsplit(x, "-", fixed = TRUE))))
      parts <- parts[!is.na(parts) & parts >= 1900]
      if (length(parts) == 0L) return(NA_character_)
      # For start: take min; for end: take max
      if (grepl("start", .col)) as.character(min(parts)) else as.character(max(parts))
    }, character(1))]
  }
}
# v5 — time_season  ←  coalesce season sources; format as "start,end" (with NA if no end)
all_pairs[, time_season_start_col := coalesce_chr(
  C.Time.Season.Start,         # IE (71%)
  C.Times.Time.Season,         # CC: from Times.Out join
  C.T.Start.Season             # MH, SC: from MT.Out
)]
all_pairs[, time_season_derived := fifelse(
  !is.na(time_season_start_col),
  paste0(time_season_start_col, ",",
         fifelse(!is.na(C.Time.Season.End), C.Time.Season.End, "NA")),
  NA_character_
)]
# v5 — exp_duration  ←  total experiment span
# IE: Exp.Duration directly (exact experiment lifetime)
# Others: calculated from end − start, with seasonal decimal handling
# Season indicators in year values: .1 (season 1), .2, .3, .4
#   .1 → no fractional offset (beginning of year) → use whole-year path
#   .2/.3/.4 → +0.5 offset (mid-year or later) → use seasonal path
all_pairs[, exp_duration_derived := {
  s <- suppressWarnings(as.numeric(time_year_start_derived))
  e <- suppressWarnings(as.numeric(time_year_end_derived))
  s_frac <- round(s - floor(s), 2)
  e_frac <- round(e - floor(e), 2)
  # .1 stays at floor (beginning of year); .2/.3/.4 → floor + 0.5
  s_yr <- fifelse(s_frac > 0.15 & s_frac < 0.5, floor(s) + 0.5, floor(s))
  e_yr <- fifelse(e_frac > 0.15 & e_frac < 0.5, floor(e) + 0.5, floor(e))
  # Seasonal path only for .2+ fractions (not .1, which is whole-year)
  has_season <- (s_frac > 0.15 & s_frac < 0.5) |
                (e_frac > 0.15 & e_frac < 0.5)
  calc <- fifelse(has_season,
                  e_yr - s_yr,            # seasonal: simple difference
                  e_yr - s_yr + 1)        # whole years: inclusive (2016→2016 = 1)
  # IE: prefer Exp.Duration (exact experiment lifetime)
  # Convert .1/.2 seasonal notation to actual years: .1→+0, .2→+0.5
  ie_dur_raw <- suppressWarnings(as.numeric(C.Exp.Duration))
  ie_frac <- round(ie_dur_raw %% 1, 1)
  ie_dur <- fifelse(ie_frac == 0.2, floor(ie_dur_raw) + 0.5,
            fifelse(ie_frac == 0.1, floor(ie_dur_raw),
                    ie_dur_raw))
  fifelse(!is.na(ie_dur), ie_dur, calc)
}]
# Clean up temp columns
all_pairs[, c(".exp_start_study", ".exp_end_study", ".ie_exp_start", ".ie_exp_end") := NULL]
# Tillage raw description  ←  Level.Name + Notes
all_pairs[, C_till_raw_derived := mkcat(C.Till.Level.Name, C.Till.Notes)]
all_pairs[, T_till_raw_derived := mkcat(T.Till.Level.Name, T.Till.Notes)]
# Tillage depth  →  "value(cm)"
all_pairs[, C_till_depth_derived := fmt_vu(C.Till.T.Depth, "cm")]
all_pairs[, T_till_depth_derived := fmt_vu(T.Till.T.Depth, "cm")]
# =============================================================
# v6 — Crop & tree commodity columns (per-component, aligned)
# Replaces v5's positional "..." padding. Per row & side builds:
#   *_crop_diversity : crops in system order; "-" intercrop (simultaneous),
#                      "/" rotation (sequential), "-" nested in "/" for
#                      intercrop-within-rotation.
#   *_crop_variety   : variety per crop, matched via Var.Out (V.Product);
#                      multiple varieties of one crop joined with "*"; same
#                      order & separators as diversity; "NA" where absent.
#   *_crop_density   : value(unit) per crop; same order & separators; "NA" if absent.
#   *_tree_diversity : tree scientific names (AF.Trees), "-" separated.
#                      Mode A splits a composite AF.Level.Name; Mode B falls back
#                      to study-level trees only when the study never ties trees
#                      to a treatment row (no row-level AF.Level.Name anywhere).
#   *_tree_density   : value(unit) per tree; same order; "NA" if absent.
# =============================================================
# nn() defined in the helpers section (Step 3)
# split a ".."/"..."-joined string into trimmed non-empty parts
split_dots <- function(s) {
  if (length(s) != 1 || is.na(s) || !nzchar(trimws(s))) return(character(0))
  s <- gsub("\\.{3,}", "..", s)
  p <- trimws(strsplit(s, "..", fixed = TRUE)[[1]]); p[nzchar(p)]
}
# split R.All.Products: ".." in mh, "-" in ie
split_rprod <- function(s) {
  if (length(s) != 1 || is.na(s) || !nzchar(trimws(s))) return(character(0))
  if (grepl("..", s, fixed = TRUE)) return(split_dots(s))
  p <- trimws(strsplit(s, "-", fixed = TRUE)[[1]]); p[nzchar(p)]
}

# Per-snapshot lookup tables resolving crop/variety/density/tree by identity
build_resolvers <- function(Tab) {
  R <- list()
  if (!is.null(Tab$Var.Out)) {
    vo <- as.data.table(Tab$Var.Out)
    if (all(c("V.Product","V.Var") %in% names(vo)))
      R$crop2var <- vo[nn(V.Product) & nn(V.Var),
        .(vars = paste(unique(trimws(as.character(V.Var))), collapse = "*")),
        by = .(B.Code, crop = trimws(as.character(V.Product)))]
    tok <- list()
    if (all(c("V.Level.Name","V.Product") %in% names(vo)))
      tok[[length(tok)+1L]] <- vo[nn(V.Level.Name) & nn(V.Product),
        .(B.Code, token = trimws(as.character(V.Level.Name)), crop = trimws(as.character(V.Product)))]
    if (all(c("V.Var","V.Product") %in% names(vo)))
      tok[[length(tok)+1L]] <- vo[nn(V.Var) & nn(V.Product),
        .(B.Code, token = trimws(as.character(V.Var)), crop = trimws(as.character(V.Product)))]
    if (length(tok)) R$token2crop <- unique(rbindlist(tok))
  }
  dens <- NULL
  if (!is.null(Tab$Plant.Out)) {
    po <- as.data.table(Tab$Plant.Out)
    if (all(c("P.Product","Plant.Density") %in% names(po))) {            # mh-style: density on Plant.Out
      dens <- po[nn(P.Product) & !is.na(Plant.Density),
        .(B.Code, crop = trimws(as.character(P.Product)), d = Plant.Density,
          u = if ("Plant.Density.Unit" %in% names(po)) as.character(Plant.Density.Unit) else NA_character_)]
    } else if (!is.null(Tab$Plant.Method) &&
               all(c("P.Level.Name","P.Product") %in% names(po))) {      # ie-style: via P.Level.Name
      pm <- as.data.table(Tab$Plant.Method)
      if (all(c("P.Level.Name","Plant.Density") %in% names(pm)))
        dens <- merge(
          po[nn(P.Product), .(B.Code, P.Level.Name, crop = trimws(as.character(P.Product)))],
          pm[!is.na(Plant.Density), .(B.Code, P.Level.Name, d = Plant.Density,
              u = if ("Plant.Density.Unit" %in% names(pm)) as.character(Plant.Density.Unit) else NA_character_)],
          by = c("B.Code","P.Level.Name"))[, .(B.Code, crop, d, u)]
    }
  }
  if (!is.null(dens) && nrow(dens))
    R$crop2dens <- dens[, .(dens = fmt_vu(d[1], u[1])), by = .(B.Code, crop)]
  if (!is.null(Tab$AF.Trees) && nrow(Tab$AF.Trees) && "AF.Tree" %in% names(Tab$AF.Trees)) {
    at <- as.data.table(Tab$AF.Trees)[nn(AF.Tree)]
    if (nrow(at))
      R$tree_by_level <- at[, .(B.Code,
        aln = trimws(as.character(AF.Level.Name)),
        sp  = trimws(as.character(AF.Tree)),
        dv  = fmt_vu(if ("AF.Tree.N"    %in% names(at)) AF.Tree.N    else NA,
                     if ("AF.Tree.Unit" %in% names(at)) AF.Tree.Unit else NA))]
  }
  R
}

# vectorized canonicalizers: collapse 3+ dots → "..", then ".." → target sep
norm2    <- function(x) gsub("\\.{3,}", "..", x)
dots_to  <- function(x, to) gsub("..", to, norm2(x), fixed = TRUE)

# Build the five commodity strings for one side (C or T) of a snapshot subset.
# Set-based: build a canonical "/"-phase, "-"-crop structure string per row,
# explode to long, join variety/density maps, collapse back. No per-row loop
# for crops; only AF rows (a few thousand) use a small loop for tree Mode A/B.
build_commodity_side <- function(sub, side, R, af_rowlevel) {
  n <- nrow(sub)
  pf <- function(col) {
    nm <- paste0(side, ".", col)
    if (nm  %in% names(sub)) return(as.character(sub[[nm]]))
    if (col %in% names(sub)) return(as.character(sub[[col]]))
    rep(NA_character_, n)
  }
  bcode  <- as.character(sub$B.Code)
  inprod <- pf("IN.Prods.All"); rprod <- pf("R.All.Products")
  rseq   <- pf("R.Prod.Seq");   tcomp <- pf("T.Comp")
  pprod  <- pf("P.Product");    vlevel <- pf("V.Level.Name")
  afl    <- pf("AF.Level.Name"); aftree <- pf("AF.Tree")   # AF.Tree = mh/sc native species
  in_flag <- nn(pf("IN.Level.Name")); r_flag <- nn(pf("R.Level.Name"))

  # ---- canonical structure string per row (vectorized by mode) ----
  struct <- rep(NA_character_, n)
  m_nest  <- in_flag & r_flag & nn(rseq)
  m_inter <- !m_nest & in_flag & nn(inprod)
  m_rot   <- !m_nest & !m_inter & r_flag & nn(rprod)
  m_tcR   <- !m_nest & !m_inter & !m_rot & nn(tcomp) & r_flag
  m_tcI   <- !m_nest & !m_inter & !m_rot & !m_tcR & nn(tcomp)
  m_mono  <- !(m_nest | m_inter | m_rot | m_tcR | m_tcI)
  if (any(m_nest))  struct[m_nest]  <- gsub("***", "-", gsub("|||", "/", rseq[m_nest], fixed = TRUE), fixed = TRUE)
  if (any(m_inter)) struct[m_inter] <- dots_to(inprod[m_inter], "-")
  if (any(m_rot))   struct[m_rot]   <- ifelse(grepl("..", rprod[m_rot], fixed = TRUE),
                                              dots_to(rprod[m_rot], "/"),
                                              gsub("-", "/", rprod[m_rot], fixed = TRUE))
  if (any(m_tcR))   struct[m_tcR]   <- dots_to(tcomp[m_tcR], "/")
  if (any(m_tcI))   struct[m_tcI]   <- dots_to(tcomp[m_tcI], "-")
  if (any(m_mono))  struct[m_mono]  <- dots_to(pprod[m_mono], "-")   # composite mh → "-"; single unchanged

  div <- var <- den <- rep(NA_character_, n)
  keep <- which(nn(struct))
  if (length(keep)) {
    # explode struct → phases (split "/") → crops (split "-"), fully vectorized
    ph_list <- strsplit(struct[keep], "/", fixed = TRUE)
    L1 <- data.table(rowid = rep(keep, lengths(ph_list)),
                     pstr  = unlist(ph_list),
                     phase = sequence(lengths(ph_list)))
    cr_list <- strsplit(L1$pstr, "-", fixed = TRUE)
    CR <- data.table(rowid = rep(L1$rowid, lengths(cr_list)),
                     phase = rep(L1$phase, lengths(cr_list)),
                     ord   = sequence(lengths(cr_list)),
                     crop  = trimws(unlist(cr_list)))
    CR <- CR[nzchar(crop) & toupper(crop) != "NA"]
    CR[, B.Code := bcode[rowid]]

    # treatment-specific variety: explode V.Level.Name tokens → map token→crop → "*"-join
    rv <- data.table(rowid = integer(0), crop = character(0), vt = character(0))
    if (!is.null(R$token2crop)) {
      tvi <- keep[nn(vlevel[keep])]
      if (length(tvi)) {
        tk_list <- strsplit(norm2(vlevel[tvi]), "..", fixed = TRUE)
        TK <- data.table(rowid  = rep(tvi, lengths(tk_list)),
                         B.Code = rep(bcode[tvi], lengths(tk_list)),
                         token  = trimws(unlist(tk_list)))
        TK <- TK[nzchar(token)]
        TK <- merge(TK, R$token2crop, by = c("B.Code","token"), allow.cartesian = TRUE)
        if (nrow(TK)) rv <- TK[, .(vt = paste(unique(token), collapse = "*")), by = .(rowid, crop)]
      }
    }
    CR <- merge(CR, rv, by = c("rowid","crop"), all.x = TRUE)
    if (!is.null(R$crop2var))  CR <- merge(CR, R$crop2var,  by = c("B.Code","crop"), all.x = TRUE) else CR[, vars := NA_character_]
    if (!is.null(R$crop2dens)) CR <- merge(CR, R$crop2dens, by = c("B.Code","crop"), all.x = TRUE) else CR[, dens := NA_character_]
    # v8 — emit "crop(variety)" so the "-"/"/" crop separators never collide with
    # hyphens inside variety names (e.g. Maize(XIT-58*IT-85)-Cowpea(OP 652)).
    CR[, vstr := paste0(crop, "(", fifelse(nn(vt), vt, fifelse(nn(vars), vars, "NA")), ")")]
    CR[, dstr := fifelse(nn(dens), dens, "NA")]

    # collapse: within phase by "-" (ord), across phases by "/" (phase)
    setorder(CR, rowid, phase, ord)
    PH <- CR[, .(div = paste(crop, collapse = "-"),
                 var = paste(vstr, collapse = "-"),
                 den = paste(dstr, collapse = "-")), by = .(rowid, phase)]
    setorder(PH, rowid, phase)
    RW <- PH[, .(div = paste(div, collapse = "/"),
                 var = paste(var, collapse = "/"),
                 den = paste(den, collapse = "/")), by = rowid]
    div[RW$rowid] <- RW$div; var[RW$rowid] <- RW$var; den[RW$rowid] <- RW$den
  }

  # ---- trees (small loop over AF rows only) ----
  tdiv <- tden <- rep(NA_character_, n)
  tbl  <- R$tree_by_level
  tsplit <- if (!is.null(tbl)) split(tbl, by = "B.Code") else list()
  tstudies <- names(tsplit)
  need <- which((bcode %in% tstudies) | nn(aftree))
  for (i in need) {
    b <- bcode[i]; dtb <- tsplit[[b]]; rows <- NULL
    if (!is.null(dtb)) {
      if (nn(afl[i])) rows <- dtb[aln %in% c(afl[i], split_dots(afl[i]))]   # Mode A
      else if (!(b %in% af_rowlevel)) rows <- dtb                           # Mode B (study-wide only)
    }
    if (!is.null(rows) && nrow(rows)) {
      rows <- unique(rows, by = "sp")
      tdiv[i] <- paste(rows$sp, collapse = "-")
      tden[i] <- paste(ifelse(nn(rows$dv), rows$dv, "NA"), collapse = "-")
    } else if (nn(aftree[i])) {                  # mh/sc native AF.Tree (species only, no density)
      sp <- split_dots(aftree[i]); if (!length(sp)) sp <- trimws(aftree[i])
      sp <- unique(sp[nzchar(sp)])
      if (length(sp)) {
        tdiv[i] <- paste(sp, collapse = "-")
        tden[i] <- paste(rep("NA", length(sp)), collapse = "-")
      }
    }
  }
  list(div = div, var = var, den = den, tdiv = tdiv, tden = tden)
}

for (.cc in c("C_crop_div_derived","T_crop_div_derived",
              "C_crop_var_derived","T_crop_var_derived",
              "C_crop_dens_derived","T_crop_dens_derived",
              "C_tree_div_derived","T_tree_div_derived",
              "C_tree_dens_derived","T_tree_dens_derived"))
  all_pairs[, (.cc) := NA_character_]

for (.sp in unique(all_pairs$snap)) {
  .idx <- which(all_pairs$snap == .sp)
  if (!length(.idx) || is.null(snap_tables[[.sp]])) next
  .R   <- build_resolvers(snap_tables[[.sp]])
  .sub <- all_pairs[.idx]
  # studies that tie trees to a treatment row (so Mode B must NOT leak to controls)
  .afl_c <- if ("C.AF.Level.Name" %in% names(.sub)) nn(.sub$C.AF.Level.Name) else rep(FALSE, nrow(.sub))
  .afl_t <- if ("T.AF.Level.Name" %in% names(.sub)) nn(.sub$T.AF.Level.Name) else rep(FALSE, nrow(.sub))
  .af_rowlevel <- unique(as.character(.sub$B.Code)[.afl_c | .afl_t])
  for (.side in c("C","T")) {
    .r <- build_commodity_side(.sub, .side, .R, .af_rowlevel)
    set(all_pairs, .idx, paste0(.side, "_crop_div_derived"),  .r$div)
    set(all_pairs, .idx, paste0(.side, "_crop_var_derived"),  .r$var)
    set(all_pairs, .idx, paste0(.side, "_crop_dens_derived"), .r$den)
    set(all_pairs, .idx, paste0(.side, "_tree_div_derived"),  .r$tdiv)
    set(all_pairs, .idx, paste0(.side, "_tree_dens_derived"), .r$tden)
  }
  log_msg("  ", .sp, " commodity cols built (", length(.idx), " rows)")
}
# v6 — standing agroforestry-coverage diagnostic (so tree coverage is visible each run)
{
  .tc <- nn(all_pairs$C_tree_div_derived); .tt <- nn(all_pairs$T_tree_div_derived)
  log_msg("  agroforestry coverage: ", sum(.tc | .tt), " rows with tree species (",
          sum(.tc), " C, ", sum(.tt), " T), ",
          uniqueN(all_pairs$B.Code[.tc | .tt]), " studies")
  print(all_pairs[.tc | .tt, .(rows = .N, studies = uniqueN(B.Code)), by = snap][order(snap)])
}
# v28 — MERGE crops + trees into combined "plant" columns (Andrea: group crops &
#   trees in one section; rename crop_* -> plant_*, keep diversity/variety/density
#   for C and T). plant_diversity / plant_density list crops then trees, joined with
#   "-" (trees intercropped/associated with the crop), each component position-aligned.
#   plant_variety = crop varieties only (ERA trees have no variety). plant_arrangement
#   summarises layout from the separators (- intercrop, / rotation). Weeds are NOT
#   plant-species data in ERA (they live in the weeding-practice columns), so excluded.
# Merge crop + tree species into one plant list per row, deduping (species,density)
# PAIRS so a tree already present in crop_diversity isn't doubled, and density stays
# position-aligned with diversity. "-" separates species (intercrop join); "/" and
# "*" inside a token (rotation / multiple) are preserved.
.blank <- function(x) is.na(x) | trimws(x) == "" | toupper(trimws(x)) == "NA"
merge_plant_side <- function(divc, denc, divt, dent) {
  n <- length(divc); odiv <- rep(NA_character_, n); oden <- rep(NA_character_, n)
  todo <- which(!.blank(divc) | !.blank(divt))
  for (i in todo) {
    sp <- character(0); dn <- character(0)
    for (p in list(c(divc[i], denc[i]), c(divt[i], dent[i]))) {
      if (.blank(p[1])) next
      d <- trimws(strsplit(p[1], "-", fixed = TRUE)[[1]])
      e <- if (.blank(p[2])) character(0) else trimws(strsplit(p[2], "-", fixed = TRUE)[[1]])
      length(e) <- length(d); e[is.na(e)] <- ""
      sp <- c(sp, d); dn <- c(dn, e)
    }
    keep <- !duplicated(sp) & sp != ""
    if (!any(keep)) next
    odiv[i] <- paste(sp[keep], collapse = "-")
    dd <- dn[keep]; oden[i] <- if (all(dd == "" | toupper(dd) == "NA")) NA_character_ else paste(dd, collapse = "-")
  }
  list(div = odiv, den = oden)
}
for (.s in c("C","T")) {
  .m <- merge_plant_side(all_pairs[[paste0(.s,"_crop_div_derived")]],  all_pairs[[paste0(.s,"_crop_dens_derived")]],
                         all_pairs[[paste0(.s,"_tree_div_derived")]],  all_pairs[[paste0(.s,"_tree_dens_derived")]])
  .arr <- fcase(.blank(.m$div), NA_character_,
                grepl("/", .m$div) & grepl("-", .m$div), "Intercrop + Rotation",
                grepl("/", .m$div), "Rotation",
                grepl("-", .m$div), "Intercrop",
                default = "Sole")
  all_pairs[, (paste0(.s,"_plant_div_derived"))  := .m$div]
  all_pairs[, (paste0(.s,"_plant_dens_derived")) := .m$den]
  all_pairs[, (paste0(.s,"_plant_var_derived"))  := all_pairs[[paste0(.s,"_crop_var_derived")]]]
  all_pairs[, (paste0(.s,"_plant_arr_derived"))  := .arr]
}

# Varietal trait  →  "*"-separated (v6 — multiple traits use "*")
all_pairs[, C_vtrait_derived := norm_star(mkdot(C.V.Trait1, C.V.Trait2, C.V.Trait3))]
all_pairs[, T_vtrait_derived := norm_star(mkdot(T.V.Trait1, T.V.Trait2, T.V.Trait3))]
# Residues subpractice  →  paste(P1..P4); v14 — strip mh practice codes + "0" pad
all_pairs[, C_resp_derived := clean_practice_codes(mkdot(C.ResOut.P1, C.ResOut.P2,
                                     C.ResOut.P3, C.ResOut.P4))]
all_pairs[, T_resp_derived := clean_practice_codes(mkdot(T.ResOut.P1, T.ResOut.P2,
                                     T.ResOut.P3, T.ResOut.P4))]
# v14 — residue material amount: blank "0"/"0.00" no-application placeholders
all_pairs[, C_resmat_amt_clean := blank_zero_amount(C.Res.M.Amount)]
all_pairs[, T_resmat_amt_clean := blank_zero_amount(T.Res.M.Amount)]
# Water harvesting subpractice  →  "-"-separated
all_pairs[, C_wh_derived := clean_practice_codes(mkcat(C.WH.P1, C.WH.P2, C.WH.P3, C.WH.P4))]
all_pairs[, T_wh_derived := clean_practice_codes(mkcat(T.WH.P1, T.WH.P2, T.WH.P3, T.WH.P4))]
# v24 — postharvest/storage subpractice ← PO.Level.Name (storage structure, grain
# protectant). Was previously unmapped (__MISSING__); present in the mh snapshot.
for (.c in c("C.PO.Level.Name","T.PO.Level.Name")) if (!(.c %in% names(all_pairs))) all_pairs[, (.c) := NA_character_]
all_pairs[, C_postharv_sub_derived := clean_practice_codes(C.PO.Level.Name)]
all_pairs[, T_postharv_sub_derived := clean_practice_codes(T.PO.Level.Name)]
# Planting subpractice (clean)  →  coalesce(P.Prac.Prac, P.Method, PlantOut.P.Method)
# v5 — added P.Method as 2nd fallback: MH Data.Out has it natively at 84% coverage
all_pairs[, C_plant_sub_derived := coalesce_chr(C.P.Prac.Prac,
                                                 C.P.Method,
                                                 C.PlantOut.P.Method)]
all_pairs[, T_plant_sub_derived := coalesce_chr(T.P.Prac.Prac,
                                                 T.P.Method,
                                                 T.PlantOut.P.Method)]
# pH subpractice  →  coalesce(pH.Prac in Data.Out, pHOut.pH.Prac)
all_pairs[, C_ph_sub_derived := clean_practice_codes(coalesce_chr(C.pH.Prac, C.pHOut.pH.Prac))]
all_pairs[, T_ph_sub_derived := clean_practice_codes(coalesce_chr(T.pH.Prac, T.pHOut.pH.Prac))]
# v15 — irrigation subpractice + method carry ERA codes like "(b37)"/"(b53)"; strip
all_pairs[, C_irrig_strat_clean  := clean_practice_codes(C.I.Strategy)]
all_pairs[, T_irrig_strat_clean  := clean_practice_codes(T.I.Strategy)]
all_pairs[, C_irrig_method_clean := clean_practice_codes(C.I.Method)]
all_pairs[, T_irrig_method_clean := clean_practice_codes(T.I.Method)]
# Crop sequence start season — only Data.Out's R.Start.Season is available
all_pairs[, C_cropseq_season_derived := as.character(C.R.Start.Season)]
all_pairs[, T_cropseq_season_derived := as.character(T.R.Start.Season)]
# Crop sequence residues fate — TERMS ONLY (v6).
# R.Resid.Fate (Rot.Seq) is the term source ("Removed"/"Incorporated"/"Mulched
# (left on surface)"/"Retained..."/"Burned"/"Grazed"). The previous fallbacks
# R.Residue.Codes.All / R.Residues.All2 hold ERA practice CODES ("h35",
# "b27-b27.2", "b40.1-h35"), not terms, so they're dropped — code-only rows
# become NA rather than mixing codes into a term column.
all_pairs[, C_cropseq_resfate_derived := as.character(C.RotSeq.R.Resid.Fate)]
all_pairs[, T_cropseq_resfate_derived := as.character(T.RotSeq.R.Resid.Fate)]
# v9 — intercrop subpractice: label the sole-crop side "Monoculture" when the OTHER
# side is an intercrop. ERA's Int.Out has no monoculture category, so a sole-crop
# control just has a blank intercrop practice; this makes the natural intercrop-vs-
# monoculture contrast explicit. Only applied when the other side is truly an
# intercrop (its crop_diversity has "-" simultaneous crops, or it has an Int.Out
# practice), and only on a single-crop side whose own intercrop practice is blank.
for (.c in c("C.I.Practice","T.I.Practice")) if (!(.c %in% names(all_pairs))) all_pairs[, (.c) := NA_character_]
.is_inter <- function(sub, div) nn(sub) | grepl("-", as.character(div), fixed = TRUE)
.is_mono  <- function(div) { d <- as.character(div); nn(d) & !grepl("-", d, fixed = TRUE) & !grepl("/", d, fixed = TRUE) }
all_pairs[, C_intercrop_sub_derived := as.character(C.I.Practice)]
all_pairs[, T_intercrop_sub_derived := as.character(T.I.Practice)]
all_pairs[.is_mono(C_crop_div_derived) & .is_inter(T.I.Practice, T_crop_div_derived) &
          !nn(C_intercrop_sub_derived), C_intercrop_sub_derived := "Monoculture"]
all_pairs[.is_mono(T_crop_div_derived) & .is_inter(C.I.Practice, C_crop_div_derived) &
          !nn(T_intercrop_sub_derived), T_intercrop_sub_derived := "Monoculture"]
# v10 — crop-sequence subpractice: same idea for rotations. Label the continuous
# sole-crop control "Monoculture" (same term as the intercrop control) when the
# OTHER side is a rotation/sequence (its crop_diversity has "/" or it has an R.Practice).
for (.c in c("C.R.Practice","T.R.Practice")) if (!(.c %in% names(all_pairs))) all_pairs[, (.c) := NA_character_]
.is_rot <- function(sub, div) nn(sub) | grepl("/", as.character(div), fixed = TRUE)
all_pairs[, C_cropseq_sub_derived := as.character(C.R.Practice)]
all_pairs[, T_cropseq_sub_derived := as.character(T.R.Practice)]
all_pairs[.is_mono(C_crop_div_derived) & .is_rot(T.R.Practice, T_crop_div_derived) &
          !nn(C_cropseq_sub_derived), C_cropseq_sub_derived := "Monoculture"]
all_pairs[.is_mono(T_crop_div_derived) & .is_rot(C.R.Practice, C_crop_div_derived) &
          !nn(T_cropseq_sub_derived), T_cropseq_sub_derived := "Monoculture"]
# v6 — Crop diversity / variety / density are built by the per-component
#   commodity builder above (system-aware "-" / "/" separators, variety matched
#   per crop via Var.Out, density per crop via Plant.Out/Plant.Method).
# Animal diversity / breed  →  Herd preference for cc, fallback elsewhere
# v6 — study-level species fallback. In sc, some rows carry the breed (V.Var) but
# have P.Product = NA, so animal_diversity came out blank while breed was present
# (breed-but-no-species). Species is a study-level constant, so fill from the
# study's most-frequent P.Product (among its animal-domain rows) when the row's
# own species is blank — mirrors the study-level reps recovery.
sp_map <- all_pairs[grepl("Animal", as.character(C.Product.Type)) & nn(P.Product),
                    .N, by = .(B.Code, P.Product)][order(-N),
                    .(study_species = P.Product[1]), by = B.Code]
all_pairs[, study_species := NA_character_]
all_pairs[sp_map, study_species := i.study_species, on = "B.Code"]
# v6 — multiple animal species are joined with "*" (ERA stores them as ".."/"***")
all_pairs[, C_anim_div_derived   := norm_star(coalesce_chr(C.Herd__V.Product, P.Product, study_species))]
all_pairs[, T_anim_div_derived   := norm_star(coalesce_chr(T.Herd__V.Product, P.Product, study_species))]
all_pairs[, study_species := NULL]
# v6 — all multi-value animal fields use "*" (ERA stores ".."/"..."/"***")
# v8 — emit "animal(breed)" (like crop variety), e.g. Cattle(Holstein*Friesian)
all_pairs[, C_anim_breed_derived := {
  br <- norm_star(coalesce_chr(C.Herd__V.Var, C.V.Var))
  fifelse(nn(br), paste0(fifelse(nn(C_anim_div_derived), C_anim_div_derived, "NA"),
                         "(", br, ")"), NA_character_)
}]
all_pairs[, T_anim_breed_derived := {
  br <- norm_star(coalesce_chr(T.Herd__V.Var, T.V.Var))
  fifelse(nn(br), paste0(fifelse(nn(T_anim_div_derived), T_anim_div_derived, "NA"),
                         "(", br, ")"), NA_character_)
}]
# v6 — product name: normalize multi-value separator to "*" (was "..")
all_pairs[, C_product_derived := norm_star(C.Product)]
all_pairs[, T_product_derived := norm_star(T.Product)]
# v6 — varietal-crop block + shared V.Type: normalize multi-value separators
# ("..", "...", "***") to "*" via derived columns, leaving "-" and "/" inside
# variety names untouched. Source columns may be absent in some snapshots, so guard.
varstar_map <- list(
  C_varcrop_raw_derived = "C.V.Level.Name",     T_varcrop_raw_derived = "T.V.Level.Name",
  C_varcrop_var_derived = "C.V.Var",            T_varcrop_var_derived = "T.V.Var",
  C_varcrop_sub_derived = "C.V.Crop.Practice",  T_varcrop_sub_derived = "T.V.Crop.Practice",
  C_vtype_star_derived  = "C.V.Type",           T_vtype_star_derived  = "T.V.Type",
  varcrop_name_derived  = "P.Product"
)
for (.nm in names(varstar_map)) {
  .src <- varstar_map[[.nm]]
  set(all_pairs, j = .nm,
      value = if (.src %in% names(all_pairs)) norm_star(all_pairs[[.src]]) else NA_character_)
}
# v8 — varietal_crop_variety as "crop(variety)" (crop = varietal crop name)
all_pairs[, C_varcrop_var_derived := fifelse(nn(C_varcrop_var_derived),
  paste0(fifelse(nn(varcrop_name_derived), varcrop_name_derived, "NA"), "(", C_varcrop_var_derived, ")"),
  NA_character_)]
all_pairs[, T_varcrop_var_derived := fifelse(nn(T_varcrop_var_derived),
  paste0(fifelse(nn(varcrop_name_derived), varcrop_name_derived, "NA"), "(", T_varcrop_var_derived, ")"),
  NA_character_)]
# Varietal animal subpractice (Herd or Var) — "*" separated
all_pairs[, C_var_anim_sub_derived := norm_star(coalesce_chr(C.Herd__V.Animal.Practice,
                                                    C.V.Animal.Practice))]
all_pairs[, T_var_anim_sub_derived := norm_star(coalesce_chr(T.Herd__V.Animal.Practice,
                                                    T.V.Animal.Practice))]
# Sample size  →  coalesce(Final.Reps, T.Reps, MT.Out T.Reps, Herd.Rep, ED.Reps)
# v6 — sanity-bound EACH source before coalescing: ERA's Final.Reps/T.Reps
# contain year-like data-entry errors (e.g. 1999, 2070) that the year-sentinel
# cleanup doesn't touch (Reps columns aren't matched). Replicate counts are
# small positive integers; null anything <1 or >500 so a bad value falls through
# to the next good source instead of poisoning the row.
samp_clean <- function(x) { x <- nc(x); x[!is.na(x) & (x < 1 | x > 500)] <- NA_real_; x }

# v6 — study-level reps fallback. ERA often stores the replicate count only at
# treatment/herd/design level (MT.Out.T.Reps; Int.Out.IN.Reps; Rot.Out.R.Reps;
# Herd.Out.Herd.Rep via the cc Herd bridge), never flattened into Data.Out.
# Matching by T.Name is unreliable (cc Data.Out appends "||group"; mh uses
# composites), and replicate count is a study-level design constant — so take the
# most-frequent valid value per B.Code and use it ONLY as a last-resort fallback
# (after the row-level C/T reps), matched on B.Code alone.
build_reps_map <- function(Tab) {
  grab <- function(dt, col) {
    if (is.null(dt) || !all(c("B.Code", col) %in% names(dt))) return(NULL)
    x <- as.data.table(dt)[, .(B.Code, reps = samp_clean(get(col)))][!is.na(reps)]
    if (nrow(x)) x else NULL
  }
  vals <- list(grab(Tab$MT.Out,   "T.Reps"),
               grab(Tab$Int.Out,  "IN.Reps"),
               grab(Tab$Rot.Out,  "R.Reps"),
               grab(Tab$Herd.Out, "Herd.Rep"))   # cc livestock reps, study-level
  vals <- Filter(Negate(is.null), vals)
  if (!length(vals)) return(NULL)
  # most frequent valid reps per study (ties -> first)
  rbindlist(vals)[, .N, by = .(B.Code, reps)][order(B.Code, -N)][, .(reps = reps[1]), by = B.Code]
}

all_pairs[, study_reps := NA_real_]
for (.sp in unique(all_pairs$snap)) {
  rmap <- build_reps_map(snap_tables[[.sp]])
  if (is.null(rmap)) next
  ix <- which(all_pairs$snap == .sp)
  q  <- data.table(B.Code = all_pairs$B.Code[ix])
  set(all_pairs, ix, "study_reps", rmap[q, on = "B.Code", reps])
  log_msg("  ", .sp, " study-level reps map: ", nrow(rmap), " studies")
}

all_pairs[, C_samp_derived := first_non_na_num(samp_clean(C.Final.Reps), samp_clean(C.T.Reps),
                                                samp_clean(C.Herd__Herd.Rep), samp_clean(C.ED.Reps), study_reps)]
all_pairs[, T_samp_derived := first_non_na_num(samp_clean(T.Final.Reps), samp_clean(T.T.Reps),
                                                samp_clean(T.Herd__Herd.Rep), samp_clean(T.ED.Reps), study_reps)]
# v6 — outcome subindicator unit: coalesce C/T (the unit is shared per outcome, so
# a NA on the control side is filled from the treatment side — recovers sc/cc gaps).
all_pairs[, out_subind_unit_derived := coalesce_chr(C.Out.Unit, T.Out.Unit)]
# v7 — country: study-level fallback. Country is recorded in Site.Out but is
# sometimes not linked to Data.Out rows (Site.ID join gap), leaving country blank.
# Country is a study-level attribute, so fill from the study's modal Site.Out
# country (by B.Code) when the row-level C/T country is blank.
for (.c in c("C.Country","T.Country")) if (!(.c %in% names(all_pairs))) all_pairs[, (.c) := NA_character_]
all_pairs[, .study_country := NA_character_]
for (.sp in unique(all_pairs$snap)) {
  Tab <- snap_tables[[.sp]]
  if (is.null(Tab) || is.null(Tab$Site.Out)) next
  so <- as.data.table(Tab$Site.Out)
  if (!all(c("B.Code","Country") %in% names(so))) next
  cmap <- so[nn(Country), .N, by = .(B.Code, Country)][order(-N),
             .(country = Country[1]), by = B.Code]
  if (!nrow(cmap)) next
  ix <- which(all_pairs$snap == .sp)
  q  <- data.table(B.Code = all_pairs$B.Code[ix])
  set(all_pairs, ix, ".study_country", cmap[q, on = "B.Code", country])
}
all_pairs[, country_derived := coalesce_chr(C.Country, T.Country, .study_country)]
all_pairs[, .study_country := NULL]
# Agroforestry subpractice  →  combination of the four AF practice flags.
# v11 — the AF.Level.Name fallback (used for mh/sc, which lack the flag columns)
# was injecting TREE NAMES / level codes (Atriplex, G.Robusta, "ll", "Base"...).
# Keep that fallback ONLY when AF.Level.Name is a recognized agroforestry practice
# (Silvopasture, Hedgerows, Agrosilvopastoral, Parkland, Alley, Boundary, Fence,
# Grazing, Multistrata, Windbreak, Woodlot, Homegarden, Shade); drop tree names.
.af_prac_re <- "Silvopastur|Agrosilvopastoral|Hedgerow|Fence|Parkland|Scattered Tree|Alley|Boundary|Multistrata|Grazing|Windbreak|Shelterbelt|Woodlot|Home ?garden|Shade|Fallow"
af_practice_only <- function(x) {
  x <- as.character(x)
  fifelse(nn(x) & grepl(.af_prac_re, x, ignore.case = TRUE), x, NA_character_)
}
# v12 — AF.Multistrata's value is literally "Yes"; verified it's the ONLY flag that
# is ever "Yes", so map its presence to the practice name "Multistrata".
all_pairs[, C_agrof_sub_derived := coalesce_chr(
  mkcat(C.AF.Boundary, C.AF.Silvopasture, C.AF.Parklands,
        fifelse(nn(C.AF.Multistrata), "Multistrata", NA_character_)),
  af_practice_only(C.AF.Level.Name))]
all_pairs[, T_agrof_sub_derived := coalesce_chr(
  mkcat(T.AF.Boundary, T.AF.Silvopasture, T.AF.Parklands,
        fifelse(nn(T.AF.Multistrata), "Multistrata", NA_character_)),
  af_practice_only(T.AF.Level.Name))]
# v17 — (1) drop non-practice junk that leaks in from the flag columns
# ("2012", "Early maturity", rotation labels) by keeping only values that match
# the agroforestry-practice whitelist ("Fallow" etc. are kept). (2) Label the
# treeless control "Monoculture" when the OTHER side has an agroforestry
# practice — mirrors the intercrop control. The !nn() guard only fills blanks,
# so "Natural or Bare Fallow" and any real practice are preserved.
all_pairs[, C_agrof_sub_derived := af_practice_only(C_agrof_sub_derived)]
all_pairs[, T_agrof_sub_derived := af_practice_only(T_agrof_sub_derived)]
all_pairs[!nn(C_agrof_sub_derived) & nn(T_agrof_sub_derived), C_agrof_sub_derived := "Monoculture"]
all_pairs[!nn(T_agrof_sub_derived) & nn(C_agrof_sub_derived), T_agrof_sub_derived := "Monoculture"]
# v5 — Residues N  =  coalesce(ResComp.M.N from join, M.NO from Data.Out)
# Recovers N data that was lost when v4 switched from M.NO to ResComp.M.N only
all_pairs[, C_resN_derived := coalesce_chr(C.ResComp.M.N, C.M.NO)]
all_pairs[, T_resN_derived := coalesce_chr(T.ResComp.M.N, T.M.NO)]
# v26 — residue N UNIT: use ResComp.M.N.Unit when N came from ResComp; otherwise
#   M.Unit (the unit paired with Data.Out's M.NO, e.g. kg/ha or % of Total).
#   Resolves report_residues_N_unit (N value present from M.NO but unit blank).
for (.c in c("C.M.Unit","T.M.Unit")) if (!(.c %in% names(all_pairs))) all_pairs[, (.c) := NA_character_]
all_pairs[, C_resN_unit_derived := fifelse(nn(C.ResComp.M.N), as.character(C.ResComp.M.N.Unit),
                                  fifelse(nn(C.M.NO), as.character(C.M.Unit), NA_character_))]
all_pairs[, T_resN_unit_derived := fifelse(nn(T.ResComp.M.N), as.character(T.ResComp.M.N.Unit),
                                  fifelse(nn(T.M.NO), as.character(T.M.Unit), NA_character_))]
# v27/v28 — residue management: use ERA's "fate" field (T.Residue.Prev), mapped
#   onto the EXISTING subpractice vocabulary (no new categories), to (a) FILL blank
#   residues_subpractice, and (b) REFINE the generic "Crop Residue Unresolved"
#   family when the fate is a more-specific category (Removed/Mulch/Incorporated/
#   Burnt/Grazed) — this corrects e.g. NN0003's removed-vs-retained contrast that
#   Res.Out coded generically. Single, unambiguous fates only; multi-fate combos
#   ("Removed...Mulched") and "Unspecified"/"Retained" leave the existing value.
for (.c in c("C.T.Residue.Prev","T.T.Residue.Prev")) if (!(.c %in% names(all_pairs))) all_pairs[, (.c) := NA_character_]
map_res_fate <- function(x) {
  x <- trimws(as.character(x)); o <- rep(NA_character_, length(x))
  o[x == "Removed"]        <- "Crop Residues Removed"
  o[grepl("^Retained", x)] <- "Crop Residue Unresolved (Unspecified)"
  o[grepl("^Mulched",  x)] <- "Mulch (Unspecified Plants)"
  o[x == "Incorporated"]   <- "Crop Residue Incorporation (Unspecified)"
  o[x == "Burned"]         <- "Crop Residues Burnt"
  o[x == "Grazed"]         <- "Crop Residues Grazed"
  o
}
.spec <- function(m) nn(m) & !grepl("Crop Residue Unresolved", m)   # fate maps to a SPECIFIC category
all_pairs[, .cfate := map_res_fate(C.T.Residue.Prev)]
all_pairs[, .tfate := map_res_fate(T.T.Residue.Prev)]
# (a) fill blanks
all_pairs[!nn(C_resp_derived) & nn(.cfate), C_resp_derived := .cfate]
all_pairs[!nn(T_resp_derived) & nn(.tfate), T_resp_derived := .tfate]
# (b) refine generic "Crop Residue Unresolved" -> specific fate category
all_pairs[grepl("Crop Residue Unresolved", C_resp_derived) & .spec(.cfate), C_resp_derived := .cfate]
all_pairs[grepl("Crop Residue Unresolved", T_resp_derived) & .spec(.tfate), T_resp_derived := .tfate]
all_pairs[, c(".cfate", ".tfate") := NULL]
# v13 — fert_subpractice now reads F.Category directly (see fomd_map); the old
#   F.Rate/Timing/Info/Precision.Pracs combo (C/T_fert_sub_derived) was almost
#   always empty and has been removed.
# v13 — strip mh's "0" missing-data sentinel from weed frequency / unit / method
#   (see blank_weed_zero). Identical for C and T.
all_pairs[, C_weed_freq_clean      := blank_weed_zero(C.W.Freq)]
all_pairs[, T_weed_freq_clean      := blank_weed_zero(T.W.Freq)]
all_pairs[, C_weed_frequnit_clean  := blank_weed_zero(C.W.Freq.Time)]
all_pairs[, T_weed_frequnit_clean  := blank_weed_zero(T.W.Freq.Time)]
all_pairs[, C_weed_method_clean    := blank_weed_zero(C.W.Method)]
all_pairs[, T_weed_method_clean    := blank_weed_zero(T.W.Method)]
# v4 — out_exp_plot_size  =  domain-aware coalesce
#   crops/biodiversity → m² harvested (C.EX.HPlot.Size)
#   cc livestock       → animals per herd (C.Herd__Herd.N, via Herd.Out bridge)
#   mh/sc livestock    → animals per replicate (C.T.Animals)
all_pairs[, out_exp_plot_size_derived := first_non_na_num(
  C.EX.HPlot.Size, C.Herd__Herd.N, C.T.Animals)]
# Companion unit column: "m2" for plant rows, "head" for animal rows
all_pairs[, out_exp_plot_size_unit_derived := fifelse(
  grepl("Animal", as.character(C.Product.Type)) & !is.na(out_exp_plot_size_derived),
  "head",
  fifelse(!is.na(C.EX.HPlot.Size), "m2", NA_character_))]
# Constants (one mean per row, ERA stores only means)
all_pairs[, out_metric_const := "mean"]
# v16 — outcome error-type: clean dirty labels, then blank ORPHAN labels (a
#   metric with no error value to describe). value-without-metric left untouched.
all_pairs[, C_out_varmetric_clean := clean_var_metric(C.ED.Error.Type)]
all_pairs[, T_out_varmetric_clean := clean_var_metric(T.ED.Error.Type)]
all_pairs[is.na(C.ED.Error) | trimws(as.character(C.ED.Error)) == "", C_out_varmetric_clean := NA_character_]
all_pairs[is.na(T.ED.Error) | trimws(as.character(T.ED.Error)) == "", T_out_varmetric_clean := NA_character_]

log_msg("  derived columns added: ", paste(grep("_derived$", names(all_pairs),
                                                value = TRUE), collapse = ", "))

# =============================================================
# Step 5d — Verification diagnostics (reviewer-asked checks)
# =============================================================
log_msg("\n=== Step 5d: Verification diagnostics ===")

vdiff <- function(a, b) {
  a <- as.character(a); b <- as.character(b)
  ok <- !is.na(a) & !is.na(b)
  sum(ok & a != b)
}
if (all(c("C.Site.Key","T.Site.Key") %in% names(all_pairs))) {
  log_msg("  Site.Key C!=T rows: ",
          vdiff(all_pairs$C.Site.Key, all_pairs$T.Site.Key))
}
if (all(c("C.Out.Depth.Upper","T.Out.Depth.Upper") %in% names(all_pairs))) {
  log_msg("  Out.Depth.Upper C!=T rows: ",
          vdiff(all_pairs$C.Out.Depth.Upper, all_pairs$T.Out.Depth.Upper))
  log_msg("  Out.Depth.Lower C!=T rows: ",
          vdiff(all_pairs$C.Out.Depth.Lower, all_pairs$T.Out.Depth.Lower))
}
if (all(c("C.ED.Sample.Start","T.ED.Sample.Start") %in% names(all_pairs))) {
  log_msg("  ED.Sample.Start C!=T rows: ",
          vdiff(all_pairs$C.ED.Sample.Start, all_pairs$T.ED.Sample.Start))
  log_msg("  ED.Sample.End   C!=T rows: ",
          vdiff(all_pairs$C.ED.Sample.End,   all_pairs$T.ED.Sample.End))
}
log_msg("  ResComp M.N non-NA (ie/mh source): ",
        sum(!is.na(all_pairs$C.ResComp.M.N) | !is.na(all_pairs$T.ResComp.M.N)))
# v4 — Reviewer-requested diagnostics:
#   Out.Unit C!=T  (motivates collapsing to single out_subindicator_unit)
#   EX.Notes / EX.HPlot.Size C!=T  (motivates merging C/T → single out_exp_design / _plot_size)
if (all(c("C.Out.Unit","T.Out.Unit") %in% names(all_pairs))) {
  log_msg("  Out.Unit  C!=T rows: ",
          vdiff(all_pairs$C.Out.Unit, all_pairs$T.Out.Unit))
}
if (all(c("C.EX.Notes","T.EX.Notes") %in% names(all_pairs))) {
  log_msg("  EX.Notes  C!=T rows: ",
          vdiff(all_pairs$C.EX.Notes, all_pairs$T.EX.Notes))
}
if (all(c("C.EX.HPlot.Size","T.EX.HPlot.Size") %in% names(all_pairs))) {
  log_msg("  EX.HPlot.Size C!=T rows: ",
          vdiff(all_pairs$C.EX.HPlot.Size, all_pairs$T.EX.HPlot.Size))
}

# =============================================================
# Step 6 — FOMD column map
# =============================================================
log_msg("\n=== Step 6: Apply FOMD mapping ===")

# Map: FOMD name → ERA source column in `all_pairs`.
# When a field is shared between C and T, we point to the C-side copy.
fomd_map <- c(
  # ───── Bibliographic ─────
  study_id            = "B.Code",
  authors             = "C.B.Author.Last",
  title               = "__MISSING__title",          # v4 — NEW: ERA Pub.Out has no title column
  year                = "C.B.Date",
  journal             = "C.B.Journal",
  doi                 = "C.B.DOI",
  # ───── Location ─────
  country             = "country_derived",   # v7 — coalesce(C.Country, T.Country, study-level Site.Out)
  country_ISO         = "C.ISO.3166.1.alpha.3",
  site_type           = "C.Site.Type",
  site_id             = "Site.ID",
  site_admin          = "C.Site.Admin",
  site_agg            = "C.Site.Agg",
  site_latlong_type   = "__MISSING__site_latlong_type",  # v6 — column kept but blanked: Site.Loc.Type is the wrong field
  site_latitude       = "C.Site.LatD",
  site_longitude      = "C.Site.LonD",
  site_buffer         = "C.Buffer.Manual",
  site_key            = "C.Site.Key",
  # ───── Experiment details / time ─────
  exp_design          = "C.EX.Design",
  exp_plot_size       = "C.EX.Plot.Size",
  exp_field_size      = "__MISSING__exp_field_size",
  exp_duration        = "exp_duration_derived",       # v5 — coalesce(Exp.Duration, end−start+1)
  time_raw            = "__MISSING__time_raw",
  time_year_start     = "time_year_start_derived",    # v5 — coalesce(IE/CC/MH/SC sources)
  time_year_end       = "time_year_end_derived",      # v5 — coalesce(IE/CC Times, MH ED.M.Year)
  time_season         = "time_season_derived",        # v5 — improved: coalesce start sources + ",NA"
  # ───── Practice description / system type ─────
  # NOTE: C.T.Name / T.T.Name = ERA's single "T.Name" column after C/T pairing.
  # Controls (T.Control='Yes') provide C.T.Name; treatments provide T.T.Name.
  C_subpractice_description_raw = "C.T.Name",
  T_subpractice_description_raw = "T.T.Name",
  C_system_type       = "__MISSING__C_system_type",   # v5 — removed per Lolita's review
  T_system_type       = "__MISSING__T_system_type",   # v5 — removed per Lolita's review
  # ───── Commodity — plants (crops + trees merged; v28) ─────
  # Andrea: group crops & trees in one section. plant_diversity/density list crops
  # then trees ("-"-joined, position-aligned); plant_variety = crop varieties only
  # (ERA trees have no variety); plant_arrangement = layout summary. Weeds stay in
  # the weeding-practice columns (not plant-species data in ERA).
  C_plant_diversity   = "C_plant_div_derived",
  C_plant_variety     = "C_plant_var_derived",
  C_plant_density     = "C_plant_dens_derived",
  C_plant_arrangement = "C_plant_arr_derived",
  T_plant_diversity   = "T_plant_div_derived",
  T_plant_variety     = "T_plant_var_derived",
  T_plant_density     = "T_plant_dens_derived",
  T_plant_arrangement = "T_plant_arr_derived",
  # ───── Commodity — animals ─────
  C_animal_diversity  = "C_anim_div_derived",
  C_animal_breed      = "C_anim_breed_derived",
  C_animal_density    = "__MISSING__C_animal_density",
  T_animal_diversity  = "T_anim_div_derived",
  T_animal_breed      = "T_anim_breed_derived",
  T_animal_density    = "__MISSING__T_animal_density",
  # ───── Tillage ─────
  C_tillage_subpractice_raw = "C_till_raw_derived",
  C_tillage_subpractice     = "C.Till.Practice",
  C_tillage_method          = "C.Till.T.Method",
  C_tillage_method_other    = "C.Till.Till.Other",
  C_tillage_depth           = "C_till_depth_derived",
  C_tillage_frequency       = "C.Till.T.Freq",
  T_tillage_subpractice_raw = "T_till_raw_derived",
  T_tillage_subpractice     = "T.Till.Practice",
  T_tillage_method          = "T.Till.T.Method",
  T_tillage_method_other    = "T.Till.Till.Other",
  T_tillage_depth           = "T_till_depth_derived",
  T_tillage_frequency       = "T.Till.T.Freq",
  # ───── Planting ─────
  C_planting_subpractice_raw = "C.P.Level.Name",
  C_planting_subpractice     = "C_plant_sub_derived",
  C_planting_method          = "C.Plant.Plant.Method",
  C_planting_date_start      = "C.PD.Plant.Start",
  C_planting_date_end        = "C.PD.Plant.End",
  T_planting_subpractice_raw = "T.P.Level.Name",
  T_planting_subpractice     = "T_plant_sub_derived",
  T_planting_method          = "T.Plant.Plant.Method",
  T_planting_date_start      = "T.PD.Plant.Start",
  T_planting_date_end        = "T.PD.Plant.End",
  # ───── Improved crop varieties ─────  (v6 — "*" separators via norm_star)
  C_varietal_crop_subpractice_raw = "C_varcrop_raw_derived",
  C_varietal_crop_name            = "varcrop_name_derived",
  C_varietal_crop_variety         = "C_varcrop_var_derived",
  C_varietal_crop_subpractice     = "C_varcrop_sub_derived",
  C_varietal_crop_type            = "C_vtype_star_derived",
  C_varietal_crop_trait           = "C_vtrait_derived",
  T_varietal_crop_subpractice_raw = "T_varcrop_raw_derived",
  T_varietal_crop_name            = "varcrop_name_derived",
  T_varietal_crop_variety         = "T_varcrop_var_derived",
  T_varietal_crop_subpractice     = "T_varcrop_sub_derived",
  T_varietal_crop_type            = "T_vtype_star_derived",
  T_varietal_crop_trait           = "T_vtrait_derived",
  # ───── Improved animal varieties ─────
  C_varietal_animal_breed         = "C_anim_breed_derived",
  C_varietal_animal_subpractice   = "C_var_anim_sub_derived",
  C_varietal_animal_type          = "C_vtype_star_derived",   # v6 — "*" separator
  T_varietal_animal_breed         = "T_anim_breed_derived",
  T_varietal_animal_subpractice   = "T_var_anim_sub_derived",
  T_varietal_animal_type          = "T_vtype_star_derived",   # v6 — "*" separator
  # ───── Intercropping ─────
  C_intercrop_subpractice_raw = "C.IN.Level.Name",
  C_intercrop_subpractice     = "C_intercrop_sub_derived",   # v9 — "Monoculture" when control is sole crop vs intercrop
  C_intercrop_design          = "__MISSING__C_intercrop_design",
  C_intercrop_pattern         = "__MISSING__C_intercrop_pattern",
  C_intercrop_start_year      = "C.IN.Start.Year",
  C_intercrop_start_season    = "C.IN.Start.Season",
  C_intercrop_residues_fate   = "C.IN.Residue.Fate",
  T_intercrop_subpractice_raw = "T.IN.Level.Name",
  T_intercrop_subpractice     = "T_intercrop_sub_derived",   # v9 — "Monoculture" when control is sole crop vs intercrop
  T_intercrop_design          = "__MISSING__T_intercrop_design",
  T_intercrop_pattern         = "__MISSING__T_intercrop_pattern",
  T_intercrop_start_year      = "T.IN.Start.Year",
  T_intercrop_start_season    = "T.IN.Start.Season",
  T_intercrop_residues_fate   = "T.IN.Residue.Fate",
  # ───── Crop sequence (rotation) ─────
  C_crop_seq_subpractice_raw = "C.R.Level.Name",
  C_crop_seq_subpractice     = "C_cropseq_sub_derived",   # v10 — "Monoculture" when control is continuous sole crop vs rotation
  C_crop_seq_start_year      = "C.R.Start.Year",
  C_crop_seq_start_season    = "C_cropseq_season_derived",
  C_crop_seq_residues_fate   = "C_cropseq_resfate_derived",
  T_crop_seq_subpractice_raw = "T.R.Level.Name",
  T_crop_seq_subpractice     = "T_cropseq_sub_derived",   # v10 — "Monoculture" when control is continuous sole crop vs rotation
  T_crop_seq_start_year      = "T.R.Start.Year",
  T_crop_seq_start_season    = "T_cropseq_season_derived",
  T_crop_seq_residues_fate   = "T_cropseq_resfate_derived",
  # ───── Agroforestry ─────
  C_agrof_subpractice_raw            = "C.AF.Level.Name",
  C_agrof_subpractice                = "C_agrof_sub_derived",
  C_agrof_shade_mean_min_max         = "__MISSING__C_agrof_shade",
  C_agrof_canopy_height_mean_min_max = "__MISSING__C_agrof_canopy",
  C_agrof_dhb_mean_min_max           = "__MISSING__C_agrof_dhb",
  T_agrof_subpractice_raw            = "T.AF.Level.Name",
  T_agrof_subpractice                = "T_agrof_sub_derived",
  T_agrof_shade_mean_min_max         = "__MISSING__T_agrof_shade",
  T_agrof_canopy_height_mean_min_max = "__MISSING__T_agrof_canopy",
  T_agrof_dhb_mean_min_max           = "__MISSING__T_agrof_dhb",
  # ───── Fertilizer — C side ─────
  # v13 — subpractice = F.Category (family); inorganic/organic blocks split by
  #   family at the source (prep_fert_method). Inorganic = Inorganic +
  #   MicroNutrient; Organic = Manure/Compost/Biochar/Organic_Other/Ash/Biosolid.
  C_fert_subpractice_raw     = "C.F.Level.Name",
  C_fert_subpractice         = "C.Fert.F.Category",
  C_fert_inorganic_category  = "C.Fert.F.InorgCategory",
  C_fert_inorganic_type      = "C.Fert.F.InorgType",
  C_fert_inorganic_unit      = "C.Fert.F.InorgUnit",
  C_fert_inorganic_amount    = "C.Fert.F.InorgAmount",
  C_fert_inorganicNPK_unit   = "C.F.I.Unit",
  C_fert_inorganicN          = "C.F.NI",
  C_fert_inorganicP          = "C.F.PI",
  C_fert_inorganicK          = "C.F.KI",
  C_fert_inorganicP2O5       = "C.F.P2O5",
  C_fert_inorganicK2O        = "C.F.K2O",
  C_fert_organic_category    = "C.Fert.F.OrgCategory",
  C_fert_organic_type        = "C.Fert.F.OrgType",
  C_fert_organic_unit        = "C.Fert.F.OrgUnit",
  C_fert_organic_amount      = "C.Fert.F.OrgAmount",
  C_fert_organicNPK_unit     = "C.F.O.Unit",
  C_fert_organicN            = "C.F.NO",
  C_fert_organicP            = "C.F.PO",
  C_fert_organicK            = "C.F.KO",
  C_fert_organic_source      = "C.Fert.F.Source",
  # ───── Fertilizer — T side ─────  (identical logic to C side, treatment row)
  T_fert_subpractice_raw     = "T.F.Level.Name",
  T_fert_subpractice         = "T.Fert.F.Category",
  T_fert_inorganic_category  = "T.Fert.F.InorgCategory",
  T_fert_inorganic_type      = "T.Fert.F.InorgType",
  T_fert_inorganic_unit      = "T.Fert.F.InorgUnit",
  T_fert_inorganic_amount    = "T.Fert.F.InorgAmount",
  T_fert_inorganicNPK_unit   = "T.F.I.Unit",
  T_fert_inorganicN          = "T.F.NI",
  T_fert_inorganicP          = "T.F.PI",
  T_fert_inorganicK          = "T.F.KI",
  T_fert_inorganicP2O5       = "T.F.P2O5",
  T_fert_inorganicK2O        = "T.F.K2O",
  T_fert_organic_category    = "T.Fert.F.OrgCategory",
  T_fert_organic_type        = "T.Fert.F.OrgType",
  T_fert_organic_unit        = "T.Fert.F.OrgUnit",
  T_fert_organic_amount      = "T.Fert.F.OrgAmount",
  T_fert_organicNPK_unit     = "T.F.O.Unit",
  T_fert_organicN            = "T.F.NO",
  T_fert_organicP            = "T.F.PO",
  T_fert_organicK            = "T.F.KO",
  T_fert_organic_source      = "T.Fert.F.Source",
  # ───── Weeding ─────
  C_weed_method_raw      = "C.W.Level.Name",
  C_weed_method          = "C_weed_method_clean",      # v13 — "0" sentinel -> NA
  C_weed_frequency_unit  = "C_weed_frequnit_clean",    # v13 — "0" sentinel -> NA
  C_weed_frequency       = "C_weed_freq_clean",        # v13 — "0" sentinel -> NA
  T_weed_method_raw      = "T.W.Level.Name",
  T_weed_method          = "T_weed_method_clean",      # v13 — "0" sentinel -> NA
  T_weed_frequency_unit  = "T_weed_frequnit_clean",    # v13 — "0" sentinel -> NA
  T_weed_frequency       = "T_weed_freq_clean",        # v13 — "0" sentinel -> NA
  # ───── Chemicals ─────
  C_chem_subpractice_raw = "C.C.Level.Name",
  C_chem_subpractice     = "C.Chems.C.Type",
  C_chem_name            = "C.Chems.C.Name",
  C_chem_amount_unit     = "C.Chems.C.Unit",
  C_chem_amount          = "C.Chems.C.Amount",
  T_chem_subpractice_raw = "T.C.Level.Name",
  T_chem_subpractice     = "T.Chems.C.Type",
  T_chem_name            = "T.Chems.C.Name",
  T_chem_amount_unit     = "T.Chems.C.Unit",
  T_chem_amount          = "T.Chems.C.Amount",
  # ───── Residues — C side ─────
  C_residues_subpractice_raw   = "C.M.Level.Name",
  C_residues_subpractice       = "C_resp_derived",
  # v4 — renamed CO → OC (Lolita revised the spelling)
  C_residues_OC_unit           = "C.ResComp.M.OC.Unit",
  C_residues_OC                = "C.ResComp.M.OC",
  C_residues_N_unit            = "C_resN_unit_derived",   # v26 — coalesce ResComp.M.N.Unit / M.Unit
  C_residues_N                 = "C_resN_derived",         # v5 — coalesce(ResComp.M.N, M.NO)
  C_residues_P_unit            = "C.ResComp.M.P.Unit",
  C_residues_P                 = "C.ResComp.M.P",
  C_residues_K_unit            = "C.ResComp.M.K.Unit",
  C_residues_K                 = "C.ResComp.M.K",
  C_residues_tree              = "C.Res.M.Tree",
  C_residues_material          = "C.Res.M.Material",
  C_residues_processing        = "C.Res.M.Process",
  C_residues_material_source   = "C.Res.M.Source",
  C_residues_material_unit     = "C.Res.M.Amt.Unit",    # v14/v15 — was C.M.Unit (Data.Out, ~empty)
  C_residues_material_amount   = "C_resmat_amt_clean",  # v14 — "0" amounts blanked
  # ───── Residues — T side ─────
  T_residues_subpractice_raw   = "T.M.Level.Name",
  T_residues_subpractice       = "T_resp_derived",
  # v4 — renamed CO → OC
  T_residues_OC_unit           = "T.ResComp.M.OC.Unit",
  T_residues_OC                = "T.ResComp.M.OC",
  T_residues_N_unit            = "T_resN_unit_derived",   # v26 — coalesce ResComp.M.N.Unit / M.Unit
  T_residues_N                 = "T_resN_derived",         # v5 — coalesce(ResComp.M.N, M.NO)
  T_residues_P_unit            = "T.ResComp.M.P.Unit",
  T_residues_P                 = "T.ResComp.M.P",
  T_residues_K_unit            = "T.ResComp.M.K.Unit",
  T_residues_K                 = "T.ResComp.M.K",
  T_residues_tree              = "T.Res.M.Tree",
  T_residues_material          = "T.Res.M.Material",
  T_residues_processing        = "T.Res.M.Process",
  T_residues_material_source   = "T.Res.M.Source",
  T_residues_material_unit     = "T.Res.M.Amt.Unit",    # v14/v15 — was T.M.Unit (Data.Out, ~empty)
  T_residues_material_amount   = "T_resmat_amt_clean",  # v14 — "0" amounts blanked
  # ───── pH amendment ─────
  C_ph_subpractice_raw     = "C.pH.Level.Name",
  C_ph_subpractice         = "C_ph_sub_derived",
  C_ph_material_applied    = "C.pH.pH.Material",
  C_ph_material_unit       = "C.pH.pH.Unit",
  C_ph_material_amount     = "C.pH.pH.Amount",
  T_ph_subpractice_raw     = "T.pH.Level.Name",
  T_ph_subpractice         = "T_ph_sub_derived",
  T_ph_material_applied    = "T.pH.pH.Material",
  T_ph_material_unit       = "T.pH.pH.Unit",
  T_ph_material_amount     = "T.pH.pH.Amount",
  # ───── Irrigation ─────
  C_irrig_subpractice_raw  = "C.I.Level.Name",
  C_irrig_subpractice      = "C_irrig_strat_clean",   # v15 — codes stripped
  C_irrig_method           = "C_irrig_method_clean",  # v15 — codes stripped
  C_irrig_date_start       = "C.Irrig.I.Date.Start",
  C_irrig_date_end         = "C.Irrig.I.Date.End",
  C_irrig_water_unit       = "C.Irrig.I.Unit",
  C_irrig_water_amount     = "C.Irrig.I.Amount",
  C_irrig_water_type       = "C.Irrig.I.Water.Type",
  T_irrig_subpractice_raw  = "T.I.Level.Name",
  T_irrig_subpractice      = "T_irrig_strat_clean",   # v15 — codes stripped
  T_irrig_method           = "T_irrig_method_clean",  # v15 — codes stripped
  T_irrig_date_start       = "T.Irrig.I.Date.Start",
  T_irrig_date_end         = "T.Irrig.I.Date.End",
  T_irrig_water_unit       = "T.Irrig.I.Unit",
  T_irrig_water_amount     = "T.Irrig.I.Amount",
  T_irrig_water_type       = "T.Irrig.I.Water.Type",
  # ───── Water harvesting ─────
  C_watharv_subpractice_raw = "C.WH.Level.Name",
  C_watharv_subpractice     = "C_wh_derived",
  T_watharv_subpractice_raw = "T.WH.Level.Name",
  T_watharv_subpractice     = "T_wh_derived",
  # ───── Harvest ─────
  C_harvest_subpractice_raw     = "C.H.Level.Name",
  C_harvest_subpractice         = "C.H.Prac",
  C_harvest_date_start          = "C.PD.Harvest.Start",
  C_harvest_date_end            = "C.PD.Harvest.End",
  C_harvest_days_after_planting = "C.PD.Harvest.DAS",
  T_harvest_subpractice_raw     = "T.H.Level.Name",
  T_harvest_subpractice         = "T.H.Prac",
  T_harvest_date_start          = "T.PD.Harvest.Start",
  T_harvest_date_end            = "T.PD.Harvest.End",
  T_harvest_days_after_planting = "T.PD.Harvest.DAS",
  # ───── Post-harvest (all MISSING from ERA) ─────
  C_postharvest_subpractice        = "C_postharv_sub_derived",   # v24 ← PO.Level.Name
  C_postharvest_date_start_end     = "__MISSING__C_postharvest_dates",
  C_postharvest_days_after_storage = "__MISSING__C_postharvest_days",
  T_postharvest_subpractice        = "T_postharv_sub_derived",   # v24 ← PO.Level.Name
  T_postharvest_date_start_end     = "__MISSING__T_postharvest_dates",
  T_postharvest_days_after_storage = "__MISSING__T_postharvest_days",
  # ───── Landscape (all MISSING from ERA) ─────
  C_land_structure_subpractice_raw = "__MISSING__C_land_struct_raw",
  C_land_structure_subpractice     = "__MISSING__C_land_struct_sub",
  C_land_structure_function        = "__MISSING__C_land_struct_func",
  C_land_structure_origin          = "__MISSING__C_land_struct_orig",
  C_land_structure_manage          = "__MISSING__C_land_struct_man",
  T_land_structure_subpractice_raw = "__MISSING__T_land_struct_raw",
  T_land_structure_subpractice     = "__MISSING__T_land_struct_sub",
  T_land_structure_function        = "__MISSING__T_land_struct_func",
  T_land_structure_origin          = "__MISSING__T_land_struct_orig",
  T_land_structure_manage          = "__MISSING__T_land_struct_man",
  # ───── Outcome experimental design ─────
  # v4 — merged C/T → single (Lolita: these are experiment-level, not treatment-level)
  out_exp_design         = "C.EX.Notes",
  out_exp_plot_size      = "out_exp_plot_size_derived",        # v4 — domain-aware: m² for crops, animal headcount for livestock
  out_exp_plot_size_unit = "out_exp_plot_size_unit_derived",   # v4 — NEW: "m2" or "head"
  # ───── Product outcome ─────
  C_product_component  = "ED.Product.Comp",
  C_product            = "C_product_derived",        # v6 — multi-product separator "*" (was "..")
  C_product_type       = "C.Product.Type",
  C_product_subtype    = "C.Product.Subtype",
  C_product_simple     = "C.Product.Simple",
  C_econ_inputs        = "C.Econ.Econ.Var",          # v4 — switched to Econ.Var (the "Item" column)
  T_product_component  = "ED.Product.Comp",
  T_product            = "T_product_derived",        # v6 — multi-product separator "*" (was "..")
  T_product_type       = "T.Product.Type",
  T_product_subtype    = "T.Product.Subtype",
  T_product_simple     = "T.Product.Simple",
  T_econ_inputs        = "T.Econ.Econ.Var",          # v4 — switched to Econ.Var
  bio_func_group       = "__MISSING__bio_func_group",
  bio_ground_ref       = "__MISSING__bio_ground_ref",
  # ───── Outcome ─────
  out_subindicator     = "Out.Subind",
  out_indicator        = "OutCodes__Indicator",
  out_subpillar        = "OutCodes__Subpillar",      # v4 — NEW (ontology join extended)
  out_pillar           = "OutCodes__Pillar",
  out_subindicator_unit = "out_subind_unit_derived",   # v6 — coalesce(C.Out.Unit, T.Out.Unit)
  # v4 — soil depths split per-side so Lolita can audit C vs T mismatches
  C_out_soil_depth_u   = "C.Out.Depth.Upper",
  T_out_soil_depth_u   = "T.Out.Depth.Upper",
  C_out_soil_depth_l   = "C.Out.Depth.Lower",
  T_out_soil_depth_l   = "T.Out.Depth.Lower",
  # ───── Outcome value ─────
  C_out_metric         = "out_metric_const",
  C_out_value          = "C.ED.Mean.T",
  C_out_var_metric     = "C_out_varmetric_clean",   # v16 — cleaned + orphan labels blanked
  C_out_var_value      = "C.ED.Error",
  C_out_sample_size    = "C_samp_derived",
  C_data_location      = "C.ED.Data.Loc",
  T_out_metric         = "out_metric_const",
  T_out_value          = "T.ED.Mean.T",
  T_out_var_metric     = "T_out_varmetric_clean",   # v16 — cleaned + orphan labels blanked
  T_out_var_value      = "T.ED.Error",
  T_out_sample_size    = "T_samp_derived",
  T_data_location      = "T.ED.Data.Loc",
  # ───── Outcome time ─────  (v4 — all per-side now)
  C_out_agg_stat       = "C.Out.Agg.Stat",
  T_out_agg_stat       = "T.Out.Agg.Stat",
  C_out_year           = "C.ED.M.Year",              # v4 — sourced from ED.M.Year (preserved via copy)
  T_out_year           = "T.ED.M.Year",
  C_out_year_start     = "C.ED.Sample.Start",
  T_out_year_start     = "T.ED.Sample.Start",
  C_out_year_end       = "C.ED.Sample.End",
  T_out_year_end       = "T.ED.Sample.End",
  C_out_season_start   = "C.Final.Start.Season",
  T_out_season_start   = "T.Final.Start.Season",
  out_season_end       = "__MISSING__out_season_end",
  # ───── Provenance ─────
  era_snapshot         = "snap",
  era_domain           = "C.Product.Type"   # "Plant" = crop, "Animal" = livestock
)

# Build the FOMD output.
# CRITICAL: we deep-copy each source vector. Multiple FOMD columns may map to
# the same source (e.g. C_crop_diversity and C_animal_diversity both pull from
# P.Product). Without a copy, the columns share underlying memory and a `:=`
# update to one (such as the domain mask below) silently nulls the others.
fomd_out <- data.table(.tmp = seq_len(nrow(all_pairs)))
missing_src <- character()

for (fomd_name in names(fomd_map)) {
  src <- fomd_map[[fomd_name]]
  if (src %in% names(all_pairs)) {
    # `[]` on a vector returns an independent copy; safer than direct assignment
    set(fomd_out, j = fomd_name, value = all_pairs[[src]][])
  } else {
    set(fomd_out, j = fomd_name, value = NA)
    missing_src <- c(missing_src, sprintf("%s ← %s", fomd_name, src))
  }
}
fomd_out[, .tmp := NULL]
fomd_out[, effect_size_id := .I]
setcolorder(fomd_out, c("effect_size_id", setdiff(names(fomd_out), "effect_size_id")))

log_msg("FOMD output: ", nrow(fomd_out), " rows, ", ncol(fomd_out), " columns, ",
        uniqueN(fomd_out$study_id), " unique studies")
if (length(missing_src) > 0) {
  log_msg("Missing source columns (these FOMD fields are NA):")
  for (m in missing_src) log_msg("  ", m)
}

# ─────────────────────────────────────────────────────────────
# Step 6b — Domain mask: separate crop vs livestock content
# Rows where era_domain == "Animal" have their crop_* columns nulled
# (the source values like "Cattle"/"Zebu" belong in animal_* columns,
# which are already populated from the same sources).
# Rows where era_domain == "Plant" have their animal_* columns nulled.
# Rows with era_domain NA (rare; mostly CC) keep both for inspection.
# ─────────────────────────────────────────────────────────────
crop_cols <- c(
  # plant (crops + trees merged) diversity/variety/density/arrangement  (v28)
  "C_plant_diversity","T_plant_diversity",
  "C_plant_variety","T_plant_variety",
  "C_plant_density","T_plant_density",
  "C_plant_arrangement","T_plant_arrangement",
  # varietal-crop block
  "C_varietal_crop_subpractice_raw","T_varietal_crop_subpractice_raw",
  "C_varietal_crop_name","T_varietal_crop_name",
  "C_varietal_crop_variety","T_varietal_crop_variety",
  "C_varietal_crop_subpractice","T_varietal_crop_subpractice",
  "C_varietal_crop_type","T_varietal_crop_type",
  "C_varietal_crop_trait","T_varietal_crop_trait"
)
animal_cols <- c(
  # animal diversity/breed/density
  "C_animal_diversity","T_animal_diversity",
  "C_animal_breed","T_animal_breed",
  "C_animal_density","T_animal_density",
  # varietal-animal block
  "C_varietal_animal_breed","T_varietal_animal_breed",
  "C_varietal_animal_subpractice","T_varietal_animal_subpractice",
  "C_varietal_animal_type","T_varietal_animal_type"
)
crop_cols   <- intersect(crop_cols,   names(fomd_out))
animal_cols <- intersect(animal_cols, names(fomd_out))

dom <- fomd_out$era_domain
# Treat "Non-product" (soil OC etc., crop-side outcomes without a yield product) as Plant.
# Treat empty-string and composite types containing "Animal" as Animal.
is_animal <- !is.na(dom) & grepl("Animal", dom)
is_plant  <- !is.na(dom) & (dom == "Plant" | dom == "Non-product" |
                            (grepl("Plant", dom) & !grepl("Animal", dom)))

# Null crop columns for animal rows
for (cc in crop_cols)   fomd_out[is_animal, (cc) := NA]
# Null animal columns for crop rows
for (ac in animal_cols) fomd_out[is_plant,  (ac) := NA]

# Also force CC rows (livestock by definition; era_domain may be NA there)
# to behave like Animal so we don't leak crop fields
is_cc <- fomd_out$era_snapshot == "cc" & !is.na(fomd_out$era_snapshot)
for (cc in crop_cols)   fomd_out[is_cc & !is_plant, (cc) := NA]
# And ensure CC era_domain is tagged "Animal" for downstream consistency
fomd_out[is_cc & is.na(era_domain), era_domain := "Animal"]

log_msg("Domain mask applied: ",
        sum(is_plant),  " Plant rows (animal_* nulled), ",
        sum(is_animal), " Animal rows (crop_* nulled), ",
        sum(is.na(dom)), " unknown.")

# v28 — fill empty C/T_product with the animal species on livestock rows. ERA
# records only the species for many livestock studies, so product is blank while
# animal_diversity carries the species. Fill BLANKS only, on animal rows only;
# never touch plant rows or existing products, and skip the "Not Found" placeholder.
.is_anim_row <- is_animal | (is_cc & !is_plant)
.real_sp <- function(x) nn(x) & trimws(as.character(x)) != "Not Found"
.nfill_c <- sum(.is_anim_row & !nn(fomd_out$C_product) & .real_sp(fomd_out$C_animal_diversity))
fomd_out[.is_anim_row & !nn(C_product) & .real_sp(C_animal_diversity), C_product := C_animal_diversity]
fomd_out[.is_anim_row & !nn(T_product) & .real_sp(T_animal_diversity), T_product := T_animal_diversity]
log_msg("Animal product fill: ", .nfill_c, " blank C_product rows set from animal species.")

# v18 — drop redundant duplicate components within each aligned value group
# (doubling re-introduced by wildcard expansion / C-T pairing re-aggregation).
ALIGN_OUT_GROUPS <- list(
  c("C_fert_inorganic_type","C_fert_inorganic_unit","C_fert_inorganic_amount"),
  c("T_fert_inorganic_type","T_fert_inorganic_unit","T_fert_inorganic_amount"),
  c("C_fert_organic_type","C_fert_organic_unit","C_fert_organic_amount"),
  c("T_fert_organic_type","T_fert_organic_unit","T_fert_organic_amount"),
  c("C_residues_N","C_residues_N_unit","C_residues_P","C_residues_P_unit",
    "C_residues_K","C_residues_K_unit","C_residues_OC","C_residues_OC_unit"),
  c("T_residues_N","T_residues_N_unit","T_residues_P","T_residues_P_unit",
    "T_residues_K","T_residues_K_unit","T_residues_OC","T_residues_OC_unit"),
  c("C_residues_material","C_residues_material_amount","C_residues_material_unit"),
  c("T_residues_material","T_residues_material_amount","T_residues_material_unit"),
  c("C_chem_name","C_chem_amount","C_chem_amount_unit"),
  c("T_chem_name","T_chem_amount","T_chem_amount_unit"),
  c("C_weed_frequency","C_weed_frequency_unit"),
  c("T_weed_frequency","T_weed_frequency_unit"),
  c("C_ph_material_applied","C_ph_material_amount","C_ph_material_unit"),
  c("T_ph_material_applied","T_ph_material_amount","T_ph_material_unit"),
  c("C_irrig_water_amount","C_irrig_water_unit"),
  c("T_irrig_water_amount","T_irrig_water_unit")
)
# v25 — pad chemical name/amount/unit to equal token counts so the three lists
# line up 1:1 (blank placeholder where the source has no amount/unit for a
# chemical). Addresses report_CT_chem_name_amount_unit. Run BEFORE dedup so the
# now-equal-count cells can also have exact-duplicate components collapsed.
pad_aligned_group(fomd_out, c("C_chem_name","C_chem_amount","C_chem_amount_unit"))
pad_aligned_group(fomd_out, c("T_chem_name","T_chem_amount","T_chem_amount_unit"))
# v31 — same positional-alignment pad for inorganic & organic fertiliser type/amount/unit
# (report_CT_fert_inorganic: type present but amounts/units missing for some fertilisers).
pad_aligned_group(fomd_out, c("C_fert_inorganic_type","C_fert_inorganic_amount","C_fert_inorganic_unit"))
pad_aligned_group(fomd_out, c("T_fert_inorganic_type","T_fert_inorganic_amount","T_fert_inorganic_unit"))
pad_aligned_group(fomd_out, c("C_fert_organic_type","C_fert_organic_amount","C_fert_organic_unit"))
pad_aligned_group(fomd_out, c("T_fert_organic_type","T_fert_organic_amount","T_fert_organic_unit"))
for (.g in ALIGN_OUT_GROUPS) dedup_aligned_tuples(fomd_out, .g)
log_msg("Aligned-group duplicate components collapsed (", length(ALIGN_OUT_GROUPS), " groups).")

# v31 — weed frequency unit: the frequency is a "..."-aggregated list (one value per
# season/plot) but the unit is recorded once. Repeat the single unit to match the
# frequency count so the two columns align (report_CT_weeding_frequency_unit).
rep_unit_dots <- function(freq, unit) {
  out <- as.character(unit)
  ix <- which(!is.na(freq) & grepl("...", freq, fixed = TRUE) &
              !is.na(unit) & trimws(unit) != "" & !grepl("...", unit, fixed = TRUE))
  for (i in ix) {
    nf <- length(strsplit(freq[i], "...", fixed = TRUE)[[1]])
    if (nf > 1) out[i] <- paste(rep(trimws(unit[i]), nf), collapse = "...")
  }
  out
}
fomd_out[, C_weed_frequency_unit := rep_unit_dots(C_weed_frequency, C_weed_frequency_unit)]
fomd_out[, T_weed_frequency_unit := rep_unit_dots(T_weed_frequency, T_weed_frequency_unit)]
log_msg("Weed frequency-unit repeated to match '...'-aggregated frequencies.")

# =============================================================
# v19 — PDF-verified LIVESTOCK sample-size overrides
# -------------------------------------------------------------
# Livestock sample_size is systematically undercounted (=1) because individual
# animals are the experimental units but the count was filed in out_exp_plot_size
# ("head"). The extracted head is NOT reliable as n (sometimes 1, a weight-group
# size, or animal-records), so each study below was checked against its source
# PDF and the correct n (number of animals behind the reported mean/SE) is
# hardcoded. Convention: animal count (matches the SE); out_exp_plot_size is left
# unchanged. Key = study_id + exact arm label (C/T_subpractice_description_raw),
# or arm = "*" for all arms of the study. Reviewed in prioritised batches.
# Overrides live in a sidecar CSV next to this script (columns: study_id, arm, n, basis).
# Batches 1-2 were hand/PDF-verified; later rows appended by the PDF-reader workflow.
# arm == "*" => study-level (all arms); otherwise matches the exact arm label.
.ss_ovr_path <- "C:/Users/mlolita/OneDrive - CGIAR/Alliance-Agroecology Knowledge Hub - General/ERA/Script/livestock_ss_overrides.csv"
LIVESTOCK_SS_OVERRIDES <- fread(.ss_ovr_path,
  colClasses = list(character = c("study_id", "arm", "basis"), integer = "n"))
LIVESTOCK_SS_OVERRIDES <- LIVESTOCK_SS_OVERRIDES[nn(study_id) & nn(arm) & !is.na(n)]
.ovs <- LIVESTOCK_SS_OVERRIDES[arm == "*", .(study_id, n)]      # study-level
.ova <- LIVESTOCK_SS_OVERRIDES[arm != "*"]                       # per-arm (wins)
if (nrow(.ovs)) {
  fomd_out[.ovs, on = .(study_id), C_out_sample_size := i.n]
  fomd_out[.ovs, on = .(study_id), T_out_sample_size := i.n]
}
if (nrow(.ova)) {
  fomd_out[.ova, on = .(study_id, C_subpractice_description_raw = arm), C_out_sample_size := i.n]
  fomd_out[.ova, on = .(study_id, T_subpractice_description_raw = arm), T_out_sample_size := i.n]
}
log_msg("Livestock sample-size overrides applied: ",
        uniqueN(LIVESTOCK_SS_OVERRIDES$study_id), " studies, ",
        nrow(LIVESTOCK_SS_OVERRIDES), " arm-rows.")

# v20 — PDF-verified out_subindicator fills (Out.Subind was blank in source).
# Only the rows where out_subindicator is empty are filled, with an EXISTING
# vocabulary term confirmed from the paper's results table:
#   NN0165   -> "Milk Yield" (values = Table 1 "Milk production (l)")
#   NN0272.1.2 -> "Feed Conversion Ratio (In Out)" (values = Table 4 FCR feed/gain)
# LM0227.2 (fertilizer-cost component, no matching term) and JS0232 (values not
# in the published tables) are left blank on purpose.
fomd_out[study_id == "NN0165"     & !nn(out_subindicator), out_subindicator := "Milk Yield"]
fomd_out[study_id == "NN0272.1.2" & !nn(out_subindicator), out_subindicator := "Feed Conversion Ratio (In Out)"]

# v28 — out_var_metric "Unspecified": where a variance VALUE is reported but the
# metric label is missing (paper didn't state SE/SD/etc.), set it to "Unspecified"
# (per Andrea). Only fills the value-present-but-metric-blank cells (~88 C / 86 T).
fomd_out[nn(C_out_var_value) & !nn(C_out_var_metric), C_out_var_metric := "Unspecified"]
fomd_out[nn(T_out_var_value) & !nn(T_out_var_metric), T_out_var_metric := "Unspecified"]
log_msg("out_var_metric 'Unspecified' fill: C=",
        fomd_out[C_out_var_metric=="Unspecified", .N], " T=",
        fomd_out[T_out_var_metric=="Unspecified", .N])

# v31 — Andrea's agroecological hierarchy, Tier-1 (diversification) reorientation.
# Tier-1 practices, in priority order: Agroforestry > Intercropping > Crop rotation.
# For every comparison whose primary contrast is one of these, orient so the MORE-
# diversified arm is the Treatment: where the diversified arm is currently flagged
# as the control, swap C<->T (the outcome means/SE flip with it). Verified dup-safe
# (no comparison exists in both orientations). `practice_primary` (the comparison's
# primary practice) is started here and completed once practice_compared is built.
# This supersedes the earlier 3-study reversed-control swap (those 3 are a subset).
.divval <- function(x) { x <- as.character(x)
  nn(x) & !grepl("Monocult|Sole|Continuous|No trees|^None$|Conventional", x, ignore.case = TRUE) }
.nrw <- nrow(fomd_out)
.div_primary <- rep(NA_character_, .nrw); .div_side <- rep(NA_character_, .nrw)
.DIV_TIER <- list(c("Agroforestry",  "agrof_subpractice"),
                  c("Intercropping", "intercrop_subpractice"),
                  c("Crop rotation", "crop_seq_subpractice"))
for (.dp in .DIV_TIER) {
  .cc <- paste0("C_", .dp[2]); .tc <- paste0("T_", .dp[2])
  if (!(.cc %in% names(fomd_out)) || !(.tc %in% names(fomd_out))) next
  .cd <- .divval(fomd_out[[.cc]]); .td <- .divval(fomd_out[[.tc]])
  .hit <- is.na(.div_primary) & (.cd != .td)
  .div_primary[.hit] <- .dp[1]
  .div_side[.hit]    <- ifelse(.cd[.hit], "C", "T")
}
fomd_out[, practice_primary := .div_primary]
fomd_out[, ct_reoriented := "No"]
# shared C<->T swap helper (swaps every C_/T_ column pair for the given rows)
.ccols <- grep("^C_", names(fomd_out), value = TRUE)
.pp <- data.table(C = .ccols, T = sub("^C_", "T_", .ccols))[T %in% names(fomd_out)]
.do_flip <- function(rows) {
  if (!length(rows)) return(invisible())
  for (.k in seq_len(nrow(.pp))) {
    .cc <- .pp$C[.k]; .tc <- .pp$T[.k]
    .tmp <- fomd_out[[.cc]][rows]
    set(fomd_out, rows, .cc, fomd_out[[.tc]][rows])
    set(fomd_out, rows, .tc, .tmp)
  }
  set(fomd_out, rows, "ct_reoriented", "Yes")
}
.do_flip(which(!is.na(.div_side) & .div_side == "C"))
log_msg("Diversification reorientation: flipped ",
        sum(!is.na(.div_side) & .div_side == "C"),
        " rows so the diversified arm is the Treatment.")

# v32 — Tier-2 (inputs): explicit no-input controls. Andrea flagged that the control
# baseline (no liming / no fertiliser) is recorded as a BLANK arm rather than an
# explicit label, exactly like Monoculture for diversification. Where diversification
# does NOT differ and the input is the primary input contrast (presence vs absence),
# label the blank arm as the explicit control and orient no-input = control. The
# Tillage>Residues>Fertiliser>pH order is respected via the higher-tier guards, so we
# only act when the input is genuinely the comparison (not constant background).
.normd <- function(x){ x <- trimws(as.character(x)); x[is.na(x)|toupper(x) %in% c("","NA","0","0.0","0.00")] <- ""; x }
.hasv  <- function(x) .normd(x) != ""
.nodiv  <- is.na(.div_primary)
.till_d <- if ("C_tillage_subpractice"  %in% names(fomd_out)) .normd(fomd_out$C_tillage_subpractice)  != .normd(fomd_out$T_tillage_subpractice)  else rep(FALSE,.nrw)
.res_d  <- if ("C_residues_subpractice" %in% names(fomd_out)) .normd(fomd_out$C_residues_subpractice) != .normd(fomd_out$T_residues_subpractice) else rep(FALSE,.nrw)
.fert_d <- if ("C_fert_subpractice"     %in% names(fomd_out)) .normd(fomd_out$C_fert_subpractice)     != .normd(fomd_out$T_fert_subpractice)     else rep(FALSE,.nrw)

# Fertiliser presence/absence (fertiliser is the primary input -> no higher input differs)
.fp <- .nodiv & !.till_d & !.res_d & .fert_d &
       xor(.hasv(fomd_out$C_fert_subpractice), .hasv(fomd_out$T_fert_subpractice))
.f_cb <- which(.fp & !.hasv(fomd_out$C_fert_subpractice))   # C is no-fert (already control)
.f_tb <- which(.fp & !.hasv(fomd_out$T_fert_subpractice))   # T is no-fert (needs flip)
if (length(.f_cb)) set(fomd_out, .f_cb, "C_fert_subpractice", "No Fertilizer Application")
if (length(.f_tb)) set(fomd_out, .f_tb, "T_fert_subpractice", "No Fertilizer Application")
.do_flip(.f_tb)
log_msg("Fertiliser no-input controls: labelled ", length(.f_cb)+length(.f_tb),
        " 'No Fertilizer Application' arms; flipped ", length(.f_tb), " so no-fert = control.")

# Liming presence/absence (liming primary -> no higher input incl. fertiliser differs)
if ("C_ph_subpractice" %in% names(fomd_out)) {
  .lp <- .nodiv & !.till_d & !.res_d & !.fert_d &
         (.normd(fomd_out$C_ph_subpractice) != .normd(fomd_out$T_ph_subpractice)) &
         xor(.hasv(fomd_out$C_ph_subpractice), .hasv(fomd_out$T_ph_subpractice))
  .l_cb <- which(.lp & !.hasv(fomd_out$C_ph_subpractice))
  .l_tb <- which(.lp & !.hasv(fomd_out$T_ph_subpractice))
  if (length(.l_cb)) set(fomd_out, .l_cb, "C_ph_subpractice", "No Liming (control)")
  if (length(.l_tb)) set(fomd_out, .l_tb, "T_ph_subpractice", "No Liming (control)")
  .do_flip(.l_tb)
  # also orient the handful of rows where ERA already had an explicit
  # "No Liming (control)" on the TREATMENT side (C limed, T = no-liming) -> flip so
  # no-liming is the control, consistent with the labelled cases above.
  .l_rev <- which(.nodiv & fomd_out$T_ph_subpractice == "No Liming (control)" &
                  .hasv(fomd_out$C_ph_subpractice) &
                  fomd_out$C_ph_subpractice != "No Liming (control)")
  .do_flip(.l_rev)
  log_msg("Liming no-input controls: labelled ", length(.l_cb)+length(.l_tb),
          " 'No Liming (control)' arms; flipped ", length(.l_tb)+length(.l_rev),
          " so no-liming = control.")
}

# =============================================================
# Step 7 — Companion documents for Andrea
# =============================================================
log_msg("\n=== Step 7: Companion documents ===")

# Field map with coverage status
field_map <- rbindlist(lapply(names(fomd_map), function(fn) {
  src <- fomd_map[[fn]]
  if (src %in% names(all_pairs)) {
    pct_na <- mean(is.na(all_pairs[[src]]))
    status <- if (pct_na < 0.5) "direct" else if (pct_na < 0.95) "partial" else "sparse"
  } else {
    pct_na <- 1
    status <- "missing"
  }
  data.table(
    fomd_field = fn,
    era_source = src,
    coverage_status = status,
    pct_filled = round(100 * (1 - pct_na), 1)
  )
}))
fwrite(field_map, file.path(OUT_DIR, sprintf("ERA_to_FOMD_field_map_%s.csv", VERSION_TAG)))
log_msg("Wrote ERA_to_FOMD_field_map_", VERSION_TAG, ".csv (", nrow(field_map), " rows)")

# Genuinely missing ERA fields (documented for Andrea)
missing_in_era <- data.table(
  fomd_field = c(
    # Bibliographic
    "title",                                          # v4 — added (ERA has no title)
    # Experimental details
    "exp_field_size",
    "time_raw",
    "site_latlong_type",
    # Intercropping design / pattern (AI-extractable)
    "C_intercrop_design", "T_intercrop_design",
    "C_intercrop_pattern", "T_intercrop_pattern",
    # Agroforestry tree metrics (AI-extractable)
    "C_agrof_shade_mean_min_max",         "T_agrof_shade_mean_min_max",
    "C_agrof_canopy_height_mean_min_max", "T_agrof_canopy_height_mean_min_max",
    "C_agrof_dhb_mean_min_max",           "T_agrof_dhb_mean_min_max",
    # System type — removed per Lolita's v5 review
    "C_system_type", "T_system_type",
    # Animal stocking density
    "C_animal_density", "T_animal_density",
    # Post-harvest block (6)
    "C_postharvest_subpractice",          "T_postharvest_subpractice",
    "C_postharvest_date_start_end",       "T_postharvest_date_start_end",
    "C_postharvest_days_after_storage",   "T_postharvest_days_after_storage",
    # Landscape structure block (10)
    "C_land_structure_subpractice_raw",   "T_land_structure_subpractice_raw",
    "C_land_structure_subpractice",       "T_land_structure_subpractice",
    "C_land_structure_function",          "T_land_structure_function",
    "C_land_structure_origin",            "T_land_structure_origin",
    "C_land_structure_manage",            "T_land_structure_manage",
    # Biodiversity
    "bio_func_group", "bio_ground_ref",
    # Outcome time
    "out_season_end"
  ),
  reason = c(
    "Paper title not stored in any ERA snapshot's Pub.Out (only B.Author.Last, B.Date, B.Journal, B.DOI); could be enriched via CrossRef DOI lookup if needed",
    "Field size (ha) not recorded in any ERA snapshot; only plot/harvested-plot size available",
    "Raw time-period text not stored; ERA stores Time.Start.Year / Time.End.Year only",
    "Coordinate source type (e.g. Original vs centroid) not recorded; ERA's Site.Loc.Type is a location-adjustment flag (A Little/Somewhat/Used Existing ERA Location), not the right field - column kept but blanked",
    "Intercrop design (Replacement/Additive) not coded; AI-extractable from study text",
    "Intercrop design — same",
    "Intercrop pattern (Strip/Row/Mixed) not coded; AI-extractable from study text",
    "Intercrop pattern — same",
    "Shade % not recorded in AF.Out (only boundary/silvopasture/parklands/multistrata flags); AI-extractable",
    "Shade % — same",
    "Canopy height not recorded in AF.Out / AF.Trees; AI-extractable",
    "Canopy height — same",
    "DBH not recorded in AF.Out / AF.Trees; AI-extractable",
    "DBH — same",
    "Not a field in ERA; Structure.Comb was a code-level construct, not a semantic system type. Removed per reviewer request (v5)",
    "System type — same",
    "Stocking density (animals per area) not recorded; ERA has T.Animals/Herd.N (count) but no area normalization",
    "Stocking density — same",
    "Post-harvest subpractice not collected by ERA agronomy extraction",
    "Post-harvest subpractice — same",
    "Post-harvest dates not collected",
    "Post-harvest dates — same",
    "Post-harvest days after storage not collected",
    "Post-harvest days after storage — same",
    "Landscape structure raw label not collected by ERA",
    "Landscape structure raw label — same",
    "Landscape structure subpractice not collected",
    "Landscape structure subpractice — same",
    "Landscape structure function not collected",
    "Landscape structure function — same",
    "Landscape structure origin not collected",
    "Landscape structure origin — same",
    "Landscape structure management not collected",
    "Landscape structure management — same",
    "Biodiversity functional group not coded by ERA",
    "Biodiversity ground reference not coded by ERA",
    "Outcome end season — ERA has Final.Start.Season but no end-season column"
  )
)
missing_outfile <- sprintf("ERA_missing_from_FOMD_%s.csv", VERSION_TAG)
fwrite(missing_in_era, file.path(OUT_DIR, missing_outfile))
log_msg("Wrote ", missing_outfile, " (", nrow(missing_in_era), " rows)")

# =============================================================
# Step 7b — Changes-audit document
# Records, per canonical FOMD field, what the previous era_harmonize.R
# was mapping (era_source_before) vs. what this revision wires up
# (era_source_after), with a short notes label.
# =============================================================
log_msg("\n=== Step 7b: Changes-audit ===")

old_map <- c(
  study_id="B.Code", authors="C.B.Author.Last", year="C.B.Date",
  journal="C.B.Journal", doi="C.B.DOI",
  country="C.Country", country_ISO="C.ISO.3166.1.alpha.3",
  site_type="C.Site.Type", site_id="Site.ID",
  site_admin="C.Site.Admin", site_agg="C.Site.Agg",
  site_latitude="C.Site.LatD", site_longitude="C.Site.LonD",
  site_buffer="C.Buffer.Manual", site_key="C.Site.Key",
  exp_design="C.EX.Design", exp_plot_size="C.EX.Plot.Size",
  exp_harvested_plot_size="C.EX.HPlot.Size", exp_duration="C.Exp.Duration",
  time_year_start="C.Time.Start.Year", time_year_end="C.Time.End.Year",
  time_season="mkcat(C.Time.Season.Start, C.Time.Season.End)",
  C_subpractice_description_raw="C.T.Name",
  T_subpractice_description_raw="T.T.Name",
  C_system_type="C.Structure.Comb", T_system_type="T.Structure.Comb",
  C_crop_diversity="coalesce(IN.Prods.All, R.All.Products, P.Product)",
  T_crop_diversity="coalesce(IN.Prods.All, R.All.Products, P.Product)",
  C_crop_variety="C.V.Var", T_crop_variety="T.V.Var",
  C_crop_latin="C.Latin.Name", T_crop_latin="T.Latin.Name",
  C_varietal_crop_variety="C.V.Var", T_varietal_crop_variety="T.V.Var",
  C_varietal_crop_subpractice="C.V.Crop.Practice",
  T_varietal_crop_subpractice="T.V.Crop.Practice",
  C_varietal_crop_type="C.V.Type", T_varietal_crop_type="T.V.Type",
  C_varietal_crop_trait="C.V.Trait1", T_varietal_crop_trait="T.V.Trait1",
  C_tillage_subpractice_raw="C.Till.Level.Name",
  T_tillage_subpractice_raw="T.Till.Level.Name",
  C_tillage_practice="C.Till.Practice", T_tillage_practice="T.Till.Practice",
  C_tillage_method="C.Till.T.Method", T_tillage_method="T.Till.T.Method",
  C_tillage_method_other="C.Till.Till.Other",
  T_tillage_method_other="T.Till.Till.Other",
  C_tillage_depth="C.Till.T.Depth", T_tillage_depth="T.Till.T.Depth",
  C_tillage_frequency="C.Till.T.Freq", T_tillage_frequency="T.Till.T.Freq",
  C_planting_subpractice_raw="C.P.Level.Name",
  T_planting_subpractice_raw="T.P.Level.Name",
  C_planting_method="C.Plant.Plant.Method",
  T_planting_method="T.Plant.Plant.Method",
  C_crop_density="C.Plant.Plant.Density",
  T_crop_density="T.Plant.Plant.Density",
  C_crop_density_unit="C.Plant.Plant.Density.Unit",
  T_crop_density_unit="T.Plant.Plant.Density.Unit",
  C_intercrop_subpractice_raw="C.IN.Level.Name",
  T_intercrop_subpractice_raw="T.IN.Level.Name",
  C_intercrop_start_year="C.IN.Start.Year",
  T_intercrop_start_year="T.IN.Start.Year",
  C_intercrop_start_season="C.IN.Start.Season",
  T_intercrop_start_season="T.IN.Start.Season",
  C_intercrop_residues_fate="C.IN.Residue.Fate",
  T_intercrop_residues_fate="T.IN.Residue.Fate",
  C_crop_seq_subpractice_raw="C.R.Level.Name",
  T_crop_seq_subpractice_raw="T.R.Level.Name",
  C_crop_seq_start_year="C.R.Start.Year",
  T_crop_seq_start_year="T.R.Start.Year",
  C_crop_seq_start_season="C.R.Start.Season",
  T_crop_seq_start_season="T.R.Start.Season",
  C_fert_subpractice_raw="C.F.Level.Name",
  T_fert_subpractice_raw="T.F.Level.Name",
  C_fert_category="C.Fert.F.Category", T_fert_category="T.Fert.F.Category",
  C_fert_inorganic_type="C.Fert.F.Type", T_fert_inorganic_type="T.Fert.F.Type",
  C_fert_inorganic_unit="C.Fert.F.Unit", T_fert_inorganic_unit="T.Fert.F.Unit",
  C_fert_inorganic_amount="C.Fert.F.Amount",
  T_fert_inorganic_amount="T.Fert.F.Amount",
  C_fert_inorganicN="C.F.NI", T_fert_inorganicN="T.F.NI",
  C_fert_inorganicP="C.F.PI", T_fert_inorganicP="T.F.PI",
  C_fert_inorganicK="C.F.KI", T_fert_inorganicK="T.F.KI",
  C_fert_inorganicP2O5="C.F.P2O5", T_fert_inorganicP2O5="T.F.P2O5",
  C_fert_inorganicK2O="C.F.K2O", T_fert_inorganicK2O="T.F.K2O",
  C_fert_NPK_unit="C.F.I.Unit", T_fert_NPK_unit="T.F.I.Unit",
  C_fert_organicN="C.F.NO", T_fert_organicN="T.F.NO",
  C_fert_organicP="C.F.PO", T_fert_organicP="T.F.PO",
  C_fert_organicK="C.F.KO", T_fert_organicK="T.F.KO",
  C_fert_organic_unit="C.F.O.Unit", T_fert_organic_unit="T.F.O.Unit",
  C_fert_organic_source="C.Fert.F.Source",
  T_fert_organic_source="T.Fert.F.Source",
  C_residues_subpractice_raw="C.M.Level.Name",
  T_residues_subpractice_raw="T.M.Level.Name",
  C_residues_material="C.Res.M.Material",
  T_residues_material="T.Res.M.Material",
  C_residues_tree="C.Res.M.Tree", T_residues_tree="T.Res.M.Tree",
  C_residues_processing="C.Res.M.Process",
  T_residues_processing="T.Res.M.Process",
  C_residues_source="C.Res.M.Source", T_residues_source="T.Res.M.Source",
  C_residues_amount="C.Res.M.Amount", T_residues_amount="T.Res.M.Amount",
  C_residues_unit="C.M.Unit", T_residues_unit="T.M.Unit",
  C_residues_N="C.M.NO", T_residues_N="T.M.NO",
  C_residues_P="C.M.PO", T_residues_P="T.M.PO",
  C_residues_K="C.M.KO", T_residues_K="T.M.KO",
  C_chem_subpractice_raw="C.C.Level.Name",
  T_chem_subpractice_raw="T.C.Level.Name",
  C_chem_type="C.Chems.C.Type", T_chem_type="T.Chems.C.Type",
  C_chem_name="C.Chems.C.Name", T_chem_name="T.Chems.C.Name",
  C_chem_amount="C.Chems.C.Amount", T_chem_amount="T.Chems.C.Amount",
  C_chem_amount_unit="C.Chems.C.Unit", T_chem_amount_unit="T.Chems.C.Unit",
  C_weed_subpractice_raw="C.W.Level.Name",
  T_weed_subpractice_raw="T.W.Level.Name",
  C_weed_method="C.W.Method", T_weed_method="T.W.Method",
  C_weed_frequency="C.W.Freq", T_weed_frequency="T.W.Freq",
  C_weed_frequency_time="C.W.Freq.Time", T_weed_frequency_time="T.W.Freq.Time",
  C_ph_subpractice_raw="C.pH.Level.Name",
  T_ph_subpractice_raw="T.pH.Level.Name",
  C_ph_material="C.pH.pH.Material", T_ph_material="T.pH.pH.Material",
  C_ph_amount="C.pH.pH.Amount", T_ph_amount="T.pH.pH.Amount",
  C_ph_unit="C.pH.pH.Unit", T_ph_unit="T.pH.pH.Unit",
  C_irrig_subpractice_raw="C.I.Level.Name",
  T_irrig_subpractice_raw="T.I.Level.Name",
  C_irrig_method="C.I.Method", T_irrig_method="T.I.Method",
  C_irrig_strategy="C.I.Strategy", T_irrig_strategy="T.I.Strategy",
  C_irrig_water_amount="C.Irrig.I.Amount",
  T_irrig_water_amount="T.Irrig.I.Amount",
  C_irrig_water_unit="C.Irrig.I.Unit", T_irrig_water_unit="T.Irrig.I.Unit",
  C_irrig_water_type="C.Irrig.I.Water.Type",
  T_irrig_water_type="T.Irrig.I.Water.Type",
  C_irrig_date_start="C.Irrig.I.Date.Start",
  T_irrig_date_start="T.Irrig.I.Date.Start",
  C_irrig_date_end="C.Irrig.I.Date.End",
  T_irrig_date_end="T.Irrig.I.Date.End",
  C_watharv_subpractice_raw="C.WH.Level.Name",
  T_watharv_subpractice_raw="T.WH.Level.Name",
  C_agrof_subpractice_raw="C.AF.Level.Name",
  T_agrof_subpractice_raw="T.AF.Level.Name",
  C_agrof_boundary="C.AF.Boundary", T_agrof_boundary="T.AF.Boundary",
  C_agrof_silvopasture="C.AF.Silvopasture",
  T_agrof_silvopasture="T.AF.Silvopasture",
  C_agrof_multistrata="C.AF.Multistrata", T_agrof_multistrata="T.AF.Multistrata",
  C_agrof_parklands="C.AF.Parklands", T_agrof_parklands="T.AF.Parklands",
  C_agrof_tree="C.AFT.AF.Tree", T_agrof_tree="T.AFT.AF.Tree",
  C_agrof_tree_N="C.AFT.AF.Tree.N", T_agrof_tree_N="T.AFT.AF.Tree.N",
  C_agrof_tree_unit="C.AFT.AF.Tree.Unit",
  T_agrof_tree_unit="T.AFT.AF.Tree.Unit",
  C_product_component="ED.Product.Comp", T_product_component="ED.Product.Comp",
  C_product_type="C.Product.Type", T_product_type="T.Product.Type",
  C_product_subtype="C.Product.Subtype", T_product_subtype="T.Product.Subtype",
  C_product_simple="C.Product.Simple", T_product_simple="T.Product.Simple",
  out_subindicator="Out.Subind", out_subindicator_unit="C.Out.Unit",
  out_soil_depth_u="C.Out.Depth.Upper", out_soil_depth_l="C.Out.Depth.Lower",
  out_agg_stat="C.Out.Agg.Stat",
  C_out_mean="C.ED.Mean.T", T_out_mean="T.ED.Mean.T",
  C_out_error="C.ED.Error", T_out_error="T.ED.Error",
  out_error_type="C.ED.Error.Type",
  C_out_sample_size="C.ED.Reps", T_out_sample_size="T.ED.Reps",
  C_data_location="C.ED.Data.Loc", T_data_location="T.ED.Data.Loc",
  out_year="Time", out_year_start="C.Final.Start.Year",
  C_animal_diversity="P.Product", T_animal_diversity="P.Product",
  C_animal_latin="C.Latin.Name", T_animal_latin="T.Latin.Name",
  C_animal_breed="C.V.Var", T_animal_breed="T.V.Var",
  C_varietal_animal_breed="C.V.Var", T_varietal_animal_breed="T.V.Var",
  C_varietal_animal_subpractice="C.V.Animal.Practice",
  T_varietal_animal_subpractice="T.V.Animal.Practice",
  C_varietal_animal_type="C.V.Type", T_varietal_animal_type="T.V.Type",
  C_animal_species="C.V.Species", T_animal_species="T.V.Species",
  C_animal_subspecies="C.V.Subspecies", T_animal_subspecies="T.V.Subspecies"
)

# Reviewer rename map: old key -> new key (same source, just renamed)
rename_to_new <- c(
  C_out_mean="C_out_value", T_out_mean="T_out_value",
  C_out_error="C_out_var_value", T_out_error="T_out_var_value",
  out_error_type="C_out_var_metric",
  C_weed_subpractice_raw="C_weed_method_raw",
  T_weed_subpractice_raw="T_weed_method_raw",
  C_weed_frequency_time="C_weed_frequency_unit",
  T_weed_frequency_time="T_weed_frequency_unit",
  C_residues_source="C_residues_material_source",
  T_residues_source="T_residues_material_source",
  C_residues_amount="C_residues_material_amount",
  T_residues_amount="T_residues_material_amount",
  C_residues_unit="C_residues_material_unit",
  T_residues_unit="T_residues_material_unit",
  C_ph_material="C_ph_material_applied", T_ph_material="T_ph_material_applied",
  C_ph_amount="C_ph_material_amount", T_ph_amount="T_ph_material_amount",
  C_ph_unit="C_ph_material_unit", T_ph_unit="T_ph_material_unit",
  C_irrig_strategy="C_irrig_subpractice", T_irrig_strategy="T_irrig_subpractice",
  C_fert_category="C_fert_inorganic_category",
  T_fert_category="T_fert_inorganic_category",
  C_fert_NPK_unit="C_fert_inorganicNPK_unit",
  T_fert_NPK_unit="T_fert_inorganicNPK_unit",
  C_chem_type="C_chem_subpractice", T_chem_type="T_chem_subpractice",
  C_agrof_tree="C_tree_diversity", T_agrof_tree="T_tree_diversity",
  C_agrof_tree_N="C_tree_density",  T_agrof_tree_N="T_tree_density",
  # v4 — residues CO → OC, merges, splits
  C_residues_CO      = "C_residues_OC",       T_residues_CO      = "T_residues_OC",
  C_residues_CO_unit = "C_residues_OC_unit",  T_residues_CO_unit = "T_residues_OC_unit",
  C_out_exp_design   = "out_exp_design",      # merged C/T → single
  C_out_exp_plot_size= "out_exp_plot_size",   # merged C/T → single (also domain-aware)
  # splits — each old single key now lives in BOTH a C_ and a T_ field; the rename
  # map records just the C-side mapping (the T-side won't be found in old_map so it'll
  # be tagged "new field — sourced")
  out_soil_depth_u   = "C_out_soil_depth_u",
  out_soil_depth_l   = "C_out_soil_depth_l",
  out_agg_stat       = "C_out_agg_stat",
  out_year           = "C_out_year",
  out_year_start     = "C_out_year_start",
  out_year_end       = "C_out_year_end",
  out_season_start   = "C_out_season_start"
)

# Build before-source lookup by canonical (NEW) FOMD name
old_by_new <- character()
for (k in names(old_map)) {
  new_name <- if (k %in% names(rename_to_new)) rename_to_new[[k]] else k
  old_by_new[new_name] <- old_map[[k]]
}

new_map_keys <- names(fomd_map)
era_source_before <- character(length(new_map_keys))
era_source_after  <- character(length(new_map_keys))
notes_v           <- character(length(new_map_keys))

for (i in seq_along(new_map_keys)) {
  k <- new_map_keys[i]
  before <- if (k %in% names(old_by_new)) old_by_new[[k]] else "(not mapped)"
  after_src <- fomd_map[[k]]
  era_source_before[i] <- before
  era_source_after[i]  <- after_src

  # Categorize
  if (startsWith(after_src, "__MISSING__")) {
    notes_v[i] <- if (before == "(not mapped)") "new field — MISSING" else "field still MISSING"
  } else if (after_src %in% c("OutCodes__Indicator","OutCodes__Pillar","OutCodes__Subpillar")) {
    notes_v[i] <- "new join — ontology"
  } else if (grepl("Herd__", after_src)) {
    notes_v[i] <- "new join — Herd.Out bridge"
  } else if (grepl("_derived$|_const$", after_src)) {
    if (k %in% c("C_out_sample_size","T_out_sample_size")) {
      notes_v[i] <- "source coalesced (Final.Reps -> T.Reps -> Herd.Rep -> ED.Reps)"
    } else if (k %in% c("C_crop_diversity","T_crop_diversity")) {
      notes_v[i] <- "source coalesced (IN.Prods.All -> R.All.Products -> P.Product)"
    } else if (k %in% c("C_animal_diversity","T_animal_diversity",
                        "C_animal_breed","T_animal_breed",
                        "C_varietal_animal_breed","T_varietal_animal_breed",
                        "C_varietal_animal_subpractice",
                        "T_varietal_animal_subpractice",
                        "C_planting_subpractice","T_planting_subpractice",
                        "C_crop_seq_start_season","T_crop_seq_start_season",
                        "C_crop_seq_residues_fate","T_crop_seq_residues_fate")) {
      notes_v[i] <- "source coalesced"
    } else {
      notes_v[i] <- "derived (paste/format)"
    }
  } else if (before == "(not mapped)") {
    notes_v[i] <- "new field — sourced"
  } else if (before == after_src) {
    notes_v[i] <- "no change"
  } else if (k %in% c("out_year_start") && after_src == "C.ED.Sample.Start") {
    notes_v[i] <- "source changed (Final.Start.Year -> ED.Sample.Start)"
  } else if (k %in% c("C_crop_diversity","T_crop_diversity")) {
    notes_v[i] <- "source coalesced"
  } else {
    # If the key was renamed but source still matches old source, it's a rename
    renamed_from <- names(rename_to_new)[rename_to_new == k]
    if (length(renamed_from) > 0 && old_map[[renamed_from[1]]] == after_src) {
      notes_v[i] <- "renamed only"
    } else {
      notes_v[i] <- "source changed"
    }
  }
}

changes_tbl <- data.table(
  fomd_field        = new_map_keys,
  era_source_before = era_source_before,
  era_source_after  = era_source_after,
  notes             = notes_v
)
fwrite(changes_tbl, file.path(OUT_DIR, sprintf("ERA_FOMD_changes_%s.csv", VERSION_TAG)))
log_msg("Wrote ERA_FOMD_changes_", VERSION_TAG, ".csv (", nrow(changes_tbl), " rows)")
log_msg("Changes summary:")
print(changes_tbl[, .N, by = notes][order(-N)])

# =============================================================
# Step 7d (v23) — derived practice_compared column
# ERA has no single field naming the practice each row compares; the contrast
# is implicit in where the Treatment management differs from the Control. This
# derives it: for each practice domain, flag it when any of its C_*/T_* columns
# differ (rate/amount columns included so same-category rate comparisons like
# 0N->120N are caught). Blank/NA/"0" are treated as empty to avoid false hits.
# Outputs: practice_compared (label list), practice_compared_detail (C->T), n.
# =============================================================
.PRACTICE_DOMAINS <- list(
  "System type"                  = c("system_type"),
  "Plant diversity/Intercropping" = c("plant_diversity","plant_arrangement","intercrop_subpractice","intercrop_subpractice_raw","intercrop_design","intercrop_pattern"),
  "Plant variety"                = c("plant_variety","varietal_crop_subpractice","varietal_crop_subpractice_raw","varietal_crop_type","varietal_crop_variety"),
  "Plant density"                = c("plant_density"),
  "Crop rotation/sequence"       = c("crop_seq_subpractice","crop_seq_subpractice_raw"),
  "Trees/Agroforestry"           = c("agrof_subpractice","agrof_subpractice_raw"),
  "Animal diversity"             = c("animal_diversity"),
  "Animal breed/variety"         = c("animal_breed","varietal_animal_breed","varietal_animal_subpractice","varietal_animal_type"),
  "Animal density/stocking"      = c("animal_density"),
  "Tillage"                      = c("tillage_subpractice","tillage_subpractice_raw","tillage_method","tillage_depth","tillage_frequency"),
  "Planting/establishment"       = c("planting_subpractice","planting_subpractice_raw","planting_method"),
  "Inorganic fertilizer"         = c("fert_subpractice_raw","fert_inorganic_category","fert_inorganic_type","fert_inorganic_amount","fert_inorganicN","fert_inorganicP","fert_inorganicK"),
  "Organic fertilizer"           = c("fert_organic_category","fert_organic_type","fert_organic_amount","fert_organicN","fert_organicP","fert_organicK"),
  "Weeding"                      = c("weed_method","weed_method_raw","weed_frequency"),
  "Chemicals/pest & disease"     = c("chem_subpractice","chem_subpractice_raw","chem_name","chem_amount"),
  "Residue management"           = c("residues_subpractice","residues_subpractice_raw","residues_material","residues_material_amount","residues_N","residues_P","residues_K","residues_OC"),
  "Liming/pH"                    = c("ph_subpractice","ph_subpractice_raw","ph_material_applied","ph_material_amount"),
  "Irrigation"                   = c("irrig_subpractice","irrig_subpractice_raw","irrig_method","irrig_water_amount","irrig_water_type"),
  "Water harvesting"             = c("watharv_subpractice","watharv_subpractice_raw"),
  "Harvest"                      = c("harvest_subpractice","harvest_subpractice_raw","harvest_days_after_planting"),
  "Postharvest"                  = c("postharvest_subpractice"),
  "Land structure"               = c("land_structure_subpractice","land_structure_subpractice_raw","land_structure_function","land_structure_manage")
)
.norm_diff <- function(x){ x <- trimws(as.character(x)); x[is.na(x) | toupper(x) %in% c("","NA","0","0.0","0.00")] <- ""; x }
.disp_val  <- function(x){ x <- trimws(as.character(x)); x[is.na(x) | toupper(x)=="NA"] <- ""; x }
{
  .n <- nrow(fomd_out)
  .lab_cols <- list(); .det_cols <- list(); .diff_mat <- list()
  for (.lab in names(.PRACTICE_DOMAINS)) {
    .got  <- rep(FALSE, .n)
    .disp <- rep("", .n)
    for (.col in .PRACTICE_DOMAINS[[.lab]]) {
      .cc <- paste0("C_", .col); .tc <- paste0("T_", .col)
      if (!(.cc %in% names(fomd_out)) || !(.tc %in% names(fomd_out))) next
      .cd <- .norm_diff(fomd_out[[.cc]]); .td <- .norm_diff(fomd_out[[.tc]])
      .differ <- .cd != .td
      .newly  <- .differ & !.got
      if (any(.newly)) .disp[.newly] <- sprintf("%s: '%s' -> '%s'", .lab,
            .disp_val(fomd_out[[.cc]])[.newly], .disp_val(fomd_out[[.tc]])[.newly])
      .got <- .got | .differ
    }
    .lab_cols[[.lab]] <- fifelse(.got, paste0(.lab, "; "), "")
    .det_cols[[.lab]] <- fifelse(.got, paste0(.disp, " | "), "")
    .diff_mat[[.lab]] <- .got
  }
  # vectorised row-wise concatenation
  .pc  <- do.call(paste, c(.lab_cols, sep = ""))
  .pc  <- sub("; $", "", .pc)
  .pcd <- do.call(paste, c(.det_cols, sep = ""))
  .pcd <- sub(" \\| $", "", .pcd)
  fomd_out[, practice_compared        := .pc]
  fomd_out[, practice_compared_detail := .pcd]
  fomd_out[, practice_compared_n      := Reduce(`+`, lapply(.diff_mat, as.integer))]
  # Fallback: rows whose C/T contrast is not in any structured practice column
  # (commonly livestock feed/diet comparisons) — surface the treatment-label diff
  # so the contrast is never blank.
  .unc <- fomd_out$practice_compared == ""
  if (any(.unc)) {
    fomd_out[.unc, practice_compared := "Other — contrast only in treatment label"]
    if (all(c("C_subpractice_description_raw","T_subpractice_description_raw") %in% names(fomd_out)))
      fomd_out[.unc, practice_compared_detail := sprintf("Treatment label: '%s' -> '%s'",
               .disp_val(C_subpractice_description_raw), .disp_val(T_subpractice_description_raw))]
  }
}
if ("T_subpractice_description_raw" %in% names(fomd_out)) {
  .anchor <- which(names(fomd_out) == "T_subpractice_description_raw")
  .newc <- c("practice_primary","ct_reoriented","practice_compared","practice_compared_detail","practice_compared_n")
  .newc <- intersect(.newc, names(fomd_out))
  .ord <- append(setdiff(names(fomd_out), .newc), .newc, after = .anchor)
  setcolorder(fomd_out, .ord)
}
log_msg("practice_compared built: ",
        fomd_out[!grepl("^Other — contrast", practice_compared), .N],
        " rows classified by structured practice; ",
        fomd_out[grepl("^Other — contrast", practice_compared), .N], " via treatment label only.")

# v31 — complete practice_primary. Rows with no Tier-1 (diversification) difference
# get the highest Tier-2 input practice that differs, in Andrea's order
# (Tillage > Residues > Fertiliser > pH > Chemicals > Irrigation), read from
# practice_compared. Everything else (plant diversity/variety/density, animal,
# system type, weeding, label-only, none) is "Other".
.INP_TIER <- c("Tillage" = "Tillage", "Residue management" = "Residues",
               "Inorganic fertilizer" = "Fertiliser", "Organic fertilizer" = "Fertiliser",
               "Liming/pH" = "Liming/pH", "Chemicals/pest & disease" = "Chemicals",
               "Irrigation" = "Irrigation")
.pcv <- as.character(fomd_out$practice_compared)
for (.lab in names(.INP_TIER)) {
  .h <- (is.na(fomd_out$practice_primary) | fomd_out$practice_primary == "") &
        grepl(.lab, .pcv, fixed = TRUE)
  if (any(.h)) set(fomd_out, which(.h), "practice_primary", .INP_TIER[[.lab]])
}
fomd_out[is.na(practice_primary) | practice_primary == "", practice_primary := "Other"]
log_msg("practice_primary distribution:")
print(fomd_out[, .N, by = practice_primary][order(-N)])
log_msg("Top practice_compared values:")
print(fomd_out[, .N, by = practice_compared][order(-N)][1:15])

# =============================================================
# Step 8 — Final write + log
# =============================================================
fomd_outfile <- sprintf("ERA_crop_data_short_%s.csv", VERSION_TAG)
fwrite(fomd_out, file.path(OUT_DIR, fomd_outfile))
log_msg("\nWrote ", fomd_outfile, " (",
        nrow(fomd_out), " rows × ", ncol(fomd_out), " cols)")

# Verification report
log_msg("\n=== Verification ===")
log_msg("  Unique studies: ", uniqueN(fomd_out$study_id))
log_msg("  Rows by snapshot:")
for (s in unique(fomd_out$era_snapshot)) {
  n <- sum(fomd_out$era_snapshot == s, na.rm = TRUE)
  ns <- uniqueN(fomd_out[era_snapshot == s, study_id])
  log_msg("    ", s, ": ", n, " rows, ", ns, " studies")
}
# Year sanity
y_max <- suppressWarnings(max(as.numeric(fomd_out$year), na.rm = TRUE))
y_min <- suppressWarnings(min(as.numeric(fomd_out$year), na.rm = TRUE))
log_msg("  Year range: ", y_min, " .. ", y_max)
ys_max <- suppressWarnings(max(fomd_out$time_year_start, na.rm = TRUE))
log_msg("  time_year_start max: ", ys_max)

# Write the log
writeLines(log_lines, LOG_FILE)
cat("\nLog written to:", LOG_FILE, "\n")
cat("\nAll done. Files in:", OUT_DIR, "\n")
