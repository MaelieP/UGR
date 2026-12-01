# =============================================================================
# 10_merge_adrh_idealista.R
# Fusion district x année : ADRH (INE, via ineAtlas) + Idealista
# Entrées (bucket mperier) :
#   ine_adrh/adrh_district.parquet               ADRH, 4 catégories fusionnées
#   idealista/merged/idealista_dist_year.parquet Idealista (via load_idealista)
# Sortie :
#   ine_adrh/adrh_idealista_district_year.parquet
# Idealista : prix bruts (€2023) + effectifs, AUCUN seuil appliqué.
#   -> appliquer les seuils dans l'analyse : apply_thresholds() sur les colonnes idl_*
#      (ou filtrer sur idl_n_sale / idl_nq_sale).
# =============================================================================

library(data.table)
library(arrow)

# ---- 0. Paramètres ----------------------------------------------------------
bkt <- s3_bucket("mperier", endpoint_override = Sys.getenv("AWS_S3_ENDPOINT"))
source("~/work/UGR/idealista/id_panel.R")         # load_idealista(), apply_thresholds()

ADRH_IN  <- "ine_adrh/adrh_district.parquet"
OUT_PATH <- "ine_adrh/adrh_idealista_district_year.parquet"

ADRH_DIST_COL <- NULL   # nom de la colonne code district dans l'ADRH ; NULL = détection auto

# ---- 1. Chargement ----------------------------------------------------------
ADRH <- as.data.table(read_parquet(bkt$path(ADRH_IN)))
IDY  <- load_idealista(bkt)

# ---- 2. Clé district côté ADRH ----------------------------------------------
if (is.null(ADRH_DIST_COL)) {
  # colonne dont (presque) toutes les valeurs sont des codes à 6-7 chiffres
  is_dist <- vapply(ADRH, function(x) {
    x <- as.character(x); x <- x[!is.na(x)]
    length(x) > 0 && mean(grepl("^[0-9]{6,7}$", x)) > 0.95
  }, logical(1))
  cand <- setdiff(names(ADRH)[is_dist], "year")
  if (length(cand) != 1)
    stop("Colonne code district introuvable ou ambiguë (", paste(cand, collapse = ", "),
         ") : renseigner ADRH_DIST_COL")
  ADRH_DIST_COL <- cand
}
cat("Colonne code district ADRH :", ADRH_DIST_COL, "\n")

# Texte, 7 chiffres, zéro de tête restauré si besoin (provinces 01-09)
pad7 <- function(x) {
  x <- gsub("\\.0+$", "", trimws(as.character(x)))
  x <- fifelse(grepl("^[0-9]{6}$", x), paste0("0", x), x)
  fifelse(grepl("^[0-9]{7}$", x), x, NA_character_)
}
ADRH[, dist := pad7(get(ADRH_DIST_COL))]
ADRH[, year := as.integer(year)]

cat("Codes district invalides dans l'ADRH :", ADRH[is.na(dist), .N], "\n")
ADRH <- ADRH[!is.na(dist)]
stopifnot("Doublons district x année dans l'ADRH" = !anyDuplicated(ADRH, by = c("dist", "year")))

# ---- 3. Idealista : colonnes préfixées idl_ ---------------------------------
I <- copy(IDY)
I[, year := as.integer(year)]
setnames(I, setdiff(names(I), c("dist", "year")),
         paste0("idl_", setdiff(names(I), c("dist", "year"))))
stopifnot(!anyDuplicated(I, by = c("dist", "year")))

# ---- 4. Fusion --------------------------------------------------------------
# Jointure complète : on garde tout, avec deux indicateurs de présence
ADRH[, in_adrh := TRUE]
I[,    in_idl  := TRUE]
M <- merge(ADRH, I, by = c("dist", "year"), all = TRUE)
M[is.na(in_adrh), in_adrh := FALSE]
M[is.na(in_idl),  in_idl  := FALSE]

# Code district connu d'Idealista (une année au moins) : sinon district
# probablement créé par un redécoupage absent du découpage Idealista
codes_idl <- unique(I$dist)
M[, idl_code_known := dist %in% codes_idl]

M[, `:=`(mun = substr(dist, 1, 5), prov = substr(dist, 1, 2))]
setcolorder(M, c("dist", "year", "prov", "mun", "in_adrh", "in_idl", "idl_code_known"))
setorder(M, dist, year)
stopifnot(!anyDuplicated(M, by = c("dist", "year")))

# ---- 5. Diagnostics ---------------------------------------------------------
# Par année : combien de districts ADRH trouvent un prix Idealista ?
diag <- M[, .(n_adrh        = sum(in_adrh),
              n_idl         = sum(in_idl),
              n_both        = sum(in_adrh & in_idl),
              pct_adrh_idl  = round(100 * sum(in_adrh & in_idl) / sum(in_adrh), 1),
              pct_adrh_sale = round(100 * sum(in_adrh & !is.na(idl_sale)) / sum(in_adrh), 1),
              adrh_code_inconnu_idl = sum(in_adrh & !idl_code_known)),
          by = year][order(year)]
print(diag)

# Années communes aux deux sources
cat("Années ADRH      :", paste(sort(unique(M[in_adrh == TRUE, year])), collapse = " "), "\n")
cat("Années Idealista :", paste(sort(unique(M[in_idl  == TRUE, year])), collapse = " "), "\n")

# ---- 6. Sauvegarde ----------------------------------------------------------
tbl <- arrow_table(M); tbl$metadata$r <- NULL
tbl$metadata$prix_idealista <- "EUR2023 (IPC INE 50934), aucun seuil appliqué"
tbl$metadata$script         <- "merge_idealista_adrh.R"
tbl$metadata$date           <- as.character(Sys.time())
write_parquet(tbl, bkt$path(OUT_PATH), compression = "zstd")
cat("Écrit :", OUT_PATH, "-", nrow(M), "lignes,", ncol(M), "colonnes\n")
