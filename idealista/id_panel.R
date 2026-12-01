# =============================================================================
# fn_idealista.R
# Fonctions pour utiliser la base Idealista district x année (sortie de 09_idealista.R).
# Usage :
#   source("fn_idealista.R")
#   IDY <- load_idealista(bkt)
#   IDY_ok <- apply_thresholds(IDY, min_q = 2, min_ads = 6)   # copie avec seuils
#   join_idealista(PANEL, IDY, dist_col = "DISTRITO")          # ajoute les colonnes idl_* par référence
#   check_idealista_match(PANEL)                               # part du poids avec un prix, par année
# =============================================================================

library(data.table)

load_idealista <- function(bkt, path = "idealista/merged/idealista_dist_year.parquet") {
  as.data.table(arrow::read_parquet(bkt$path(path)))
}

# Applique les seuils de fiabilité sur une COPIE : les prix sous le seuil passent à NA,
# les lignes et les effectifs restent.
#   min_q   : nombre minimal de trimestres avec un prix dans l'année
#   min_ads : nombre minimal d'annonces sur l'année (somme des stocks trimestriels)
apply_thresholds <- function(IDY, min_q = 2L, min_ads = 6L) {
  D <- copy(IDY)
  D[nq_sale < min_q | n_sale < min_ads, sale := NA_real_]
  D[nq_rent < min_q | n_rent < min_ads, rent := NA_real_]
  D[nq_sale_l1 < min_q | n_sale_l1 < min_ads, sale_l1 := NA_real_]
  D[nq_rent_l1 < min_q | n_rent_l1 < min_ads, rent_l1 := NA_real_]
  D[, ptr := sale / (12 * rent)]
  D[]
}

# PANEL : data.table avec `year` et un code district à 7 caractères (CPRO+CMUN+DIST).
# Ajoute par référence toutes les colonnes Idealista préfixées idl_ :
#   idl_sale, idl_rent, idl_ptr                 prix (€2023), après seuils
#   idl_n_sale, idl_n_rent, idl_nq_*, idl_n_sec annonces, trimestres, sections
#   idl_sale_l1, idl_rent_l1, idl_n_*_l1, ...   mêmes informations en t-1 (district)
# Pas de repli sur la commune : un district sans valeur reste NA.
join_idealista <- function(PANEL, IDY, dist_col = "DISTRITO", min_q = 2L, min_ads = 6L) {
  stopifnot(is.data.table(PANEL), "year" %in% names(PANEL), dist_col %in% names(PANEL))
  
  D    <- apply_thresholds(IDY, min_q, min_ads)
  vars <- setdiff(names(D), c("dist", "year"))
  out  <- paste0("idl_", vars)
  
  PANEL[, idl_tmp_dist := as.character(get(dist_col))]
  PANEL[!grepl("^[0-9]{7}$", idl_tmp_dist), idl_tmp_dist := NA_character_]
  if (PANEL[, mean(is.na(idl_tmp_dist))] > 0.5)
    warning("Plus de la moitié des codes district ne sont pas à 7 chiffres : vérifier ", dist_col)
  
  PANEL[, (out) := NA_real_]
  PANEL[D, on = .(idl_tmp_dist = dist, year), (out) := mget(paste0("i.", vars))]
  PANEL[, idl_tmp_dist := NULL]
  invisible(PANEL)
}

# Part du poids (w) par année avec un prix de vente / de loyer au niveau district
check_idealista_match <- function(PANEL, w_col = "w") {
  sh <- function(cond, w) sum(w[cond], na.rm = TRUE) / sum(w, na.rm = TRUE)
  PANEL[, {
    w <- get(w_col)
    .(sh_sale = sh(!is.na(idl_sale), w),
      sh_rent = sh(!is.na(idl_rent), w),
      sh_ptr  = sh(!is.na(idl_ptr),  w))
  }, by = year][order(year)]
}
