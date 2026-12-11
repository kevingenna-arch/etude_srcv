# ============================================================================
#  SRCV — 75. Recensement : taux de naissance des groupes de référence, par
#             sous-champ d'ancienneté (base des écarts relatifs, article REP)
# ----------------------------------------------------------------------------
#  Les écarts relatifs de l'article REP rapportent un effet estimé (script 53,
#  blocs A2-A3) au taux de naissance du GROUPE DE RÉFÉRENCE du même sous-champ,
#  comme le tableau par âge (script 55) : « inférieure de x % » se lit alors
#  par rapport aux couples comparables qui ont la place. Références :
#   - modèle « place seule » : couples qui ont la place d'un enfant de plus ;
#   - modèle « surface seule » : couples logés dans 80 à 99 m².
#  Le taux de l'ensemble du sous-champ est repris pour contrôle : il doit
#  égaler la colonne taux_pct du script 53.
#  Même champ et mêmes filtres que le script 53 (extraits du script 48,
#  France métropolitaine), taux pondérés (IPONDI).
#  Sortie : Output/rp_taux_reference.csv
# ============================================================================

source("R/00_utils.R")
source("R/00_config.R")

ANS <- c("2014", "2019", "2023")
PLACE_REF <- "Place pour un enfant de plus"

d <- map_dfr(ANS, ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", !is.na(pieces), surf %in% as.character(1:7), !is.na(diplome4)) %>%
  mutate(rang = if_else(nb_enf_avant == 0, "1er enfant", "Rang 2 et plus"))

SOUS <- list("Tous les couples" = function(x) x,
             "Installes 2 ans et plus" = function(x) filter(x, anemr != "00"),
             "Installes 5 ans et plus" = function(x) filter(x, !anemr %in% c("00", "01")),
             "Arrives depuis moins de 2 ans" = function(x) filter(x, anemr == "00"))
pond <- function(x, w) 100 * sum(x * w) / sum(w)

res <- imap_dfr(SOUS, function(f, nom) {
  f(d) %>% group_by(annee, rang) %>%
    summarise(n = n(),
              taux_ensemble_pct = pond(naiss01, poids),
              taux_place_pct = pond(naiss01[place == PLACE_REF], poids[place == PLACE_REF]),
              taux_80_99_pct = pond(naiss01[surf == "5"], poids[surf == "5"]),
              .groups = "drop") %>%
    mutate(sous_champ = nom, .before = 1)
})
print(as.data.frame(res %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)
write_csv(res, "Output/rp_taux_reference.csv")
