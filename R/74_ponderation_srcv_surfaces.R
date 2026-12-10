# ============================================================================
#  SRCV — 74. La pondération de SRCV et la surface des couples
# ----------------------------------------------------------------------------
#  Question : la part des couples logés à l'étroit a-t-elle augmenté entre
#  2014 et 2025 ? Dans SRCV pondéré, oui, mais seulement à partir de la vague
#  2023. On compare, sur le champ de l'article (couples, femme de 15 à 49 ans) :
#   - SRCV pondéré et non pondéré, vague par vague ;
#   - les recensements de 2014, 2019 et 2023 (France métropolitaine),
#     pondérés et non pondérés.
#  Si les ménages enquêtés ne changent pas et que seule la série pondérée
#  bouge, c'est la pondération qui change, pas les logements. Remplace les
#  vérifications du 17/11/2026 faites hors du projet.
#
#  Indicateurs : part des couples logés dans moins de 60 m² ; part des
#  locataires. SRCV : surface déclarée (9 à 400 m²) ; recensement : tranche de
#  surface SURF 1 à 3.
#
#  À LANCER DEPUIS LA RACINE DU PROJET :  source("R/74_ponderation_srcv_surfaces.R")
#  Sortie : Output/ponderation_srcv_surfaces.csv
# ============================================================================

source("R/00_prepa_fecondite.R")
source("R/00_config.R")

# ── SRCV ────────────────────────────────────────────────────────────────────
srcv <- millesimes_prepares(restreindre = TRUE) %>% bind_rows() %>%
  filter(as.integer(annee) >= 2014, !is.na(surface), poids > 0) %>%
  mutate(sous60 = surface < 60, locataire = statut3 == "Locataire",
         dom = as.character(zeat) %in% c("0", "DOM"))
cat("SRCV, couples du champ par vague :\n"); print(count(srcv, annee))

parts <- function(d, ...) d %>% group_by(...) %>%
  summarise(n = n(),
            `Moins de 60 m2|pondere` = 100 * weighted.mean(sous60, poids),
            `Moins de 60 m2|non pondere` = 100 * mean(sous60),
            `Locataires|pondere` = 100 * weighted.mean(locataire, poids, na.rm = TRUE),
            `Locataires|non pondere` = 100 * mean(locataire, na.rm = TRUE), .groups = "drop") %>%
  pivot_longer(contains("|"), names_to = c("indicateur", "ponderation"), names_sep = "\\|",
               values_to = "part_pct")

res_srcv <- bind_rows(parts(srcv, annee) %>% mutate(champ = "France entiere"),
                      parts(filter(srcv, !dom), annee) %>% mutate(champ = "Hors DOM")) %>%
  mutate(source = paste("SRCV", if_else(ponderation == "pondere", "pondere", "non pondere")))

# ── Recensement ────────────────────────────────────────────────────────────
rp <- map_dfr(c("2014", "2019", "2023"),
              ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", surf %in% as.character(1:7)) %>%
  mutate(sous60 = surf %in% c("1", "2", "3"), locataire = stocd %in% c("21", "22", "23"),
         annee = as.character(annee))
res_rp <- parts(rp, annee) %>%
  mutate(champ = "France metropolitaine",
         source = if_else(ponderation == "pondere", "Recensement", "Recensement non pondere"))

res <- bind_rows(res_srcv, res_rp) %>% select(source, champ, annee, indicateur, n, part_pct)

cat("\nPart des couples logés dans moins de 60 m² et des locataires (%) :\n")
print(as.data.frame(res %>% filter(champ != "Hors DOM") %>%
  mutate(part_pct = round(part_pct, 1)) %>% select(-n, -champ) %>%
  pivot_wider(names_from = annee, values_from = part_pct)), row.names = FALSE)
cat("\nSRCV hors DOM :\n")
print(as.data.frame(res %>% filter(champ == "Hors DOM") %>%
  mutate(part_pct = round(part_pct, 1)) %>% select(-n, -champ) %>%
  pivot_wider(names_from = annee, values_from = part_pct)), row.names = FALSE)

# Le panneau C du tableau de l'article lit les lignes « France entière » de SRCV
# et le recensement pondéré.
write_csv(res %>% filter(champ != "Hors DOM"), "Output/ponderation_srcv_surfaces.csv")
write_csv(res, "Output/ponderation_srcv_surfaces_detail.csv")
cat("\nÉcrit : Output/ponderation_srcv_surfaces.csv\n")
