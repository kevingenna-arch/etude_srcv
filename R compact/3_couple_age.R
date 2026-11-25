# ============================================================================
#  ÉTUDE 3 — VIE EN COUPLE, ÂGE ET DÉCOMPOSITION DE LA BAISSE : le fichier compact
# ----------------------------------------------------------------------------
#  Reproduit la partie « ce qui explique la baisse » du bilan (page 3.1,
#  diaporama partie 5, synthèse section 2) : recul de la vie en couple (SRCV
#  et recensement), âge des couples, tension du logement, voisinage et prix,
#  puis les décompositions de la baisse de la fécondité : variante SRCV
#  2014-2025 (ensemble, quartiles, diplômes) et référence au recensement
#  2014-2023 (ensemble, diplômes, professions).
#
#  Fichier ENGENDRÉ par R compact/assembler_compacts.py à partir des scripts
#  de R/ (une section par script, code repris tel quel) : à régénérer après
#  toute modification d'un script plutôt qu'à corriger à la main.
#
#  À LANCER DEPUIS LA RACINE DU PROJET, en dernier :
#     Rscript "R compact/3_couple_age.R"
#  Les décompositions rassemblent les parts calculées dans les deux autres
#  fichiers : logement (L03, L04), politique familiale (P01, P06), offre
#  d'accueil (P14), extractions du recensement (L21).
#
#  Dépendances : socle R/00_*.R ; données Data/ (SRCV, recensements, zonage
#  A/B/C) ; Admin Express (F_ADMIN_EXPRESS) et DVF+ (DIR_DVF), hors dépôt.
# ============================================================================

# ── Sommaire ───────────────────────────────────────────────────────────────
#  C01  Vie en couple et naissances, au niveau des individus (SRCV)  (R/34_couple_naissances_individus.R)
#  C02  Vie en couple au recensement ; âge des couples  (R/66_vie_en_couple_recensement.R)
#  C03  Vie en couple et tension du logement, au canton-ou-ville  (R/67_vie_en_couple_canton.R)
#  C04  Tension du logement et voisinage : modèle spatial  (R/70_tension_voisinage.R)
#  C05  DVF+ : ventes de logements anciens par commune, 2014-2024  (R/71_dvf_communes.R)
#  C06  Prix des logements, vie en couple et premières naissances  (R/72_prix_voisinage.R)
#  C07  Décomposition SRCV 2014-2025 : graphique des parts  (R/39_graphique_parts_icf.R)
#  C08  Décomposition SRCV par quartile de niveau de vie et par diplôme  (R/41_decomposition_icf_par_quartile.R)  [période 2014]
#  C09  Graphiques de la décomposition SRCV par quartile et diplôme  (R/42_graphique_parts_icf_quartiles.R)
#  C10  Décomposition de référence au recensement, 2014-2023  (R/68_decomposition_recensement.R)
#  C11  Graphique de la décomposition de référence  (R/69_graphique_decomposition_recensement.R)

# ── Moteur ──────────────────────────────────────────────────────────────────
#  Réglages (variables d'environnement, à poser avant de lancer) :
#   COMPACT_SECTIONS   sections à exécuter, séparées par des virgules
#                      (ex. "L03,L04") ; vide = toutes, dans l'ordre du fichier
#   PERIODES_SRCV      périodes des sections marquées « SRCV » : "2014"
#                      (article et bilans, par défaut) ou "2006,2014" pour
#                      produire aussi les versions 2010-2025 de l'étude initiale
#   COMPACT_CONTINUER  "1" pour passer à la section suivante après une erreur
#  Chaque section s'exécute dans son propre environnement, comme un Rscript
#  séparé ; la période SRCV (ANNEE_DEBUT, ANNEE_BASE, ICF_BASE, suffixe des
#  sorties) est posée avant la section, puis remise à 2006, défaut de
#  00_config.R.
if (!file.exists("R/00_config.R"))
  stop("À lancer depuis la racine du projet (dossier etude_srcv) : ouvrir etude_srcv.Rproj.")
if (!identical(environment(), globalenv()))
  stop("À exécuter dans l'environnement global : Rscript, ou source() sans argument local.")
if (length(ls(globalenv())))
  message("⚠️ La session contient déjà ", length(ls(globalenv())), " objet(s). Pour reproduire les ",
          "résultats à coup sûr, relancer R (Ctrl+Maj+F10 dans RStudio) avant source(), ou passer par Rscript.")
Sys.setenv(SRCV_DEBUT = "2006")
source("R/00_prepa_fecondite.R")   # charge aussi 00_config.R et 00_utils.R
source("R/00_norme_peuplement.R")

SELECTION     <- trimws(strsplit(Sys.getenv("COMPACT_SECTIONS", ""), ",")[[1]])
SELECTION     <- SELECTION[SELECTION != ""]
PERIODES_SRCV <- as.integer(trimws(strsplit(Sys.getenv("PERIODES_SRCV", "2014"), ",")[[1]]))
CONTINUER     <- Sys.getenv("COMPACT_CONTINUER", "0") == "1"
BILAN         <- data.frame()
DEBUT         <- Sys.time()

fixer_periode <- function(debut) {
  Sys.setenv(SRCV_DEBUT = debut)
  a <- as.integer(debut)
  base <- if (a <= 2010) "2010" else as.character(a)
  assign("ANNEE_DEBUT", a, envir = globalenv())
  assign("ANNEE_BASE", base, envir = globalenv())
  assign("ICF_BASE", get(paste0("ICF_", base), envir = globalenv()), envir = globalenv())
  assign("SUFFIXE_PERIODE", if (a <= 2006) "" else paste0("_", a), envir = globalenv())
}

executer <- function(exprs, env)
  invisible(source(exprs = exprs, local = env, print.eval = TRUE, echo = FALSE))

#  Bloc partagé : code emprunté par plusieurs sections, exécuté dans
#  l'environnement de la section qui l'appelle (comme le source() d'origine).
bloc <- function(code) {
  exprs <- as.list(substitute(code))[-1]
  function(env = parent.frame()) executer(exprs, env)
}

section <- function(id, titre, code, periode = NULL, isole = TRUE) {
  if (length(SELECTION) && !(id %in% SELECTION)) return(invisible(NULL))
  exprs <- as.list(substitute(code))[-1]
  periodes <- if (identical(periode, "SRCV")) PERIODES_SRCV else periode
  for (p in if (is.null(periodes)) list(NULL) else as.list(periodes)) {
    if (!is.null(p)) fixer_periode(p)
    cat("\n\n", strrep("═", 78), "\n  ", id, " · ", titre,
        if (!is.null(p)) paste0("   [période SRCV ", p, "]"), "\n", strrep("═", 78), "\n", sep = "")
    env <- if (isole) new.env(parent = globalenv()) else globalenv()
    avant <- ls(globalenv(), all.names = TRUE)
    t0 <- Sys.time()
    statut <- tryCatch({ executer(exprs, env); "ok" }, error = function(e) {
      message("\n✗ ", id, " : ", conditionMessage(e))
      if (!CONTINUER) stop("Arrêt à la section ", id, " (COMPACT_CONTINUER=1 pour continuer).", call. = FALSE)
      "erreur"
    })
    if (!isole) {   # section exécutée dans l'environnement global : on retire ce qu'elle y a créé
      nouveaux <- setdiff(ls(globalenv(), all.names = TRUE), avant)
      rm(list = nouveaux[!startsWith(nouveaux, ".")], envir = globalenv())
    }
    duree <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
    cat("── ", id, " : ", statut, " en ", duree, " min\n", sep = "")
    BILAN <<- rbind(BILAN, data.frame(section = id, periode = if (is.null(p)) "" else p,
                                      statut = statut, minutes = duree))
    fixer_periode(2006)
  }
  invisible(NULL)
}

bilan_final <- function() {
  cat("\n\n", strrep("═", 78), "\n  Bilan : ", nrow(BILAN), " section(s) en ",
      round(as.numeric(difftime(Sys.time(), DEBUT, units = "mins")), 1), " min\n", strrep("═", 78), "\n", sep = "")
  if (nrow(BILAN)) print(BILAN, row.names = FALSE)
}


# ────────────────────────────────────────────────────────────────────────────
#  BLOCS PARTAGÉS
# ────────────────────────────────────────────────────────────────────────────

# ════════════════════════════════════════════════════════════════════════════
#  Bloc partagé bloc_38_donnees
#  Script 38 (fichier 2), §0-§1 : couples SRCV et gain d'un enfant (cache OpenFisca).
#  Utilisé par C08 (script 41).
# ════════════════════════════════════════════════════════════════════════════
bloc_38_donnees <- bloc({
# ============================================================================
#  SRCV — 38. Quelle part de la baisse de la fécondité tient à la politique
#             familiale ? Même démarche que pour le logement (23 §5).
# ----------------------------------------------------------------------------
#  Les prestations REÇUES ne peuvent pas entrer dans le modèle : la naissance
#  les déclenche (PAJE, prime, allocations), comme elle faisait baisser le
#  niveau de vie mesuré. On mesure donc l'INCITATION : ce qu'un enfant de plus
#  rapporterait au couple, avant la naissance, selon le barème.
#
#  1. Gain d'un enfant supplémentaire simulé par OpenFisca (local, script
#     38_gain_enfant_openfisca.py) : allocations familiales, complément
#     familial, allocation de base et prime de la PAJE, quotient familial.
#     Entrées : revenu hors prestations (× COEF_IMPOSABLE, approximation du
#     revenu imposable), nombre d'actifs occupés (répartition du revenu entre
#     les parents), âges des enfants déjà présents (fichiers individus).
#     Deux gains par couple : sous le barème de son année (`gain`) et sous un
#     barème FIXE, celui de 2014 en euros constants (`gain_ref`).
#  2. Modèle : celui de 23, plus `gain` ET `gain_ref`. Le gain dépend du
#     revenu, de l'activité et des enfants déjà nés, qui ont leur propre lien
#     avec la natalité : à barème fixe, cette dépendance passe par `gain_ref`.
#     L'effet de `gain` n'est alors identifié que par les RÉFORMES (PAJE 2014
#     et 2018, modulation des allocations en 2015, plafonds du quotient
#     familial), qui ont touché des familles différentes à des dates
#     différentes — démarche des « instruments simulés » (Currie et Gruber,
#     1996). Sans `gain_ref`, l'effet sort négatif : pur effet de structure.
#  3. Contrefactuel : on donne aux couples de 2025 le gain que leur aurait
#     procuré le barème de 2010 ou de 2014 (en euros constants), `gain_ref`
#     inchangé, et on re-prédit.
#
#  ⚠️ Couples supposés mariés (quotient familial commun) ; services (crèche),
#     congé parental et complément de mode de garde exclus : ils dépendent
#     d'un choix et ne sont pas observables dans SRCV.
#  Sorties : Output/gain_enfant_openfisca.csv (simulations, réutilisées d'un
#            passage à l'autre), Output/politique_familiale_*.csv (suffixées
#            selon SRCV_DEBUT)
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()
IPC <- charger_ipc()

PYTHON          <- "C:/Users/kgenn/of/Scripts/python.exe"
COEF_IMPOSABLE  <- 1.10     # revenu imposable / revenu disponible hors prestations
BAREME_REF      <- 2014     # barème fixe de `gain_ref`
BAREMES_CF      <- c(2010, 2014)

# ── §0 Données : champ de 23, plus l'âge des enfants ───────────────────────
df <- bind_rows(millesimes_prepares(restreindre = TRUE)) %>%
  mutate(
    annee_num       = as.integer(annee),
    naiss01         = as.integer(naissance == "Oui"),
    cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
    niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
    surface_10      = surface / 10,
    nv_10k          = niveau_vie_reel / 10000,
    rang            = if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+"),
    cle             = paste(annee, normaliser_id(id), sep = "_"),
    across(where(is.factor), ~ factor(as.character(.))),
    statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                         "Proprietaire_non_accedant"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0)

# Enfants de moins de 21 ans (âge limite des allocations) ; le nouveau-né,
# le plus jeune, est retiré : seuls comptent les enfants d'AVANT la naissance.
enfants <- imap_dfr(VAGUES[unique(df$annee)], function(cfg, an) {
  ind <- lire_srcv(cfg$ind)
  tibble(cle = paste(an, cle_menage_ind(ind), sep = "_"), age = ages_individus(ind, an),
         lien = trimws(as.character(ind$LIENPREF))) %>%
    filter(lien %in% c("02", "2"), !is.na(age), age >= 0, age <= 20)
}) %>%
  inner_join(df %>% select(cle, naiss01), by = "cle") %>%
  arrange(cle, age) %>% group_by(cle) %>%
  filter(row_number() > first(naiss01)) %>%
  summarise(ages = paste(age, collapse = ";"), benjamin = min(age), .groups = "drop")

df <- df %>% left_join(enfants, by = "cle") %>%
  mutate(ages = coalesce(ages, ""),
         benjamin_3 = factor(case_when(is.na(benjamin) ~ "Aucun", benjamin < 3 ~ "Moins de 3 ans",
                                       TRUE ~ "3 ans ou plus")),
         revenu_imp = pmax(revenu_hp, 0) * COEF_IMPOSABLE,
         part1      = if_else(coalesce(nactocc, 0) >= 2, 0.55, 1))
cat("Champ :", nrow(df), "couples |", sum(df$naiss01), "naissances | âges des enfants",
    "trouvés pour", round(100 * mean(df$ages != "" | df$nb_enf_avant == 0), 1), "%\n")

# ── §1 Simulation OpenFisca (seules les situations manquantes sont simulées)
#  Clés : `cle` = barème de l'année ; `cle_baremeAAAA` = barème AAAA, revenus
#  ramenés en euros de AAAA.
sous_bareme <- function(d, b) d %>%
  transmute(cle = paste0(cle, "_bareme", b), legis = b,
            revenu = round(deflater(revenu_imp, annee_num, IPC, base = b)), part1, ages)
entree <- bind_rows(
  df %>% transmute(cle, legis = annee_num, revenu = round(revenu_imp), part1, ages),
  sous_bareme(df, BAREME_REF),
  map_dfr(setdiff(BAREMES_CF, BAREME_REF), ~ sous_bareme(filter(df, annee == "2025"), .x)))

f_in <- "Output/gain_enfant_entree.csv"; f_out <- "Output/gain_enfant_openfisca.csv"
deja <- if (file.exists(f_out)) read_csv(f_out, show_col_types = FALSE) else NULL
manque <- if (is.null(deja)) entree else anti_join(entree, deja, by = c("cle", "legis"))
if (nrow(manque)) {
  cat("Simulation OpenFisca :", nrow(manque), "situations\n")
  write_csv(manque, f_in)
  f_tmp <- "Output/gain_enfant_openfisca_lot.csv"
  code <- system2(PYTHON, c("-X", "utf8", "R/38_gain_enfant_openfisca.py", f_in, f_tmp))
  if (code != 0) stop("Simulation OpenFisca en échec (code ", code, ")")
  deja <- bind_rows(deja, read_csv(f_tmp, show_col_types = FALSE))
  write_csv(deja, f_out); file.remove(f_tmp)
}
gains <- deja %>%
  semi_join(entree, by = c("cle", "legis")) %>%
  mutate(across(c(af, cf, paje_base, paje_naissance, ir, gain),
                ~ deflater(.x, legis, IPC, base = 2025), .names = "{.col}_reel"))

propre <- gains %>% filter(!grepl("_bareme", cle)) %>% select(cle, ends_with("_reel"))
reference <- gains %>% filter(grepl(paste0("_bareme", BAREME_REF, "$"), cle)) %>%
  transmute(cle = sub("_bareme[0-9]+$", "", cle), gain_ref_1k = gain_reel / 1000)
df <- df %>% left_join(propre, by = "cle") %>% left_join(reference, by = "cle") %>%
  mutate(gain_1k = gain_reel / 1000)
stopifnot(!anyNA(df$gain_1k), !anyNA(df$gain_ref_1k))

})

# ════════════════════════════════════════════════════════════════════════════
#  Bloc partagé bloc_38_gain_moyen
#  Script 38, gain moyen par vague (fin du §1). Utilisé par C08.
# ════════════════════════════════════════════════════════════════════════════
bloc_38_gain_moyen <- bloc({
# Gain moyen par vague et par rang (euros de 2025)
desc <- df %>% group_by(annee, rang) %>%
  summarise(n = n(), gain_moyen = weighted.mean(gain_reel, poids),
            af = weighted.mean(af_reel, poids), cf = weighted.mean(cf_reel, poids),
            paje_base = weighted.mean(paje_base_reel, poids),
            prime = weighted.mean(paje_naissance_reel, poids),
            quotient_familial = weighted.mean(ir_reel, poids),
            gain_bareme_ref = 1000 * weighted.mean(gain_ref_1k, poids), .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x)))
cat("\nGain d'un enfant supplémentaire, € de 2025 par an :\n")
print(as.data.frame(desc), row.names = FALSE)
ecrire(desc, "Output/politique_familiale_gain_par_vague.csv")

})

# ════════════════════════════════════════════════════════════════════════════
#  Bloc partagé bloc_70_geographie
#  Script 70, §0-§2 : géographie mixte, couronnes, données de vie en couple
#  et de naissance. Utilisé par C04 (script 70) et C06 (script 72).
# ════════════════════════════════════════════════════════════════════════════
bloc_70_geographie <- bloc({
# ============================================================================
#  70. Tension du logement et voisinage : modèle spatial sur une géographie
#      mixte (recensements 2014, 2019, 2023)
# ----------------------------------------------------------------------------
#  Le script 67 compare les cantons-ou-villes selon leur propre tension. Ici on
#  ajoute la tension des territoires voisins, sur trois échelles :
#   - MIXTE : la commune quand le recensement la donne (communes découpées en
#     IRIS, connues aux trois millésimes), sinon le reste du canton-ou-ville
#     (ses autres communes) ;
#   - canton-ou-ville ;
#   - aire d'attraction des villes (AAV 2020) ; hors attraction des villes, le
#     canton reste une unité. Les départs du centre vers la périphérie restent
#     à l'intérieur d'une aire : un effet qui tient à cette échelle n'est pas
#     qu'un tri résidentiel. Un effet qui grandit quand l'unité rétrécit en est
#     un.
#  Modèle SLX (décalage spatial des explicatives) : l'évolution depuis 2014
#  dépend de la tension de l'unité et de celle des unités voisines, en
#  couronnes autour de leur centre (chef-lieu de la commune, ou centre de
#  population du reste du canton) : 0-20 km et 20-50 km (0-50 km pour les
#  aires), moyennes pondérées par la population légale. Effet « uniforme » :
#  somme des coefficients, l'effet d'une tension plus forte partout.
#  Issues : femmes et hommes de 25 à 29 ans en couple ; taux de première
#  naissance des couples sans enfant (femme de 20 à 44 ans), tous puis
#  installés (même logement un an plus tôt, IRAN = 1).
#  Tension : part de la population en zone A bis, A ou B1 (zonage A/B/C 2022) ;
#  variante interne (couples sans enfant de 25-34 ans sans place, 2014) aux
#  échelles du canton et de l'aire. Effets fixes : unité + âge x millésime,
#  puis + département x millésime ; erreurs-types groupées par département.
#  Interdépendance (§5) : I de Moran et modèle de Durbin spatial (SDM) sur
#  l'évolution 2014-2023 de la part en couple des femmes de 25-29 ans, par
#  unité mixte (voisines à moins de 20 km, au moins les 4 plus proches).
#
#  ⚠️ Comparaison de territoires : la tension (zonage de 2022) est fixe ; on
#     identifie des évolutions différentes selon la tension, pas un effet
#     causal. Le SDM distingue mal une vraie diffusion d'un choc commun.
#  Entrées : Data/recensement/FD_INDCVI_*, extraits du script 48,
#            Data/zonage/ (zonage A/B/C 2022, table d'appartenance Insee 2022),
#            Admin Express COG CARTO 2025 (IGN, F_ADMIN_EXPRESS)
#  Sorties : Data/recensement/_extrait/cohabitation_mixte.rds (cache),
#            Output/tension_voisinage.csv
# ============================================================================

suppressPackageStartupMessages({library(data.table); library(fixest); library(readxl); library(sf)
                                library(spdep); library(spatialreg)})
setFixest_nthreads(1); setFixest_notes(FALSE)   # un seul fil : voir R/57_erfs_preparation.R

ANS      <- c("2014", "2019", "2023")
FICHIERS <- c("2014" = "FD_INDCVI_2014.txt", "2019" = "FD_INDCVI_2019.csv", "2023" = "FD_INDCVI_2023.csv")
F_CELL   <- file.path(DIR_RP, "_extrait", "cohabitation_mixte.rds")
ville    <- function(code) fcase(startsWith(code, "751"), "75056", startsWith(code, "6938"), "69123",
                                 startsWith(code, "132"), "13055", default = code)
harmoniser <- function(x) dplyr::recode(x, "75ZZ" = "7599", "69ZZ" = "6999")   # comme au script 67
TENDU    <- c("Abis", "A", "B1")

# ── §0 Extraction : personnes de 20 à 34 ans, par commune connue et canton ─
if (!file.exists(F_CELL)) {
  ext <- lapply(ANS, function(an) {
    t0 <- Sys.time()
    x <- fread(file.path(DIR_RP, FICHIERS[[an]]), sep = ";", colClasses = "character", showProgress = FALSE,
               select = c("CANTVILLE", "AGEREV", "SEXE", "IPONDI", "DEPT", "IRIS", "METRODOM", "MOCO"))
    x <- x[METRODOM == "M"]
    x[, `:=`(age = as.integer(AGEREV), w = as.numeric(IPONDI), cantville = harmoniser(CANTVILLE),
             commune = fifelse(substr(IRIS, 1, 1) == "Z", NA_character_, ville(substr(IRIS, 1, 5))))]
    pop <- x[, .(pop = sum(w)), by = .(cantville, commune)][, annee := an]
    x <- x[age >= 20 & age <= 34]
    x[, cohab := fcase(MOCO %in% c("21", "22"), "En couple", MOCO %in% c("11", "12"), "Chez ses parents",
                       MOCO == "32", "Seul", default = "Autre")]
    cel <- x[, .(n = sum(w), obs = .N), by = .(sexe = SEXE, age, cohab, cantville, commune, dept = DEPT)][, annee := an]
    cat(an, ":", nrow(x), "personnes de 20 à 34 ans,", nrow(cel), "cellules ;",
        round(difftime(Sys.time(), t0, units = "secs")), "s\n")
    rm(x); gc(verbose = FALSE)
    list(cel = cel, pop = pop)
  })
  saveRDS(list(cel = rbindlist(lapply(ext, `[[`, "cel")), pop = rbindlist(lapply(ext, `[[`, "pop"))), F_CELL)
}
E <- readRDS(F_CELL)

# ── §1 Géographie : unités mixtes, cantons, aires ──────────────────────────
#  Communes connues aux trois millésimes : unités propres ; les autres forment le reste de leur canton.
K <- as_tibble(E$pop) %>% filter(!is.na(commune)) %>% distinct(annee, commune) %>% count(commune) %>%
  filter(n == length(ANS)) %>% pull(commune)
unite_de <- function(commune, cantville) if_else(!is.na(commune) & commune %in% K, paste0("C", commune), paste0("R", cantville))
cat("Communes connues aux trois millésimes :", length(K), "\n")

pts <- st_read(F_ADMIN_EXPRESS, layer = "chef_lieu_de_commune", quiet = TRUE)
xy  <- st_coordinates(pts) / 1000                                    # Lambert-93, en km
com <- read_excel(file.path("Data", "zonage", "table-appartenance-geo-communes-2022.xlsx"), sheet = "COM", skip = 5) %>%
  filter(substr(CODGEO, 1, 2) != "97") %>% transmute(code = CODGEO, cantville = CANOV, dep = DEP, aav = AAV2020) %>%
  left_join(tibble(code = pts$code_insee_de_la_commune, x = xy[, 1], y = xy[, 2]), by = "code") %>%
  left_join(st_read(F_ADMIN_EXPRESS, query = "SELECT code_insee, population FROM commune", quiet = TRUE) %>%
              st_drop_geometry() %>% transmute(code = code_insee, pop_ae = population), by = "code") %>%
  left_join(read.csv(file.path("Data", "zonage", "zonage-abc-communes-2022.csv"), colClasses = "character",
                     encoding = "UTF-8") %>% transmute(code = id, tendu = 100 * (zonage %in% TENDU)), by = "code") %>%
  mutate(unite = if_else(code %in% K, paste0("C", code), paste0("R", cantville)))
cat("Communes de la table 2022 sans chef-lieu ou population en 2025 (fusionnées depuis) :",
    sum(is.na(com$x) | is.na(com$pop_ae)), "sur", nrow(com), "\n")
com <- com %>% filter(!is.na(x), !is.na(pop_ae), pop_ae > 0)
majo <- function(v, w) names(which.max(tapply(w, v, sum)))
agreger <- function(d, cle) d %>% group_by(unite = .data[[cle]]) %>%
  summarise(x = weighted.mean(x, pop_ae), y = weighted.mean(y, pop_ae), tendu = weighted.mean(tendu, pop_ae, na.rm = TRUE),
            dep = majo(dep, pop_ae), cantville = majo(cantville, pop_ae), aav = majo(aav, pop_ae),
            pop_ae = sum(pop_ae), .groups = "drop")
u_mixte  <- agreger(com, "unite") %>%
  mutate(aire = if_else(aav == "000", paste0("H", cantville), paste0("A", aav)))   # hors attraction : le canton
u_canton <- agreger(com %>% mutate(k = paste0("K", cantville)), "k")
u_aire   <- u_mixte %>% group_by(unite = aire) %>%
  summarise(x = weighted.mean(x, pop_ae), y = weighted.mean(y, pop_ae), tendu = weighted.mean(tendu, pop_ae, na.rm = TRUE),
            dep = majo(dep, pop_ae), pop_ae = sum(pop_ae), .groups = "drop")

#  Couronnes : moyenne de la tension des autres unités dont le centre est à moins de b km, pondérée par la population.
couronnes <- function(u, bornes, var = "tendu") {
  D <- sqrt(outer(u$x, u$x, "-")^2 + outer(u$y, u$y, "-")^2); diag(D) <- Inf
  t <- u[[var]]; ok <- !is.na(t); lo <- c(0, head(bornes, -1))
  for (k in seq_along(bornes)) {
    M <- (D >= lo[k] & D < bornes[k]) * matrix(u$pop_ae * ok, nrow(u), nrow(u), byrow = TRUE)
    s <- rowSums(M)
    u[[paste0(var, "_r", k)]] <- if_else(s > 0, as.vector(M %*% coalesce(t, 0)) / s, 0)   # couronne vide : 0
    cat(sprintf("  %s, couronne %g-%g km : %d unités sans voisine\n", var, lo[k], bornes[k], sum(s == 0)))
  }
  u
}
cat("\nCouronnes :\n")
u_mixte <- couronnes(u_mixte, c(20, 50)); u_canton <- couronnes(u_canton, c(20, 50)); u_aire <- couronnes(u_aire, 50)

#  Tension interne (2014), aux échelles du canton et de l'aire
cp14 <- readRDS(file.path(DIR_RP, "_extrait", "couples_RP2014.rds")) %>%
  filter(metrodom == "M", !is.na(pieces), nb_enf_avant == 0, age_femme >= 25, age_femme <= 34) %>%
  mutate(cantville = harmoniser(sub(" .*", "", hh)), unite = unite_de(commune, cantville)) %>%
  left_join(u_mixte %>% select(unite, aire), by = "unite")
interne <- function(cle) cp14 %>% group_by(u = .data[[cle]]) %>%
  summarise(interne = 100 * sum(poids[place != PLACE[1]]) / sum(poids), .groups = "drop")
u_canton <- u_canton %>% left_join(interne("cantville") %>% mutate(u = paste0("K", u)), by = c("unite" = "u")) %>%
  couronnes(c(20, 50), "interne")
u_aire <- u_aire %>% left_join(interne("aire"), by = c("unite" = "u")) %>% couronnes(50, "interne")
for (u in list(u_mixte, u_canton, u_aire)) cat("Unités :", nrow(u), "| corrélation tension / couronne 1 :",
                                               round(cor(u$tendu, u$tendu_r1, use = "complete.obs"), 2), "\n")

# ── §2 Données : personnes de 25 à 29 ans, couples sans enfant ─────────────
attacher <- function(d) d %>%
  mutate(unite = unite_de(commune, cantville), canton = paste0("K", cantville)) %>%
  left_join(u_mixte %>% select(unite, aire, m_t = tendu, m_r1 = tendu_r1, m_r2 = tendu_r2), by = "unite") %>%
  left_join(u_canton %>% select(canton = unite, c_t = tendu, c_r1 = tendu_r1, c_r2 = tendu_r2,
                                c_i = interne, c_i1 = interne_r1, c_i2 = interne_r2), by = "canton") %>%
  left_join(u_aire %>% select(aire = unite, a_t = tendu, a_r1 = tendu_r1, a_i = interne, a_i1 = interne_r1), by = "aire") %>%
  mutate(across(c(m_t:m_r2, c_t:c_i2, a_t:a_i1), ~ .x / 10))        # pour 10 points de tension
pers <- as_tibble(E$cel) %>% filter(age %in% 25:29) %>%
  mutate(sexe = if_else(sexe == "2", "Femmes", "Hommes"), couple = cohab == "En couple", seul = cohab == "Seul",
         parents = cohab == "Chez ses parents") %>% attacher()
naiss <- map_dfr(ANS, ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", nb_enf_avant == 0, age_femme >= 20, age_femme <= 44) %>%
  transmute(annee, n = poids, naiss01, age = age_femme, installe = iran == "1", commune, dept,
            cantville = harmoniser(sub(" .*", "", hh))) %>% attacher()
for (nm in c("pers", "naiss")) {
  d <- get(nm)
  cat(sprintf("%s : poids sans unité mixte %.2f %%, sans canton %.2f %%, sans aire %.2f %%\n", nm,
              100 * sum(d$n[is.na(d$m_t)]) / sum(d$n), 100 * sum(d$n[is.na(d$c_t)]) / sum(d$n), 100 * sum(d$n[is.na(d$a_t)]) / sum(d$n)))
}

})


# ────────────────────────────────────────────────────────────────────────────
#  SECTIONS
# ────────────────────────────────────────────────────────────────────────────

# ════════════════════════════════════════════════════════════════════════════
#  C01 · Vie en couple et naissances, au niveau des individus (SRCV)
#  Script d'origine : R/34_couple_naissances_individus.R
#  Période SRCV : sans objet
#  Rôle : Part du recul de la vie en couple dans la décomposition SRCV (C07).
#  Écrit dans Output/ : couple_naissances_individus.csv
# ════════════════════════════════════════════════════════════════════════════
section("C01", "Vie en couple et naissances, au niveau des individus (SRCV)", {
# ============================================================================
#  SRCV — 34. Vie en couple et naissances, au niveau des individus
# ----------------------------------------------------------------------------
#  Les modèles de l'étude portent sur les couples constitués : ils ne voient
#  pas la marge de la mise en couple. Ce script part des fichiers INDIVIDUS et
#  prend toutes les femmes de 15 à 49 ans, y compris celles qui vivent chez
#  leurs parents ou hors couple.
#
#  - En couple : COUPLE = 1 (en couple avec une personne du logement).
#    COUPLE = 2 (couple non cohabitant) est compté hors couple.
#  - Naissance : la femme est la mère (RB230) d'un enfant du ménage né l'année
#    d'enquête ou la précédente. Même définition à toutes les vagues, ce qui
#    évite la rupture de mesure de 2018-2022 ; RB230 manque en 2018, vague
#    donc exclue des naissances.
#  - Pondération : poids du ménage DB090 (RB050 = DB090 dans les fichiers) ;
#    2022 et 2023 écartées des statistiques pondérées (anomalie de pondération).
#    Ménages à mensualité aberrante écartés (MENSUALITE_MAX).
#  - Décomposition (Kitagawa) de l'écart de taux de naissance entre 2014 et
#    2024-2025 : structure par âge, vie en couple à âge donné, natalité à âge
#    et statut de couple donnés. Variante par taille d'unité urbaine.
#  Sortie : Output/couple_naissances_individus.csv
# ============================================================================

suppressPackageStartupMessages(library(tidyverse))

AGES <- c(14, 24, 29, 34, 39, 49)
LIB_AGES <- c("15-24", "25-29", "30-34", "35-39", "40-49")

charger_femmes <- function(an) {
  cfg <- VAGUES[[an]]
  v <- cfg$vars
  m <- lire_srcv(cfg$men)
  men <- tibble(id_men  = normaliser_id(m[[v[["id"]]]]),
                poids   = num(m[[v[["poids"]]]]),
                remb    = coalesce(num(m[[v[["rembours"]]]]), 0),
                densite = recode_densite(m[[v[["tuu"]]]], cfg$tuu_type)) %>%
    filter(!is.na(poids), poids > 0, remb <= MENSUALITE_MAX)

  i <- lire_srcv(cfg$ind)
  names(i) <- toupper(names(i))
  i <- i %>% mutate(id_men = cle_menage_ind(i), rb030 = trimws(as.character(RB030)),
                    age = ages_individus(i, an), anais = num(ANAIS),
                    sexe = trimws(as.character(SEXE)), couple = num(COUPLE),
                    lienpref = trimws(as.character(LIENPREF)),
                    mere_ici = num(MER1E) == 1, pere_ici = num(PER1E) == 1)
  meres <- if ("RB230" %in% names(i))
    i %>% filter(anais >= as.integer(an) - 1, !is.na(RB230)) %>%
      transmute(rb030 = trimws(as.character(RB230))) %>% distinct() %>% mutate(naiss = 1L)
  else NULL

  f <- i %>% filter(sexe == "2", age >= 15, age <= 49) %>%
    inner_join(men, by = "id_men") %>%
    mutate(annee = an,
           en_couple = coalesce(couple == 1, FALSE),
           chez_parents = !lienpref %in% c("00", "01") & (coalesce(mere_ici, FALSE) | coalesce(pere_ici, FALSE)),
           age_cl = cut(age, AGES, labels = LIB_AGES))
  if (is.null(meres)) f$naiss <- NA_integer_
  else f <- f %>% left_join(meres, by = "rb030") %>% mutate(naiss = coalesce(naiss, 0L))
  f %>% select(annee, id_men, age, age_cl, en_couple, chez_parents, naiss, densite, poids)
}

f <- map_dfr(c("2014", "2018", "2022", "2023", "2024", "2025"), charger_femmes)
cat("Femmes 15-49 ans :", nrow(f), "| naissances (N ou N-1) :", sum(f$naiss, na.rm = TRUE), "\n")

fp <- f %>% filter(!annee %in% c("2022", "2023")) %>%
  mutate(periode = if_else(annee %in% c("2024", "2025"), "2024-2025", annee))
wm <- function(x, w) 100 * sum(x * w) / sum(w)
res <- list()
ajouter <- function(x, bloc) res[[length(res) + 1]] <<- mutate(x, bloc = bloc, .before = 1)

# ── 1. Vie en couple et cohabitation parentale ──────────────────────────────
ajouter(fp %>% group_by(annee) %>%
          summarise(n = n(), en_couple = wm(en_couple, poids), chez_parents = wm(chez_parents, poids),
                    femmes_M = sum(poids) / 1e6, .groups = "drop") %>%
          pivot_longer(-annee, names_to = "indicateur", values_to = "valeur") %>%
          rename(colonne = annee) %>% mutate(cle = "Ensemble"), "1. Femmes 15-49 ans")
ajouter(fp %>% group_by(annee, cle = as.character(age_cl)) %>%
          summarise(en_couple = wm(en_couple, poids), chez_parents = wm(chez_parents, poids),
                    .groups = "drop") %>%
          pivot_longer(c(en_couple, chez_parents), names_to = "indicateur", values_to = "valeur") %>%
          rename(colonne = annee), "1. Par classe d'age")
ajouter(fp %>% filter(!is.na(densite)) %>% group_by(annee, cle = as.character(densite)) %>%
          summarise(en_couple = wm(en_couple, poids), .groups = "drop") %>%
          mutate(indicateur = "en_couple") %>% rename(colonne = annee, valeur = en_couple),
        "1. Par taille d'unite urbaine")

# ── 2. Taux de naissance (deux années de naissances), 2014 et 2024-2025 ─────
fn <- fp %>% filter(periode %in% c("2014", "2024-2025"))
ajouter(fn %>% group_by(colonne = periode) %>%
          summarise(n = n(), naissances = sum(naiss), taux = wm(naiss, poids), .groups = "drop") %>%
          pivot_longer(c(n, naissances, taux), names_to = "indicateur", values_to = "valeur") %>%
          mutate(cle = "Ensemble"), "2. Taux de naissance (%)")
ajouter(fn %>% group_by(colonne = periode, cle = if_else(en_couple, "En couple", "Hors couple")) %>%
          summarise(taux = wm(naiss, poids), part_naissances = sum(naiss * poids), .groups = "drop") %>%
          group_by(colonne) %>% mutate(part_naissances = 100 * part_naissances / sum(part_naissances)) %>%
          ungroup() %>% pivot_longer(c(taux, part_naissances), names_to = "indicateur", values_to = "valeur"),
        "2. Selon la vie en couple")

# ── 3. Décomposition de Kitagawa 2014 -> 2024-2025 ──────────────────────────
#  Cellules âge x statut de couple. Écart = effet de composition + effet de
#  taux ; la composition est scindée en structure par âge et vie en couple à
#  âge donné.
kitagawa <- function(d, groupe) {
  cel <- d %>% group_by(periode, age_cl, g = {{ groupe }}) %>%
    summarise(w = sum(poids), b = sum(naiss * poids), .groups = "drop") %>%
    group_by(periode) %>% mutate(s = w / sum(w), r = b / w) %>% ungroup() %>%
    select(periode, age_cl, g, s, r) %>%
    pivot_wider(names_from = periode, values_from = c(s, r), values_fill = 0)
  names(cel) <- sub("2024-2025", "B", sub("2014", "A", names(cel)))
  rA <- sum(cel$s_A * cel$r_A); rB <- sum(cel$s_B * cel$r_B)
  compo <- sum((cel$s_B - cel$s_A) * (cel$r_A + cel$r_B) / 2)
  taux  <- sum((cel$r_B - cel$r_A) * (cel$s_A + cel$s_B) / 2)
  ag <- cel %>% group_by(age_cl) %>%
    summarise(aA = sum(s_A), aB = sum(s_B),
              RA = sum(s_A * r_A) / sum(s_A), RB = sum(s_B * r_B) / sum(s_B), .groups = "drop")
  age <- sum((ag$aB - ag$aA) * (ag$RA + ag$RB) / 2)
  tibble(indicateur = c("Taux 2014 (%)", "Taux 2024-2025 (%)", "Ecart relatif (%)",
                        "Part : structure par age (%)", "Part : groupe a age donne (%)",
                        "Part : natalite a age et groupe donnes (%)"),
         valeur = c(100 * rA, 100 * rB, 100 * (rB / rA - 1),
                    100 * age / (rB - rA), 100 * (compo - age) / (rB - rA), 100 * taux / (rB - rA)))
}
#  Effet de composition à taux fixés : variation relative du taux agrégé que
#  produirait le seul passage des structures 2014 aux structures 2024-2025,
#  les taux par cellule restant ceux d'une période. Ne dépend pas du niveau
#  des taux mesurés, que la refonte de l'échantillon en 2022 (fichiers FPR)
#  semble abaisser : le taux mesuré baisse bien plus que l'ICF entre 2014 et
#  2024-2025, mais à peu près comme lui entre 2022 et 2025.
composition_fixe <- function(d, groupe) {
  cel <- d %>% group_by(periode, age_cl, g = {{ groupe }}) %>%
    summarise(w = sum(poids), b = sum(naiss * poids), .groups = "drop") %>%
    group_by(periode) %>% mutate(s = w / sum(w), r = b / w) %>% ungroup()
  sA <- cel %>% filter(periode == "2014") %>% select(age_cl, g, sA = s)
  sB <- cel %>% filter(periode == "2024-2025") %>% select(age_cl, g, sB = s)
  aB <- sB %>% group_by(age_cl) %>% summarise(aB = sum(sB), .groups = "drop")
  map_dfr(c("2014", "2024-2025"), function(per) {
    r <- cel %>% filter(periode == per) %>% select(age_cl, g, r)
    x <- sA %>% full_join(sB, by = c("age_cl", "g")) %>% left_join(r, by = c("age_cl", "g")) %>%
      left_join(aB, by = "age_cl") %>% mutate(across(c(sA, sB, r), ~ coalesce(.x, 0)))
    # Structure du groupe à âge donné de 2024-2025, âges de 2014 -> isole le groupe
    x <- x %>% group_by(age_cl) %>% mutate(aA = sum(sA), qA = sA / aA, qB = sB / aB) %>% ungroup()
    ref <- sum(x$sA * x$r)
    tibble(indicateur = c(paste0("Composition totale, taux ", per, " (% du taux)"),
                          paste0("Composition par le groupe a age donne, taux ", per, " (% du taux)"),
                          paste0("Idem, en part de la baisse de l'ICF (%)  [taux ", per, "]")),
           valeur = c(100 * (sum(x$sB * x$r) / ref - 1),
                      100 * (sum(x$aA * x$qB * x$r) / ref - 1),
                      100 * (sum(x$aA * x$qB * x$r) / ref - 1) / (ICF_2025 / ICF_2014 - 1)))
  })
}
ajouter(composition_fixe(fn, if_else(en_couple, "En couple", "Hors couple")) %>%
          mutate(cle = "Groupe = vie en couple", colonne = "2014 -> 2024-2025"), "4. Composition a taux fixes")
ajouter(composition_fixe(fn %>% filter(!is.na(densite)), as.character(densite)) %>%
          mutate(cle = "Groupe = taille d'unite urbaine", colonne = "2014 -> 2024-2025"), "4. Composition a taux fixes")

ajouter(kitagawa(fn, if_else(en_couple, "En couple", "Hors couple")) %>%
          mutate(cle = "Groupe = vie en couple", colonne = "2014 -> 2024-2025"), "3. Decomposition")
ajouter(kitagawa(fn %>% filter(!is.na(densite)), as.character(densite)) %>%
          mutate(cle = "Groupe = taille d'unite urbaine", colonne = "2014 -> 2024-2025"), "3. Decomposition")

# Contrôle de la mesure : taux non pondéré par vague, toutes vagues (la
# pondération de 2022-2023 est faussée, pas les comptages).
ajouter(f %>% filter(annee != "2018") %>% group_by(colonne = annee) %>%
          summarise(valeur = 100 * mean(naiss), .groups = "drop") %>%
          mutate(cle = "Ensemble", indicateur = "taux non pondere"), "5. Controle de la mesure")
ajouter(f %>% group_by(colonne = annee) %>%
          summarise(valeur = 100 * mean(en_couple), .groups = "drop") %>%
          mutate(cle = "Ensemble", indicateur = "en couple, non pondere"), "5. Controle de la mesure")

sortie <- bind_rows(res) %>% mutate(valeur = round(valeur, 2)) %>%
  select(bloc, cle, indicateur, colonne, valeur)
print(as.data.frame(sortie), row.names = FALSE)
cat("\nPour comparaison : ICF 2014 =", ICF_2014, ", 2025 =", ICF_2025,
    sprintf("(%.1f %%)\n", 100 * (ICF_2025 / ICF_2014 - 1)))
write_csv(sortie, "Output/couple_naissances_individus.csv")
cat("Exporte : Output/couple_naissances_individus.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  C02 · Vie en couple au recensement ; âge des couples
#  Script d'origine : R/66_vie_en_couple_recensement.R
#  Période SRCV : sans objet
#  Rôle : Bilan 3.1 (la vie en couple recule partout, premier enfant), diaporama, synthèse ;
#         §2 bis : âge des couples. Relu par C10.
# ════════════════════════════════════════════════════════════════════════════
section("C02", "Vie en couple au recensement ; âge des couples", {
# ============================================================================
#  66. Vie en couple et baisse des naissances : recensement 2014, 2019, 2023
# ----------------------------------------------------------------------------
#  Dans la décomposition de la baisse de l'ICF (scripts 34, 39, 41), le recul
#  de la vie en couple est le premier facteur (un tiers), mesuré dans SRCV sur
#  quelques milliers de femmes. Ce script le reprend sur les fichiers détail
#  du recensement (toutes les personnes de 15 à 49 ans, France métropolitaine),
#  et cherche ce qui le remplace et ce qui l'accompagne.
#
#  0. Extraction : cellules année x sexe x âge x mode de cohabitation (MOCO) x
#     activité x diplôme x département x taille de commune, avec les
#     naissances des femmes (un enfant de moins d'un an dans leur famille).
#  1. Mode de cohabitation par âge : en couple, chez ses parents, seul, parent
#     seul, hors famille à plusieurs (colocation), hors ménage.
#  2. Décomposition de la baisse des naissances par femme (somme des taux par
#     âge, un ICF du recensement) : part des femmes en couple à âge donné,
#     taux des couples, taux hors couple. Contre-épreuve des 34 % de SRCV.
#  3. Ce qui accompagne le recul : études, diplôme, emploi. Part du recul qui
#     disparaît à composition de 2014 (activité x diplôme, à âge donné).
#  4. Logement : le recul est-il plus fort là où se loger est difficile
#     (tension de 2014 par département, script 55 ; taille de commune) ?
#
#  ⚠️ Naissance = nouveau-né vivant avec sa mère au recensement ; couple =
#     couple cohabitant (MOCO), pas la vie en couple déclarée. L'emploi et le
#     couple se décident ensemble : §3 décrit des associations. Le type de
#     contrat n'a plus que deux postes en 2023, et l'apprentissage a beaucoup
#     progressé depuis 2018. Les familles quittent les zones tendues : §4 est
#     indicatif.
#  Entrées : Data/recensement/FD_INDCVI_*.{txt,csv}, extraits du script 48
#  Sorties : Data/recensement/_extrait/cohabitation_cellules.rds (cache),
#            Output/vie_en_couple_recensement.csv
# ============================================================================

suppressPackageStartupMessages({library(data.table); library(fixest)})
setFixest_nthreads(1); setFixest_notes(FALSE)   # un seul fil : voir R/57_erfs_preparation.R

ANS      <- c("2014", "2019", "2023")
FICHIERS <- c("2014" = "FD_INDCVI_2014.txt", "2019" = "FD_INDCVI_2019.csv", "2023" = "FD_INDCVI_2023.csv")
DIPLV    <- c("2014" = "DIPL_15", "2019" = "DIPL", "2023" = "DIPL")
COHAB    <- c("En couple", "Chez ses parents", "Seul", "Parent seul", "Hors famille, a plusieurs", "Hors menage")
F_CELL   <- file.path(DIR_RP, "_extrait", "cohabitation_cellules.rds")
ville    <- function(code) fcase(startsWith(code, "751"), "75056", startsWith(code, "6938"), "69123",
                                 startsWith(code, "132"), "13055", default = code)
# Diplôme en 4 postes, commun aux trois millésimes (comme au script 48)
diplome4 <- function(x) {
  x <- trimws(as.character(x)); n <- suppressWarnings(as.integer(x))
  fcase(x == "A" | n %in% c(1:3, 11, 12, 101:103), "Infra CAP", x == "B" | n %in% c(13, 104), "CAP-BEP",
        x == "C" | n %in% c(14, 15, 105, 106), "Bac", x == "D" | n %in% c(16:19, 108:111), "Superieur",
        default = "Non renseigne")
}

# ── §0 Extraction ──────────────────────────────────────────────────────────
if (!file.exists(F_CELL)) {
  cellules <- rbindlist(lapply(ANS, function(an) {
    t0 <- Sys.time()
    x <- fread(file.path(DIR_RP, FICHIERS[[an]]), sep = ";", colClasses = "character", showProgress = FALSE,
               select = c("CANTVILLE", "NUMMI", "NUMF", "LPRF", "AGEREV", "SEXE", "IPONDI", "DEPT", "IRIS",
                          "METRODOM", "MOCO", "TACT", "EMPL", DIPLV[[an]]))
    setnames(x, DIPLV[[an]], "DIPL")
    x <- x[METRODOM == "M"]
    x[, `:=`(age = as.integer(AGEREV), w = as.numeric(IPONDI),
             commune = fifelse(substr(IRIS, 1, 1) == "Z", NA_character_, ville(substr(IRIS, 1, 5))),
             fam = paste(CANTVILLE, NUMMI, NUMF))]
    pop <- x[!is.na(commune), .(pop = sum(w)), by = commune]
    bebes <- unique(x[LPRF == "3" & age == 0 & MOCO %in% c("11", "12"), .(fam)])[, bebe := 1L]
    x <- x[age >= 15 & age <= 49]
    cat(an, ": type de contrat des personnes en emploi (EMPL) :\n"); print(x[TACT == "11", .N, keyby = EMPL])
    x[bebes, bebe := i.bebe, on = "fam"]
    x[pop, pop := i.pop, on = "commune"]
    x[, `:=`(
      naiss = as.integer(SEXE == "2" & LPRF %in% c("1", "2") & !is.na(bebe)),
      cohab = fcase(MOCO %in% c("21", "22"), COHAB[1], MOCO %in% c("11", "12"), COHAB[2], MOCO == "32", COHAB[3],
                    MOCO == "23", COHAB[4], MOCO == "31", COHAB[5], default = COHAB[6]),
      act = fcase(TACT == "11" & EMPL %in% c("16", "101"), "Emploi stable",
                  TACT == "11" & EMPL %in% c("11", "12", "13", "14", "15", "102"), "Emploi a duree limitee",
                  TACT == "11", "Non salarie", TACT == "12", "Chomage", TACT == "22", "Etudes",
                  default = "Autre inactivite"),
      dipl = diplome4(DIPL),
      com_cl = fcase(commune == "75056", "Paris", DEPT %in% c("92", "93", "94"), "Petite couronne",
                     is.na(pop), "Commune non decoupee en IRIS", pop < 20000, "Moins de 20 000 hab.",
                     pop < 100000, "20 000 a 99 999 hab.", default = "100 000 hab. ou plus"))]
    out <- x[, .(n = sum(w), naiss = sum(w * naiss), obs = .N),
             by = .(sexe = SEXE, age, cohab, act, dipl, dept = DEPT, com_cl)][, annee := an]
    cat(an, ":", nrow(x), "personnes de 15 à 49 ans,", nrow(out), "cellules ;",
        round(difftime(Sys.time(), t0, units = "secs")), "s\n")
    rm(x); gc(verbose = FALSE)
    out
  }))
  saveRDS(cellules, F_CELL)
}
ce <- as_tibble(readRDS(F_CELL)) %>%
  mutate(sexe = if_else(sexe == "2", "Femmes", "Hommes"), couple = cohab == "En couple",
         age5 = cut(age, c(14, 19, 24, 29, 34, 39, 44, 49),
                    labels = c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")))
cat("Cellules :", nrow(ce), "| personnes de 15 à 49 ans (millions, pondéré) :\n")
print(as.data.frame(ce %>% group_by(annee, sexe) %>% summarise(millions = sum(n) / 1e6, obs = sum(obs), .groups = "drop")))
part <- function(x, w) 100 * sum(w[x]) / sum(w)

# ── §1 Mode de cohabitation par âge ────────────────────────────────────────
cohabitation <- ce %>% group_by(sexe, age5, annee, cohab) %>% summarise(n = sum(n), .groups = "drop_last") %>%
  mutate(part_pct = 100 * n / sum(n)) %>% ungroup() %>% select(-n)
cat("\nMode de cohabitation des femmes, par âge (%) :\n")
print(as.data.frame(cohabitation %>% filter(sexe == "Femmes", age5 %in% c("20-24", "25-29", "30-34", "35-39")) %>%
                      mutate(part_pct = round(part_pct, 1)) %>% pivot_wider(names_from = annee, values_from = part_pct) %>%
                      mutate(variation = `2023` - `2014`)), row.names = FALSE)
cat("\nMode de cohabitation des hommes, 25-29 et 30-34 ans (%) :\n")
print(as.data.frame(cohabitation %>% filter(sexe == "Hommes", age5 %in% c("25-29", "30-34")) %>%
                      mutate(part_pct = round(part_pct, 1)) %>% pivot_wider(names_from = annee, values_from = part_pct) %>%
                      mutate(variation = `2023` - `2014`)), row.names = FALSE)
en_couple_1549 <- ce %>% group_by(sexe, annee) %>% summarise(en_couple_pct = part(couple, n), .groups = "drop")
cat("\nPart des 15-49 ans en couple (%) :\n"); print(as.data.frame(en_couple_1549 %>% pivot_wider(names_from = annee, values_from = en_couple_pct)))

# ── §2 Décomposition de la baisse des naissances par femme ─────────────────
#  Par âge a : naissances par femme = p_a x taux des couples + (1 - p_a) x taux hors couple.
#  Somme sur les âges = un ICF du recensement. Entre deux dates : effet de la part en couple
#  (aux taux de départ), des taux des couples et des taux hors couple (à la composition d'arrivée).
fa <- ce %>% filter(sexe == "Femmes") %>% group_by(annee, age, couple) %>%
  summarise(n = sum(n), naiss = sum(naiss), .groups = "drop") %>%
  group_by(annee, age) %>% mutate(p = n / sum(n)) %>% ungroup() %>% mutate(r = naiss / n)
large <- fa %>% mutate(k = if_else(couple, "c", "h")) %>% select(annee, age, k, p, r) %>%
  pivot_wider(names_from = k, values_from = c(p, r))
icf_rp <- large %>% group_by(annee) %>%
  summarise(icf = sum(p_c * r_c + p_h * r_h), dont_couples = sum(p_c * r_c), dont_hors_couple = sum(p_h * r_h),
            part_naissances_en_couple_pct = 100 * dont_couples / icf, .groups = "drop")
cat("\nNaissances par femme au recensement (somme des taux par âge) :\n"); print(as.data.frame(icf_rp))
decomposer <- function(a0, a1) {
  j <- inner_join(filter(large, annee == a0), filter(large, annee == a1), by = "age", suffix = c("0", "1")) %>%
    mutate(composition = (p_c1 - p_c0) * (r_c0 - r_h0), taux_couples = p_c1 * (r_c1 - r_c0),
           taux_hors_couple = p_h1 * (r_h1 - r_h0),
           age5 = cut(age, c(14, 24, 29, 34, 49), labels = c("15-24", "25-29", "30-34", "35-49")))
  tot <- sum(j$composition + j$taux_couples + j$taux_hors_couple)
  bind_rows(
    tibble(groupe = "Ensemble", composition = sum(j$composition), taux_couples = sum(j$taux_couples),
           taux_hors_couple = sum(j$taux_hors_couple)),
    j %>% group_by(groupe = as.character(age5)) %>%
      summarise(across(c(composition, taux_couples, taux_hors_couple), sum), .groups = "drop")) %>%
    mutate(periode = paste(a0, a1, sep = "-"), variation_icf = tot,
           across(c(composition, taux_couples, taux_hors_couple), ~ 100 * .x / tot, .names = "part_{.col}_pct"),
           .before = 1)
}
decomposition <- bind_rows(decomposer("2014", "2023"), decomposer("2014", "2019"), decomposer("2019", "2023"))
cat("\nDécomposition de la variation (parts en % de la baisse) :\n")
print(as.data.frame(decomposition %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §2 bis L'âge des couples et leur parité ────────────────────────────────
#  Le diaporama attribuait 4 % de la baisse au vieillissement des couples (SRCV, âge transposé à
#  parité donnée, script 23). Sur le recensement, recomposer le taux BRUT des couples par classe
#  d'âge en donne 21 %. Les deux ne mesurent pas la même chose :
#   (a) taux brut des femmes et des couples : il dépend de la pyramide des âges, que l'ICF neutralise ;
#   (b) ICF : à âge donné, la structure par âge n'a plus de rôle ; reste, dans le taux des couples à
#       âge donné, la répartition par nombre d'enfants déjà nés (parité) et les taux par parité.
#  Couples de la famille principale (extraits du script 48), femme de 15 à 49 ans.
brut <- ce %>% filter(sexe == "Femmes") %>% group_by(annee) %>%
  summarise(taux_brut_femmes_pct = 100 * sum(naiss) / sum(n), age_moyen_femmes = sum(n * age) / sum(n),
            taux_brut_couples_pct = 100 * sum(naiss[couple]) / sum(n[couple]),
            age_moyen_couples = sum((n * age)[couple]) / sum(n[couple]), .groups = "drop") %>%
  left_join(icf_rp %>% select(annee, icf), by = "annee")
cat("\nTaux brut et somme des taux par âge (le premier dépend de la pyramide, pas le second) :\n")
print(as.data.frame(brut %>% mutate(across(where(is.double), ~ round(.x, 3)))))

cp <- map_dfr(ANS, ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M") %>%
  transmute(annee, poids, naiss01, age = age_femme, parite = pmin(nb_enf_avant, 3L),
            age_cl = cut(age_femme, c(14, 24, 29, 34, 39, 44, 49)))
#  (a) Recomposition du taux brut des couples (taux de 2023 aux parts de 2014) selon la variable de cellule
recomposer_brut <- function(var) {
  t <- cp %>% filter(annee %in% c("2014", "2023")) %>% group_by(annee, cle = interaction(across(all_of(var)))) %>%
    summarise(w = sum(poids), r = sum(poids * naiss01) / sum(poids), .groups = "drop") %>%
    group_by(annee) %>% mutate(s = w / sum(w)) %>% ungroup() %>% select(-w) %>%
    pivot_wider(names_from = annee, values_from = c(s, r), values_fill = 0)
  obs0 <- sum(t$s_2014 * t$r_2014); obs1 <- sum(t$s_2023 * t$r_2023); cf <- sum(t$s_2014 * t$r_2023)
  tibble(cellules = paste(var, collapse = " x "), taux_2014_pct = 100 * obs0, taux_2023_pct = 100 * obs1,
         taux_2023_parts_2014_pct = 100 * cf, part_de_la_baisse_pct = 100 * (cf - obs1) / (obs0 - obs1))
}
recomp_age <- map_dfr(list("age_cl", "age", "parite", c("age", "parite")), recomposer_brut)
#  Âge à parité donnée, la répartition par parité restant celle de 2023 : le calcul du script 23 sur SRCV
cel <- cp %>% filter(annee %in% c("2014", "2023")) %>% group_by(annee, parite, age) %>%
  summarise(w = sum(poids), r = sum(poids * naiss01) / sum(poids), .groups = "drop") %>%
  group_by(annee, parite) %>% mutate(sa = w / sum(w)) %>% ungroup()
Sk1 <- cp %>% filter(annee == "2023") %>% count(parite, wt = poids, name = "Sk") %>% mutate(Sk = Sk / sum(Sk))
jp <- full_join(cel %>% filter(annee == "2014") %>% select(parite, age, sa0 = sa, r0 = r),
                cel %>% filter(annee == "2023") %>% select(parite, age, sa1 = sa, r1 = r), by = c("parite", "age")) %>%
  mutate(across(c(sa0, sa1, r0, r1), ~ coalesce(.x, 0))) %>% left_join(Sk1, by = "parite")
recomp_age <- bind_rows(recomp_age, tibble(
  cellules = "age dans parite (parite de 2023)", taux_2014_pct = recomp_age$taux_2014_pct[1],
  taux_2023_pct = 100 * sum(jp$Sk * jp$sa1 * jp$r1), taux_2023_parts_2014_pct = 100 * sum(jp$Sk * jp$sa0 * jp$r1)) %>%
  mutate(part_de_la_baisse_pct = 100 * (taux_2023_parts_2014_pct - taux_2023_pct) / (taux_2014_pct - taux_2023_pct)))
cat("\n(a) Taux brut des couples : part de la baisse due à la recomposition des cellules (%) :\n")
print(as.data.frame(recomp_age %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

#  (b) Dans l'ICF : le terme « taux des couples à âge donné » du §2, scindé entre la répartition par
#  parité à chaque âge et les taux par parité ; poids : part en couple de 2023 (§2).
ap <- cp %>% group_by(annee, age, parite) %>% summarise(w = sum(poids), r = sum(poids * naiss01) / sum(poids), .groups = "drop") %>%
  group_by(annee, age) %>% mutate(s = w / sum(w)) %>% ungroup()
scinder <- function(a0, a1) {
  j <- full_join(filter(ap, annee == a0) %>% select(age, parite, s0 = s, r0 = r),
                 filter(ap, annee == a1) %>% select(age, parite, s1 = s, r1 = r), by = c("age", "parite")) %>%
    mutate(across(c(s0, s1, r0, r1), ~ coalesce(.x, 0))) %>%
    left_join(filter(large, annee == a1) %>% select(age, p_c1 = p_c), by = "age") %>%
    mutate(parite_comp = p_c1 * (s1 - s0) * r0, taux_parite = p_c1 * s1 * (r1 - r0))
  tot <- decomposition %>% filter(periode == paste(a0, a1, sep = "-"), groupe == "Ensemble") %>% pull(variation_icf)
  bind_rows(
    tibble(rang = "Ensemble", parite_comp = sum(j$parite_comp), taux_parite = sum(j$taux_parite)),
    j %>% group_by(rang = c("1er enfant", "2e enfant", "3e enfant", "4e ou plus")[parite + 1]) %>%
      summarise(parite_comp = sum(parite_comp), taux_parite = sum(taux_parite), .groups = "drop")) %>%
    mutate(periode = paste(a0, a1, sep = "-"), variation_icf = tot,
           part_parite_pct = 100 * parite_comp / tot, part_taux_par_parite_pct = 100 * taux_parite / tot, .before = 1)
}
parite <- bind_rows(scinder("2014", "2023"), scinder("2014", "2019"), scinder("2019", "2023"))
cat("\n(b) ICF, taux des couples à âge donné : répartition par parité et taux par parité (% de la baisse) :\n")
print(as.data.frame(parite %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §3 Ce qui accompagne le recul : études, diplôme, emploi ────────────────
jeunes <- ce %>% filter(age >= 20, age <= 34)
activite <- jeunes %>% group_by(sexe, age5, annee, act) %>% summarise(couple_pct = part(couple, n), n = sum(n), .groups = "drop_last") %>%
  mutate(part_pct = 100 * n / sum(n)) %>% ungroup() %>% select(-n)
cat("\nFemmes de 25-29 ans : répartition par activité et part en couple (%) :\n")
print(as.data.frame(activite %>% filter(sexe == "Femmes", age5 == "25-29") %>%
                      mutate(across(where(is.double), ~ round(.x, 1))) %>%
                      pivot_wider(names_from = annee, values_from = c(part_pct, couple_pct))), row.names = FALSE)
#  À structure par âge de 2023 : part en couple observée en 2014 et 2023, et en 2023 avec la
#  composition de 2014 (activité, diplôme, ou les deux) à chaque âge.
recomposer <- function(x, vars) {
  A <- x %>% filter(annee == "2023") %>% group_by(age) %>% summarise(a = sum(n), .groups = "drop") %>% mutate(a = a / sum(a))
  k <- x %>% group_by(annee, age, across(all_of(vars))) %>%
    summarise(c = sum(n[couple]) / sum(n), n = sum(n), .groups = "drop") %>%
    group_by(annee, age) %>% mutate(s = n / sum(n)) %>% ungroup()
  w <- k %>% select(-n) %>% pivot_wider(names_from = annee, values_from = c(s, c), values_fill = 0)
  w %>% group_by(age) %>%
    summarise(obs14 = sum(s_2014 * c_2014), obs23 = sum(s_2023 * c_2023), cf = sum(s_2014 * c_2023), .groups = "drop") %>%
    inner_join(A, by = "age") %>%
    summarise(couple_2014 = 100 * sum(a * obs14), couple_2023 = 100 * sum(a * obs23),
              couple_2023_composition_2014 = 100 * sum(a * cf)) %>%
    mutate(recul_pts = couple_2023 - couple_2014,
           part_du_recul_pct = 100 * (couple_2023_composition_2014 - couple_2023) / (couple_2014 - couple_2023))
}
COMPO <- list("Activite" = "act", "Diplome" = "dipl", "Activite et diplome" = c("act", "dipl"))
GROUPES <- list("20-34 ans" = 20:34, "20-24 ans" = 20:24, "25-29 ans" = 25:29, "30-34 ans" = 30:34)
recomposition <- map_dfr(c("Femmes", "Hommes"), function(sx) imap_dfr(GROUPES, function(ages, g) imap_dfr(COMPO, function(v, lib)
  recomposer(filter(jeunes, sexe == sx, age %in% ages), v) %>% mutate(sexe = sx, groupe = g, variables = lib, .before = 1))))
cat("\nPart du recul de la vie en couple qui disparaît à composition de 2014 :\n")
print(as.data.frame(recomposition %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §4 Logement : tension locale et taille de commune ──────────────────────
#  Tension de 2014 par département (script 55) : part des couples sans enfant de 25 à 34 ans
#  qui n'ont pas la place d'un enfant.
tension <- readRDS(file.path(DIR_RP, "_extrait", "couples_RP2014.rds")) %>%
  filter(metrodom == "M", !is.na(pieces), nb_enf_avant == 0, age_femme >= 25, age_femme <= 34) %>%
  group_by(dept) %>% summarise(tension = 100 * sum(poids[place != PLACE[1]]) / sum(poids), .groups = "drop")
cat("\nTension de 2014 par département (%) :\n"); print(round(quantile(tension$tension, c(0, .1, .25, .5, .75, .9, 1)), 1))
brk <- quantile(tension$tension, c(0, 1 / 3, 2 / 3, 1))
jl <- jeunes %>% inner_join(tension, by = "dept") %>%
  mutate(tension_10 = tension / 10, chez_parents = cohab == "Chez ses parents", seul = cohab == "Seul",
         t3 = cut(tension, brk, include.lowest = TRUE,
                  labels = c("Peu tendu", "Intermediaire", "Tendu")))
par_tension <- jl %>% filter(age %in% 25:29) %>% group_by(sexe, t3, annee) %>%
  summarise(en_couple = part(couple, n), chez_ses_parents = part(chez_parents, n), seul = part(seul, n), .groups = "drop")
cat("\n25-29 ans, selon la tension du département (tiers de départements) (%) :\n")
print(as.data.frame(par_tension %>% mutate(across(where(is.double), ~ round(.x, 1))) %>%
                      pivot_wider(names_from = annee, values_from = c(en_couple, chez_ses_parents, seul))), row.names = FALSE)
par_commune <- jeunes %>% filter(age %in% 25:29, sexe == "Femmes") %>% group_by(com_cl, annee) %>%
  summarise(en_couple = part(couple, n), chez_ses_parents = part(cohab == "Chez ses parents", n), seul = part(cohab == "Seul", n),
            .groups = "drop")
cat("\nFemmes de 25-29 ans, selon la taille de commune (%) :\n")
print(as.data.frame(par_commune %>% mutate(across(where(is.double), ~ round(.x, 1))) %>%
                      pivot_wider(names_from = annee, values_from = c(en_couple, chez_ses_parents, seul))), row.names = FALSE)
#  Modèle : issue ~ tension x millésime | âge x millésime + département, puis avec activité et diplôme
modele <- function(x, y, ctrl) {
  m <- feols(as.formula(paste0(y, " ~ i(annee, tension_10, ref = '2014') ", ctrl, " | age^annee + dept")),
             data = x, weights = ~n, cluster = ~dept)
  ct <- as.data.frame(coeftable(m)); ct$terme <- rownames(ct)
  ct %>% filter(grepl("tension_10", terme)) %>%
    transmute(annee = sub("annee::([0-9]+):.*", "\\1", terme), effet_pts = 100 * Estimate, se = 100 * `Std. Error`, p = `Pr(>|t|)`)
}
ISSUES <- c("En couple" = "couple", "Chez ses parents" = "chez_parents", "Seul" = "seul")
tension_modeles <- map_dfr(c("Femmes", "Hommes"), function(sx) imap_dfr(GROUPES[c("20-34 ans", "25-29 ans")], function(ages, g)
  imap_dfr(ISSUES, function(y, lib) bind_rows(
    modele(filter(jl, sexe == sx, age %in% ages), y, "") %>% mutate(controles = "Age"),
    modele(filter(jl, sexe == sx, age %in% ages), y, "+ act + dipl") %>% mutate(controles = "Age, activite, diplome")) %>%
      mutate(sexe = sx, groupe = g, issue = lib, .before = 1))))
cat("\nEffet de 10 points de tension en 2014 sur l'évolution depuis 2014 (points) :\n")
print(as.data.frame(tension_modeles %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
ecrire(bind_rows(cohabitation %>% mutate(bloc = "Cohabitation par age", age5 = as.character(age5), .before = 1),
                 en_couple_1549 %>% mutate(bloc = "Part des 15-49 ans en couple", .before = 1),
                 icf_rp %>% mutate(bloc = "Naissances par femme au recensement", .before = 1),
                 decomposition %>% mutate(bloc = "Decomposition", .before = 1),
                 brut %>% mutate(bloc = "Taux brut et ICF", .before = 1),
                 recomp_age %>% mutate(bloc = "Recomposition du taux brut des couples", .before = 1),
                 parite %>% mutate(bloc = "ICF, taux des couples par parite", .before = 1),
                 activite %>% mutate(bloc = "Activite et vie en couple", age5 = as.character(age5), .before = 1),
                 recomposition %>% mutate(bloc = "Recomposition", .before = 1),
                 par_tension %>% mutate(bloc = "Selon la tension du departement, 25-29 ans", t3 = as.character(t3), .before = 1),
                 par_commune %>% mutate(bloc = "Selon la taille de commune, femmes de 25-29 ans", .before = 1),
                 tension_modeles %>% mutate(bloc = "Tension et evolution", .before = 1)),
       "Output/vie_en_couple_recensement.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  C03 · Vie en couple et tension du logement, au canton-ou-ville
#  Script d'origine : R/67_vie_en_couple_canton.R
#  Période SRCV : sans objet
#  Rôle : Bilan 3.1, diaporama ; part de la tension dans la décomposition (C10).
# ════════════════════════════════════════════════════════════════════════════
section("C03", "Vie en couple et tension du logement, au canton-ou-ville", {
# ============================================================================
#  67. Vie en couple et tension du logement, au canton-ou-ville (2014, 2019, 2023)
# ----------------------------------------------------------------------------
#  Le script 66 compare 96 départements. Ici, les ~1 990 cantons-ou-villes de
#  métropole (codes stables de 2014 à 2023), pour comparer des territoires
#  voisins, avec deux mesures de tension :
#   - interne : part des couples sans enfant de 25 à 34 ans qui n'ont pas la
#     place d'un enfant, au recensement de 2014 (comme au script 55) ;
#   - externe : part de la population du canton en zone A bis, A ou B1 du
#     zonage A/B/C du logement (liste des communes de 2022, ministère chargé
#     du logement). Communes rattachées au canton par la table d'appartenance
#     géographique de l'Insee (2022, CANOV). Codes de Paris et de Lyon
#     harmonisés entre millésimes. Poids : population du recensement
#     de 2014 pour les communes découpées en IRIS ; le reste de la population
#     du canton est réparti à parts égales entre ses autres communes.
#  Modèles (personnes de 20 à 34 ans) : en couple, chez ses parents, seul ~
#  tension x millésime | âge x millésime + canton, puis + département x
#  millésime (seule compte alors la tension relative aux voisins du même
#  département), puis + activité et diplôme. Erreurs-types groupées par canton.
#
#  ⚠️ Comparaison de territoires, pas une expérience : les jeunes et les
#     couples se déplacent selon les prix. Le zonage A/B/C est fixé d'après les
#     loyers et les prix, il n'est pas exogène ; celui de 2022 décrit la
#     tension au milieu de la période.
#  Entrées : Data/recensement/FD_INDCVI_*, extraits du script 48,
#            Data/zonage/zonage-abc-communes-2022.csv (data.gouv.fr),
#            Data/zonage/table-appartenance-geo-communes-2022.xlsx (Insee)
#  Sorties : Data/recensement/_extrait/cohabitation_canton.rds (cache),
#            Output/vie_en_couple_canton.csv
# ============================================================================

suppressPackageStartupMessages({library(data.table); library(fixest); library(readxl)})
setFixest_nthreads(1); setFixest_notes(FALSE)   # un seul fil : voir R/57_erfs_preparation.R

ANS      <- c("2014", "2019", "2023")
FICHIERS <- c("2014" = "FD_INDCVI_2014.txt", "2019" = "FD_INDCVI_2019.csv", "2023" = "FD_INDCVI_2023.csv")
DIPLV    <- c("2014" = "DIPL_15", "2019" = "DIPL", "2023" = "DIPL")
F_CELL   <- file.path(DIR_RP, "_extrait", "cohabitation_canton.rds")
ville    <- function(code) fcase(startsWith(code, "751"), "75056", startsWith(code, "6938"), "69123",
                                 startsWith(code, "132"), "13055", default = code)
diplome4 <- function(x) {
  x <- trimws(as.character(x)); n <- suppressWarnings(as.integer(x))
  fcase(x == "A" | n %in% c(1:3, 11, 12, 101:103), "Infra CAP", x == "B" | n %in% c(13, 104), "CAP-BEP",
        x == "C" | n %in% c(14, 15, 105, 106), "Bac", x == "D" | n %in% c(16:19, 108:111), "Superieur",
        default = "Non renseigne")
}

# ── §0 Extraction : personnes de 20 à 34 ans par canton-ou-ville ───────────
if (!file.exists(F_CELL)) {
  ext <- lapply(ANS, function(an) {
    t0 <- Sys.time()
    x <- fread(file.path(DIR_RP, FICHIERS[[an]]), sep = ";", colClasses = "character", showProgress = FALSE,
               select = c("CANTVILLE", "AGEREV", "SEXE", "IPONDI", "DEPT", "IRIS", "METRODOM", "MOCO", "TACT", "EMPL", DIPLV[[an]]))
    setnames(x, DIPLV[[an]], "DIPL")
    x <- x[METRODOM == "M"]
    x[, `:=`(age = as.integer(AGEREV), w = as.numeric(IPONDI),
             commune = fifelse(substr(IRIS, 1, 1) == "Z", NA_character_, ville(substr(IRIS, 1, 5))))]
    pop <- list(canton = x[, .(pop = sum(w)), by = .(cantville = CANTVILLE)][, annee := an],
                commune = x[!is.na(commune), .(pop = sum(w)), by = .(cantville = CANTVILLE, commune)][, annee := an])
    x <- x[age >= 20 & age <= 34]
    x[, `:=`(cohab = fcase(MOCO %in% c("21", "22"), "En couple", MOCO %in% c("11", "12"), "Chez ses parents",
                           MOCO == "32", "Seul", default = "Autre"),
             act = fcase(TACT == "11" & EMPL %in% c("16", "101"), "Emploi stable",
                         TACT == "11" & EMPL %in% c("11", "12", "13", "14", "15", "102"), "Emploi a duree limitee",
                         TACT == "11", "Non salarie", TACT == "12", "Chomage", TACT == "22", "Etudes",
                         default = "Autre inactivite"),
             dipl = diplome4(DIPL))]
    cel <- x[, .(n = sum(w), obs = .N), by = .(sexe = SEXE, age, cohab, act, dipl, cantville = CANTVILLE, dept = DEPT)][, annee := an]
    cat(an, ":", nrow(x), "personnes de 20 à 34 ans,", nrow(cel), "cellules ;", round(difftime(Sys.time(), t0, units = "secs")), "s\n")
    rm(x); gc(verbose = FALSE)
    list(cel = cel, pop_canton = pop$canton, pop_commune = pop$commune)
  })
  saveRDS(list(cel = rbindlist(lapply(ext, `[[`, "cel")), pop_canton = rbindlist(lapply(ext, `[[`, "pop_canton")),
               pop_commune = rbindlist(lapply(ext, `[[`, "pop_commune"))), F_CELL)
}
E <- readRDS(F_CELL)
#  Paris et la métropole de Lyon changent de code en 2023 (75ZZ -> 7599, 69ZZ -> 6999, codes de la table
#  de l'Insee) ; les autres changements touchent de petits cantons (moins de 20 000 habitants).
harmoniser <- function(x) dplyr::recode(x, "75ZZ" = "7599", "69ZZ" = "6999")
E <- lapply(E, function(t) { t[, cantville := harmoniser(cantville)]; t })
ce <- as_tibble(E$cel) %>% mutate(sexe = if_else(sexe == "2", "Femmes", "Hommes"))
cat("Cantons-ou-villes par millésime :", paste(tapply(ce$cantville, ce$annee, n_distinct), collapse = " / "), "\n")

# ── §1 Tension par canton ──────────────────────────────────────────────────
#  a. Interne, recensement de 2014
t_int <- readRDS(file.path(DIR_RP, "_extrait", "couples_RP2014.rds")) %>%
  filter(metrodom == "M", !is.na(pieces), nb_enf_avant == 0, age_femme >= 25, age_femme <= 34) %>%
  mutate(cantville = harmoniser(sub(" .*", "", hh))) %>% group_by(cantville) %>%
  summarise(tension_int = 100 * sum(poids[place != PLACE[1]]) / sum(poids), couples_obs = n(), .groups = "drop")
cat("\nTension interne (couples sans enfant de 25-34 ans sans place, 2014) : couples observés par canton\n")
print(quantile(t_int$couples_obs, c(.1, .25, .5, .75, .9)))
#  b. Zonage A/B/C, pondéré par la population de 2014
cog <- read_excel(file.path("Data", "zonage", "table-appartenance-geo-communes-2022.xlsx"), sheet = "COM", skip = 5) %>%
  transmute(commune = CODGEO, cantville = CANOV, dep = DEP)
abc <- read.csv(file.path("Data", "zonage", "zonage-abc-communes-2022.csv"), colClasses = "character", encoding = "UTF-8") %>%
  transmute(commune = id, zone = zonage)
pc14 <- as_tibble(E$pop_canton) %>% filter(annee == "2014") %>% select(cantville, pop_canton = pop)
pm14 <- as_tibble(E$pop_commune) %>% filter(annee == "2014") %>% select(commune, pop_iris = pop)
z <- cog %>% left_join(abc, by = "commune") %>% left_join(pm14, by = "commune") %>%
  filter(cantville %in% pc14$cantville) %>% group_by(cantville) %>%
  mutate(n_autres = sum(is.na(pop_iris)), connu = sum(pop_iris, na.rm = TRUE)) %>% ungroup() %>%
  left_join(pc14, by = "cantville") %>%
  mutate(w = coalesce(pop_iris, pmax(pop_canton - connu, 0) / pmax(n_autres, 1)))
cat("Communes sans zone A/B/C :", sum(is.na(z$zone)), "| cantons du recensement rattachés :", n_distinct(z$cantville),
    "sur", nrow(pc14), "\n")
t_abc <- z %>% filter(!is.na(zone)) %>% group_by(cantville) %>%
  summarise(tendu_abc = 100 * sum(w[zone %in% c("Abis", "A", "B1")]) / sum(w),
            zone_maj = names(which.max(tapply(w, zone, sum))), .groups = "drop") %>%
  mutate(zone_cl = factor(case_when(zone_maj %in% c("Abis", "A") ~ "A et A bis", TRUE ~ zone_maj),
                          levels = c("C", "B2", "B1", "A et A bis")))
tension <- full_join(t_int, t_abc, by = "cantville")
cat("\nPart de la population en zone A bis, A ou B1, par canton (%) :\n"); print(round(quantile(tension$tendu_abc, c(.1, .25, .5, .75, .9), na.rm = TRUE), 1))
cat("Cantons par zone majoritaire :\n"); print(table(tension$zone_cl, useNA = "ifany"))
cat("Corrélation tension interne / zonage :", round(cor(tension$tension_int, tension$tendu_abc, use = "complete.obs"), 2), "\n")

# ── §2 Descriptif : part en couple à 25-29 ans selon la zone ───────────────
d <- ce %>% inner_join(tension, by = "cantville") %>%
  mutate(couple = cohab == "En couple", parents = cohab == "Chez ses parents", seul = cohab == "Seul",
         t_int_10 = tension_int / 10, abc_10 = tendu_abc / 10)
part <- function(x, w) 100 * sum(w[x]) / sum(w)
par_zone <- d %>% filter(age %in% 25:29, !is.na(zone_cl)) %>% group_by(sexe, zone_cl, annee) %>%
  summarise(en_couple = part(couple, n), chez_ses_parents = part(parents, n), seul = part(seul, n),
            personnes = sum(n), .groups = "drop")
cat("\n25-29 ans selon la zone A/B/C majoritaire du canton (%) :\n")
print(as.data.frame(par_zone %>% select(-personnes) %>% mutate(across(where(is.double), ~ round(.x, 1))) %>%
                      pivot_wider(names_from = annee, values_from = c(en_couple, chez_ses_parents, seul))), row.names = FALSE)

# ── §3 Modèles ─────────────────────────────────────────────────────────────
modele <- function(x, y, tv, fe, ctrl = "") {
  m <- feols(as.formula(paste0(y, " ~ i(annee, ", tv, ", ref = '2014') ", ctrl, " | ", fe)),
             data = x, weights = ~n, cluster = ~cantville)
  ct <- as.data.frame(coeftable(m)); ct$terme <- rownames(ct)
  ct %>% filter(grepl(tv, terme), grepl("annee::", terme)) %>%
    transmute(annee = sub("annee::([0-9]+):.*", "\\1", terme), effet_pts = 100 * Estimate, se = 100 * `Std. Error`,
              p = `Pr(>|t|)`, n_cantons = n_distinct(x$cantville))
}
TENSIONS <- c("Interne (sans place, 2014)" = "t_int_10", "Zonage A/B/C (part en A bis, A, B1)" = "abc_10")
SPECS <- list("Age x millesime + canton" = list(fe = "age^annee + cantville", ctrl = ""),
              "+ departement x millesime" = list(fe = "age^annee + cantville + dept^annee", ctrl = ""),
              "+ activite et diplome" = list(fe = "age^annee + cantville + dept^annee", ctrl = "+ act + dipl"))
ISSUES <- c("En couple" = "couple", "Chez ses parents" = "parents", "Seul" = "seul")
GROUPES <- list("20-34 ans" = 20:34, "25-29 ans" = 25:29)
modeles <- map_dfr(c("Femmes", "Hommes"), function(sx) imap_dfr(GROUPES, function(ages, g) imap_dfr(TENSIONS, function(tv, tl)
  imap_dfr(SPECS, function(sp, sl) imap_dfr(ISSUES, function(y, yl) {
    x <- filter(d, sexe == sx, age %in% ages, !is.na(.data[[tv]]))
    modele(x, y, tv, sp$fe, sp$ctrl) %>% mutate(sexe = sx, groupe = g, tension = tl, specification = sl, issue = yl, .before = 1)
  })))))
cat("\nEffet de 10 points de tension sur l'évolution depuis 2014 (points de pourcentage) :\n")
print(as.data.frame(modeles %>% filter(annee == "2023") %>% select(-annee) %>% mutate(across(where(is.double), ~ round(.x, 3)))),
      row.names = FALSE)

#  Ordre de grandeur : recul de la part en couple à 25-29 ans, et ce que la tension en explique
#  (effet x tension moyenne, pour un canton qui n'aurait aucune tension)
ordre <- d %>% filter(age %in% 25:29) %>% group_by(sexe, annee) %>% summarise(en_couple = part(couple, n), .groups = "drop") %>%
  pivot_wider(names_from = annee, values_from = en_couple, names_prefix = "couple_") %>%
  mutate(recul_pts = couple_2023 - couple_2014) %>%
  left_join(d %>% filter(age %in% 25:29) %>% group_by(sexe) %>%
              summarise(tension_int_moy = sum(n * tension_int, na.rm = TRUE) / sum(n[!is.na(tension_int)]),
                        abc_moy = sum(n * tendu_abc, na.rm = TRUE) / sum(n[!is.na(tendu_abc)]), .groups = "drop"), by = "sexe")
cat("\nRecul de la part en couple à 25-29 ans et tension moyenne :\n"); print(as.data.frame(ordre %>% mutate(across(where(is.double), ~ round(.x, 2)))))

# ── Sortie ─────────────────────────────────────────────────────────────────
ecrire(bind_rows(par_zone %>% mutate(bloc = "25-29 ans selon la zone A/B/C", zone_cl = as.character(zone_cl), .before = 1),
                 modeles %>% mutate(bloc = "Modeles", .before = 1),
                 ordre %>% mutate(bloc = "Recul et tension moyenne, 25-29 ans", .before = 1)),
       "Output/vie_en_couple_canton.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  C04 · Tension du logement et voisinage : modèle spatial
#  Script d'origine : R/70_tension_voisinage.R
#  Période SRCV : sans objet
#  Rôle : Bilan 3.1, diaporama et synthèse : tension, voisinage et prix (zonage A/B/C, interdépendance).
# ════════════════════════════════════════════════════════════════════════════
section("C04", "Tension du logement et voisinage : modèle spatial", {
bloc_70_geographie()   # §0-§2 (bloc partagé avec C06)
# ── §3 Descriptif : unités peu tendues, près ou loin d'une zone tendue ─────
classe <- function(t, r) case_when(t >= 5 ~ "Unite tendue", r >= 5 ~ "Peu tendue, a moins de 20 km d'une zone tendue",
                                   TRUE ~ "Peu tendue, loin")
desc <- bind_rows(
  pers %>% filter(sexe == "Femmes", !is.na(m_t)) %>% mutate(cl = classe(m_t, m_r1)) %>% group_by(cl, annee) %>%
    summarise(valeur = 100 * sum(n[couple]) / sum(n), .groups = "drop") %>% mutate(indicateur = "Femmes 25-29 en couple (%)"),
  naiss %>% filter(!is.na(m_t)) %>% mutate(cl = classe(m_t, m_r1)) %>% group_by(cl, annee) %>%
    summarise(valeur = 100 * sum(n * naiss01) / sum(n), .groups = "drop") %>%
    mutate(indicateur = "Premiere naissance, couples sans enfant 20-44 (%)"))
cat("\nSelon la tension de l'unité mixte et celle de sa couronne de 20 km (5 = moitié de la population en zone tendue) :\n")
print(as.data.frame(desc %>% mutate(valeur = round(valeur, 2)) %>% pivot_wider(names_from = annee, values_from = valeur)), row.names = FALSE)

# ── §4 Modèles SLX ─────────────────────────────────────────────────────────
ECHELLES <- list(
  "Mixte" = list(u = "unite", t = c("m_t", "m_r1", "m_r2")),
  "Canton-ou-ville" = list(u = "canton", t = c("c_t", "c_r1", "c_r2")),
  "Aire d'attraction" = list(u = "aire", t = c("a_t", "a_r1")),
  "Canton, tension interne" = list(u = "canton", t = c("c_i", "c_i1", "c_i2")),
  "Aire, tension interne" = list(u = "aire", t = c("a_i", "a_i1")))
SPECS <- c("Unite + age x millesime" = "", "+ departement x millesime" = " + dept^annee")
ISSUES <- list("Femmes 25-29 en couple" = list(d = "pers", f = quote(sexe == "Femmes"), y = "couple"),
               "Hommes 25-29 en couple" = list(d = "pers", f = quote(sexe == "Hommes"), y = "couple"),
               "Femmes 25-29 seules" = list(d = "pers", f = quote(sexe == "Femmes"), y = "seul"),
               "Premiere naissance (couples sans enfant)" = list(d = "naiss", f = quote(TRUE), y = "naiss01"),
               "Premiere naissance, couples installes" = list(d = "naiss", f = quote(installe), y = "naiss01"))
NOMS <- c("Unite", "Couronne 0-20 km", "Couronne 20-50 km")
slx <- function(x, y, ech, fe) {
  rhs <- paste(sprintf("i(annee, %s, ref = '2014')", ech$t), collapse = " + ")
  m <- feols(as.formula(sprintf("%s ~ %s | %s + age^annee%s", y, rhs, ech$u, fe)), data = x, weights = ~n, cluster = ~dept)
  b <- coef(m); V <- vcov(m)
  noms <- if (length(ech$t) == 2) c("Unite", "Couronne 0-50 km") else NOMS
  res <- map_dfr(c("2019", "2023"), function(a) {
    k <- paste0("annee::", a, ":", ech$t)
    bind_rows(tibble(terme = noms, effet_pts = 100 * b[k], se = 100 * sqrt(diag(V)[k])),
              tibble(terme = "Effet uniforme (somme)", effet_pts = 100 * sum(b[k]), se = 100 * sqrt(sum(V[k, k])))) %>%
      mutate(annee = a, .before = 1)
  }) %>% mutate(p = 2 * pnorm(-abs(effet_pts / se)))
  # Part du recul 2014-2023 associée à la tension (unité et couronnes), contre un monde sans tension
  x23 <- filter(x, annee == "2023"); k <- paste0("annee::2023:", ech$t)
  pred <- 100 * sum(b[k] * map_dbl(ech$t, ~ weighted.mean(x23[[.x]], x23$n)))
  moy <- x %>% group_by(annee) %>% summarise(v = 100 * sum(n * .data[[y]]) / sum(n), .groups = "drop")
  recul <- moy$v[moy$annee == "2023"] - moy$v[moy$annee == "2014"]
  res %>% mutate(unites = n_distinct(x[[ech$u]]), tension_pts = pred, recul_pts = recul,
                 part_du_recul_pct = 100 * pred / recul)
}
modeles <- imap_dfr(ISSUES, function(is, il) {
  base <- get(is$d) %>% filter(!!is$f)
  imap_dfr(ECHELLES, function(ech, el) imap_dfr(SPECS, function(fe, sl) {
    x <- base %>% filter(if_all(all_of(ech$t), ~ !is.na(.x)))
    slx(x, is$y, ech, fe) %>% mutate(issue = il, echelle = el, specification = sl, .before = 1)
  }))
})
cat("\nModèles SLX, 10 points de tension, évolution depuis 2014 (points) :\n")
print(as.data.frame(modeles %>% filter(annee == "2023") %>%
                      select(issue, echelle, specification, terme, effet_pts, se, p, part_du_recul_pct) %>%
                      mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §5 Interdépendance : Moran et Durbin spatial, unités mixtes ────────────
#  Évolution 2014-2023 de la part en couple des femmes de 25 à 29 ans, unités observées sur 30 femmes au moins.
dlt <- pers %>% filter(sexe == "Femmes", annee %in% c("2014", "2023"), !is.na(m_t)) %>% group_by(unite, annee) %>%
  summarise(v = 100 * sum(n[couple]) / sum(n), obs = sum(obs), .groups = "drop") %>%
  pivot_wider(names_from = annee, values_from = c(v, obs)) %>% filter(obs_2014 >= 30, obs_2023 >= 30) %>%
  transmute(unite, delta = v_2023 - v_2014, w = (obs_2014 + obs_2023) / 2) %>%
  inner_join(u_mixte %>% transmute(unite, x, y, dep, t = tendu / 10), by = "unite")
xy_u <- as.matrix(dlt[, c("x", "y")])
nb <- union.nb(dnearneigh(xy_u, 0, 20), make.sym.nb(knn2nb(knearneigh(xy_u, k = 4))))
lw <- nb2listw(nb, style = "W")
mo_brut <- moran.test(dlt$delta, lw)
#  Non pondéré (lagsarlm n'accepte pas de poids) : les unités de moins de 30 femmes observées sont écartées.
ols <- lm(delta ~ t + factor(dep), data = dlt)
mo_res <- lm.morantest(ols, lw)
sdm <- lagsarlm(delta ~ t + factor(dep), data = dlt, listw = lw, Durbin = ~ t, method = "eigen", quiet = TRUE)
set.seed(2026)   # impacts() simule ses écarts-types : graine fixée pour des résultats reproductibles
imp <- summary(impacts(sdm, listw = lw, R = 500), zstats = TRUE, short = TRUE)
inter <- bind_rows(
  tibble(mesure = c("I de Moran, evolution brute", "I de Moran, residus (tension + departement)"),
         valeur = c(mo_brut$estimate[1], mo_res$estimate[1]), se = NA, p = c(mo_brut$p.value, mo_res$p.value)),
  tibble(mesure = "rho (SDM)", valeur = sdm$rho, se = sdm$rho.se, p = 2 * pnorm(-abs(sdm$rho / sdm$rho.se))),
  tibble(mesure = paste("Impact", c("direct", "indirect", "total"), "(SDM, points pour 10 points de tension)"),
         # impacts() renvoie des vecteurs sans noms, dans l'ordre des explicatives : la tension est la première
         valeur = c(imp$res$direct[1], imp$res$indirect[1], imp$res$total[1]),
         se = imp$semat["t dy/dx", c("Direct", "Indirect", "Total")], p = imp$pzmat["t dy/dx", c("Direct", "Indirect", "Total")]),
  tibble(mesure = "Effet de la tension (MCO, sans voisinage)", valeur = coef(ols)["t"],
         se = summary(ols)$coefficients["t", 2], p = summary(ols)$coefficients["t", 4])) %>%
  mutate(unites = nrow(dlt))
cat("\nInterdépendance, évolution de la part en couple des femmes de 25-29 ans (", nrow(dlt), "unités mixtes) :\n")
print(as.data.frame(inter %>% mutate(across(where(is.double), ~ signif(.x, 3)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
ecrire(bind_rows(desc %>% mutate(bloc = "Descriptif, unites mixtes", .before = 1),
                 modeles %>% mutate(bloc = "Modeles SLX", .before = 1),
                 inter %>% mutate(bloc = "Interdependance", .before = 1)),
       "Output/tension_voisinage.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  C05 · DVF+ : ventes de logements anciens par commune, 2014-2024
#  Script d'origine : R/71_dvf_communes.R
#  Période SRCV : sans objet
#  Rôle : Cache Data/dvf/ventes_logements_2014_2024.rds, relu par C06.
# ════════════════════════════════════════════════════════════════════════════
section("C05", "DVF+ : ventes de logements anciens par commune, 2014-2024", {
# ============================================================================
#  71. DVF+ : ventes de logements anciens par commune, 2014-2024
# ----------------------------------------------------------------------------
#  Extrait des 97 fichiers départementaux DVF+ (Cerema) les ventes d'un seul
#  logement (une maison ou un appartement, un lot, une commune), hors ventes
#  en l'état futur d'achèvement, avec leur prix au m², leur type et leur
#  nombre de pièces, comme le script 26 mais à la commune. Sert au script 72
#  (indice de prix par territoire, confronté à la vie en couple et aux
#  naissances du recensement).
#  Communes : le code est celui de l'année de la vente. Les codes absents de la
#  table d'appartenance de l'Insee (2022) — communes fusionnées avant 2022 ou
#  créées après — sont rattachés à la commune de la table dont le chef-lieu
#  (Admin Express 2025) est le plus proche du centre de leurs parcelles.
#  Filtres : 9 à 300 m², 100 à 30 000 € le m².
#  Entrées : DIR_DVF (hors dépôt, 8,3 Go), table d'appartenance Insee 2022,
#            Admin Express COG CARTO 2025 (F_ADMIN_EXPRESS)
#  Sortie  : Data/dvf/ventes_logements_2014_2024.rds (cache, hors dépôt)
# ============================================================================

suppressPackageStartupMessages({library(data.table); library(readxl); library(sf)})

F_VENTES <- file.path("Data", "dvf", "ventes_logements_2014_2024.rds")
dir.create(dirname(F_VENTES), showWarnings = FALSE)
COLS <- c("anneemut", "coddep", "libnatmut", "vefa", "valeurfonc", "nblot", "nbcomm", "l_codinsee", "codtypbien",
          paste0("nbapt", 1:5, "pp"), paste0("sapt", 1:5, "pp"), paste0("nbmai", 1:5, "pp"), paste0("smai", 1:5, "pp"),
          "geompar_x", "geompar_y")

lire_dept <- function(f) {
  d <- fread(f, sep = "|", select = COLS, colClasses = list(character = c("coddep", "l_codinsee", "codtypbien", "vefa")),
             showProgress = FALSE)
  d <- d[libnatmut == "Vente" & vefa %in% c("False", "FALSE", "f", "0") & nbcomm == 1 &
           codtypbien %in% c("111", "121") & anneemut >= 2014 & anneemut <= 2024]
  # Pas de filtre sur les lots : une maison seule n'en a en général aucun (nblot = 0), un appartement
  # vendu avec sa cave ou son parking en a deux ou plus ; le type de bien (111, 121) garantit un seul logement.
  lots <- d[, .N, by = .(codtypbien, nblot = pmin(nblot, 2))]
  apt <- d$codtypbien == "121"   # pièces : la catégorie à 1 dans nbapt*pp (appartements) ou nbmai*pp (maisons)
  pieces <- rep(NA_integer_, nrow(d)); surface <- rep(NA_real_, nrow(d))
  for (k in 1:5) {
    sel <- is.na(pieces) & ((apt & d[[paste0("nbapt", k, "pp")]] == 1) | (!apt & d[[paste0("nbmai", k, "pp")]] == 1))
    pieces[sel] <- k
    surface[sel] <- if_else(apt[sel], d[[paste0("sapt", k, "pp")]][sel], d[[paste0("smai", k, "pp")]][sel])
  }
  d[, `:=`(pieces = pieces, surface = surface)]
  d <- d[!is.na(pieces) & surface >= 9 & surface <= 300 & valeurfonc > 1000]
  d[, pm2 := valeurfonc / surface]
  list(ventes = d[pm2 >= 100 & pm2 <= 30000, .(code = gsub("[{}\"]", "", l_codinsee), annee = as.integer(anneemut),
                                               type = fifelse(codtypbien == "121", "Appartement", "Maison"), pieces,
                                               lpm2 = log(pm2), x = geompar_x, y = geompar_y)],
       lots = lots)
}

fichiers <- list.files(DIR_DVF, pattern = "^dvf_plus_d.*\\.csv$", full.names = TRUE)
cat("Fichiers départementaux DVF+ :", length(fichiers), "\n")
t0 <- Sys.time()
lus <- lapply(fichiers, function(f) { r <- lire_dept(f); cat("."); r })
v <- rbindlist(lapply(lus, `[[`, "ventes"))
cat("\nLecture :", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min ;", nrow(v), "ventes\n")
cat("Ventes d'un seul logement selon le nombre de lots (111 maison, 121 appartement ; 2 = deux ou plus) :\n")
print(rbindlist(lapply(lus, `[[`, "lots"))[, .(N = sum(N)), keyby = .(codtypbien, nblot)])
v <- v[!startsWith(code, "97")]                              # métropole
cat("Ventes par année :\n"); print(v[, .N, keyby = annee])

# ── Codes absents de la table 2022 : chef-lieu le plus proche du centre des parcelles ──
tab <- read_excel(file.path("Data", "zonage", "table-appartenance-geo-communes-2022.xlsx"), sheet = "COM", skip = 5)$CODGEO
v[, code22 := fifelse(code %in% tab, code, NA_character_)]
# Paris, Lyon, Marseille : DVF+ peut porter les arrondissements
v[is.na(code22) & startsWith(code, "751"), code22 := "75056"]
v[is.na(code22) & startsWith(code, "6938"), code22 := "69123"]
v[is.na(code22) & startsWith(code, "132"), code22 := "13055"]
manque <- v[is.na(code22) & !is.na(x) & !is.na(y), .(x = median(x), y = median(y), n = .N), by = code]
cat("Codes hors table 2022 :", nrow(manque), "(", sum(manque$n), "ventes ) ; sans coordonnées :",
    v[is.na(code22) & (is.na(x) | is.na(y)), .N], "ventes\n")
if (nrow(manque) > 0) {
  pts <- st_read(F_ADMIN_EXPRESS, layer = "chef_lieu_de_commune", quiet = TRUE)
  pts <- pts[pts$code_insee_de_la_commune %in% tab, ]
  p <- st_as_sf(manque, coords = c("x", "y"), crs = 2154)
  manque[, vers := pts$code_insee_de_la_commune[st_nearest_feature(p, st_transform(pts, 2154))]]
  v[manque, on = "code", code22 := fifelse(is.na(code22), i.vers, code22)]
}
v <- v[!is.na(code22), .(code22, annee, type, pieces, lpm2)]
cat("Ventes retenues :", nrow(v), "; communes :", uniqueN(v$code22), "\n")
saveRDS(v, F_VENTES)
cat("Écrit :", F_VENTES, "\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  C06 · Prix des logements, vie en couple et premières naissances
#  Script d'origine : R/72_prix_voisinage.R
#  Période SRCV : sans objet
#  Rôle : Bilan 3.1, diaporama et synthèse : tension, voisinage et prix (indice DVF+).
# ════════════════════════════════════════════════════════════════════════════
section("C06", "Prix des logements, vie en couple et premières naissances", {
# ============================================================================
#  72. Prix des logements, vie en couple et premières naissances : modèle
#      spatial avec une tension qui varie dans le temps (DVF+, recensements)
# ----------------------------------------------------------------------------
#  Le script 70 croise une tension FIXE (zonage A/B/C de 2022) avec le
#  millésime. Ici la tension varie : indice de prix au m² des logements
#  anciens par unité et par période, à type de bien et nombre de pièces donnés
#  (régression hédonique : effets fixes unité x période et type x pièces),
#  autour de chaque recensement : 2014-2016 (RP 2014), 2018-2020 (RP 2019),
#  2022-2024 (RP 2023). Indice non calculé sous 30 ventes dans la période.
#  Modèle SLX en niveaux, avec effets fixes d'unité : seule compte l'évolution
#  RELATIVE des prix de l'unité et de ses voisines (couronnes 0-20 et 20-50 km,
#  0-50 km pour les aires ; voisines dont l'indice existe aux trois périodes,
#  pondérées par la population légale) ; la hausse nationale est absorbée par
#  les effets fixes de millésime. Mêmes issues, échelles, effets fixes et
#  erreurs-types qu'au script 70, dont on reprend les §0 à §2.
#  Ordre de grandeur : effet de prix x hausse nationale des prix RÉELS entre
#  2014-2016 et 2022-2024 (indice hédonique national à commune donnée, déflaté
#  par l'IPC) — extrapolation : elle suppose qu'une hausse générale agit comme
#  une hausse relative.
#  ⚠️ Les prix montent là où l'on veut habiter : l'arrivée de jeunes seuls fait
#     monter les prix ET baisser la part en couple (causalité inverse, tri).
#  Entrées : script 70 (§0-§2), Data/dvf/ventes_logements_2014_2024.rds (script 71)
#  Sortie  : Output/prix_voisinage.csv
# ============================================================================

bloc_70_geographie()   # §0-§2 du script 70
# (fin de l'emprunt au script 70)

# ── §1 Ventes rattachées aux unités, indices hédoniques ────────────────────
v <- readRDS(file.path("Data", "dvf", "ventes_logements_2014_2024.rds"))
v[, annee := fcase(annee %in% 2014:2016, "2014", annee %in% 2018:2020, "2019", annee %in% 2022:2024, "2023")]
v <- v[!is.na(annee)]
tab <- read_excel(file.path("Data", "zonage", "table-appartenance-geo-communes-2022.xlsx"), sheet = "COM", skip = 5) %>%
  transmute(code22 = CODGEO, cv = CANOV)
v <- merge(v, as.data.table(tab), by = "code22")
v[, `:=`(unite = fifelse(code22 %in% K, paste0("C", code22), paste0("R", cv)), canton = paste0("K", cv))]
v <- merge(v, as.data.table(u_mixte %>% select(unite, aire)), by = "unite", all.x = TRUE)
cat("Ventes 2014-2016, 2018-2020, 2022-2024 rattachées :", nrow(v), "; sans aire :", v[is.na(aire), .N], "\n")

indice <- function(cle) {
  d <- v[!is.na(get(cle))]; d[, u := get(cle)]
  m <- feols(lpm2 ~ 1 | u^annee + type^pieces, data = d)
  fe <- fixef(m)[["u^annee"]]
  n <- d[, .N, by = .(u, annee)]
  tibble(cle = names(fe), lp = unname(fe)) %>%
    mutate(u = sub("_[0-9]{4}$", "", cle), annee = sub(".*_", "", cle)) %>%
    inner_join(as_tibble(n), by = c("u", "annee")) %>% filter(N >= 30) %>% select(u, annee, lp, ventes = N)
}
#  Couronnes de prix, période par période, avec les voisines dont l'indice existe aux trois périodes
couronnes_prix <- function(u, ix, bornes) {
  complet <- ix %>% count(u) %>% filter(n == 3) %>% pull(u)
  map_dfr(c("2014", "2019", "2023"), function(a) {
    w <- u %>% left_join(ix %>% filter(annee == a) %>% select(u, lp), by = c("unite" = "u"))
    D <- sqrt(outer(w$x, w$x, "-")^2 + outer(w$y, w$y, "-")^2); diag(D) <- Inf
    ok <- w$unite %in% complet & !is.na(w$lp); lo <- c(0, head(bornes, -1))
    out <- tibble(u = w$unite, annee = a)
    for (k in seq_along(bornes)) {
      M <- (D >= lo[k] & D < bornes[k]) * matrix(w$pop_ae * ok, nrow(w), nrow(w), byrow = TRUE)
      s <- rowSums(M)
      out[[paste0("lp_r", k)]] <- if_else(s > 0, as.vector(M %*% coalesce(w$lp, 0)) / s, NA_real_)
    }
    out
  })
}
DIX <- log(1.1)   # variables en « +10 % de prix »
ix <- list(mixte = indice("unite"), canton = indice("canton"), aire = indice("aire"))
prix <- list(
  mixte  = ix$mixte  %>% left_join(couronnes_prix(u_mixte, ix$mixte, c(20, 50)), by = c("u", "annee")),
  canton = ix$canton %>% left_join(couronnes_prix(u_canton, ix$canton, c(20, 50)), by = c("u", "annee")),
  aire   = ix$aire   %>% left_join(couronnes_prix(u_aire, ix$aire, 50), by = c("u", "annee"))) %>%
  map(~ .x %>% mutate(across(starts_with("lp"), ~ .x / DIX)))
for (nm in names(prix)) {
  p <- prix[[nm]] %>% select(u, annee, lp) %>% pivot_wider(names_from = annee, values_from = lp, names_prefix = "p")
  cat(sprintf("%s : %d unités avec un indice aux trois périodes ; écart-type de l'évolution relative 2014-2023 : %.1f %%\n",
              nm, sum(complete.cases(p)), 100 * sd((p$p2023 - p$p2014) * DIX, na.rm = TRUE)))
}

#  Hausse nationale des prix réels : indice hédonique à commune donnée, déflaté par l'IPC
mn <- feols(lpm2 ~ i(annee, ref = "2014") | code22 + type^pieces, data = v)
ipc <- charger_ipc(); lipc <- function(a) log(mean(ipc$ipc[ipc$annee %in% a]))
hausse <- tibble(annee = c("2019", "2023"), nominale = coef(mn)[paste0("annee::", c("2019", "2023"))],
                 inflation = c(lipc(2018:2020), lipc(2022:2024)) - lipc(2014:2016)) %>% mutate(reelle = nominale - inflation)
cat("\nHausse nationale des prix au m² depuis 2014-2016 (log x 100) :\n")
print(as.data.frame(hausse %>% mutate(across(where(is.double), ~ round(100 * .x, 1)))), row.names = FALSE)

# ── §2 Données ─────────────────────────────────────────────────────────────
joindre <- function(d) d %>%
  left_join(prix$mixte %>% select(unite = u, annee, m_p = lp, m_p1 = lp_r1, m_p2 = lp_r2), by = c("unite", "annee")) %>%
  left_join(prix$canton %>% select(canton = u, annee, c_p = lp, c_p1 = lp_r1, c_p2 = lp_r2), by = c("canton", "annee")) %>%
  left_join(prix$aire %>% select(aire = u, annee, a_p = lp, a_p1 = lp_r1), by = c("aire", "annee"))
pers <- joindre(pers); naiss <- joindre(naiss)
for (nm in c("pers", "naiss")) { d <- get(nm)
  cat(sprintf("%s : poids avec prix — mixte %.1f %%, canton %.1f %%, aire %.1f %%\n", nm,
              100 * sum(d$n[!is.na(d$m_p) & !is.na(d$m_p1)]) / sum(d$n), 100 * sum(d$n[!is.na(d$c_p) & !is.na(d$c_p1)]) / sum(d$n),
              100 * sum(d$n[!is.na(d$a_p) & !is.na(d$a_p1)]) / sum(d$n))) }

# ── §3 Modèles SLX ─────────────────────────────────────────────────────────
#  Issues, spécifications et noms des termes : comme au §4 du script 70
SPECS <- c("Unite + age x millesime" = "", "+ departement x millesime" = " + dept^annee")
ISSUES <- list("Femmes 25-29 en couple" = list(d = "pers", f = quote(sexe == "Femmes"), y = "couple"),
               "Hommes 25-29 en couple" = list(d = "pers", f = quote(sexe == "Hommes"), y = "couple"),
               "Femmes 25-29 seules" = list(d = "pers", f = quote(sexe == "Femmes"), y = "seul"),
               "Premiere naissance (couples sans enfant)" = list(d = "naiss", f = quote(TRUE), y = "naiss01"),
               "Premiere naissance, couples installes" = list(d = "naiss", f = quote(installe), y = "naiss01"))
NOMS <- c("Unite", "Couronne 0-20 km", "Couronne 20-50 km")
ECH_P <- list("Mixte" = list(u = "unite", t = c("m_p", "m_p1", "m_p2")),
              "Canton-ou-ville" = list(u = "canton", t = c("c_p", "c_p1", "c_p2")),
              "Aire d'attraction" = list(u = "aire", t = c("a_p", "a_p1")))
slx_prix <- function(x, y, ech, fe) {
  m <- feols(as.formula(sprintf("%s ~ %s | %s + age^annee%s", y, paste(ech$t, collapse = " + "), ech$u, fe)),
             data = x, weights = ~n, cluster = ~dept)
  b <- coef(m)[ech$t]; V <- vcov(m)[ech$t, ech$t]
  noms <- if (length(ech$t) == 2) c("Unite", "Couronne 0-50 km") else NOMS
  moy <- x %>% group_by(annee) %>% summarise(v = 100 * sum(n * .data[[y]]) / sum(n), .groups = "drop")
  recul <- moy$v[moy$annee == "2023"] - moy$v[moy$annee == "2014"]
  # extrapolation : effet uniforme (pour +10 %) x hausse nationale réelle 2014-2023 (en dizaines de pour cent, log)
  ext <- 100 * sum(b) * hausse$reelle[hausse$annee == "2023"] / DIX
  bind_rows(tibble(terme = noms, effet_pts = 100 * b, se = 100 * sqrt(diag(V))),
            tibble(terme = "Effet uniforme (somme)", effet_pts = 100 * sum(b), se = 100 * sqrt(sum(V)))) %>%
    mutate(p = 2 * pnorm(-abs(effet_pts / se)), observations = nobs(m), unites = n_distinct(x[[ech$u]]),
           hausse_reelle_pct = 100 * hausse$reelle[hausse$annee == "2023"], extrapolation_pts = ext, recul_pts = recul,
           part_du_recul_pct = 100 * ext / recul)
}
modeles <- imap_dfr(ISSUES, function(is, il) {
  base <- get(is$d) %>% filter(!!is$f)
  imap_dfr(ECH_P, function(ech, el) imap_dfr(SPECS, function(fe, sl) {
    x <- base %>% filter(if_all(all_of(ech$t), ~ !is.na(.x)))
    slx_prix(x, is$y, ech, fe) %>% mutate(issue = il, echelle = el, specification = sl, .before = 1)
  }))
})
cat("\nModèles SLX, +10 % de prix (relatif), en points :\n")
print(as.data.frame(modeles %>% select(issue, echelle, specification, terme, effet_pts, se, p, part_du_recul_pct) %>%
                      mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
ecrire(bind_rows(hausse %>% mutate(bloc = "Hausse nationale des prix", .before = 1),
                 modeles %>% mutate(bloc = "Modeles SLX, prix", .before = 1)),
       "Output/prix_voisinage.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  C07 · Décomposition SRCV 2014-2025 : graphique des parts
#  Script d'origine : R/39_graphique_parts_icf.R
#  Période SRCV : sans objet
#  Rôle : Variante SRCV de la décomposition (synthèse, diaporama, page). Lit les sorties de
#         L03, L04 (fichier 1), P01 (fichier 2) et C01.
#  Écrit dans Output/ : graph_parts_baisse_icf.csv
# ════════════════════════════════════════════════════════════════════════════
section("C07", "Décomposition SRCV 2014-2025 : graphique des parts", {
# ============================================================================
#  SRCV — 39. Graphique de synthèse : part de la baisse de l'ICF 2014-2025
#             (−22 %) associée à chacun des facteurs étudiés
# ----------------------------------------------------------------------------
#  Une barre de 100 % découpée par facteur ; le reste est « non expliqué ».
#  Valeurs centrales, lues dans les sorties des scripts (période 2014-2025) :
#   - Vie en couple : 34 (couple_naissances_individus.csv, composition à âge
#     donné et taux de 2014 ; 33 avec les taux de 2024-2025).
#   - Logement, canal des surfaces : seuil à 60 m², estimation centrale
#     (seuil_surface_decomposition_2014.csv) ; de 4 (linéaire) à 19 (seuil à
#     50 m²). La structure des statuts d'occupation a joué EN SENS INVERSE (−10) : elle
#     n'est pas dans la barre, la note du graphique le dit.
#   - Âge des couples : structure par âge de 2014, modèle retenu
#     (poids_relatif_canaux_2014.csv).
#   - Politique familiale : effet relatif estimé dans l'ERFS 2014-2023
#     (script 57), appliqué au recul du gain d'un enfant des couples SRCV de
#     2025 entre les barèmes 2014 et 2025 (politique_familiale_decomposition_
#     2014.csv, script 38). Négative ou nulle, elle sort de la barre, comme les
#     statuts d'occupation ; la légende du graphique le dit.
#  Les parts ne s'additionnent qu'approximativement (méthodes et champs
#  différents) : ordres de grandeur.
#  Sortie : Output/graph_parts_baisse_icf.png (+ copie pour la synthèse Word)
# ============================================================================

library(ggplot2)

lire_part <- function(f, filtre) read_csv(f, show_col_types = FALSE) %>% filter({{ filtre }})

couple <- lire_part("Output/couple_naissances_individus.csv",
                    bloc == "4. Composition a taux fixes" & cle == "Groupe = vie en couple" &
                      grepl("taux 2014", indicateur) & grepl("ICF", indicateur))$valeur
seuil <- read_csv("Output/seuil_surface_decomposition_2014.csv", show_col_types = FALSE)
logement <- seuil$part_de_la_baisse_pct[seuil$bornes == "60 / 90 / 120" & seuil$canal == "Surface de 2014"]
log_bas  <- read_csv("Output/decomposition_natalite_2014.csv", show_col_types = FALSE) %>%
  filter(bloc == "Contrefactuel - Logement predetermine (retenu)", cle == "Surface de 2014") %>% pull(part)
log_haut <- seuil$part_de_la_baisse_pct[seuil$bornes == "50 / 70 / 90 / 120 (etude)" &
                                          seuil$canal == "Surface de 2014"]
age <- read_csv("Output/poids_relatif_canaux_2014.csv", show_col_types = FALSE) %>%
  filter(modele == "Logement predetermine (retenu)", grepl("Structure par age", canal)) %>%
  pull(part_de_la_baisse_pct)
srcv <- read_csv("Output/politique_familiale_decomposition_2014.csv", show_col_types = FALSE) %>%
  filter(bareme == 2014, echantillon == "Ensemble")
erfs <- effet_relatif_erfs("2014-2023", euros = 2025)
recul <- (srcv$gain_bareme - srcv$gain_2025) / 1000          # k€ de 2025 par an
baisse <- (ICF_2025 - ICF_2014) / ICF_2014
pf <- tibble(part = 100 * erfs$effet * recul / -baisse, bas = 100 * erfs$bas * recul / -baisse,
             haut = 100 * erfs$haut * recul / -baisse)
# Variante : effet estimé sur 2005-2023, plus précis (citée dans la légende)
erfs2 <- effet_relatif_erfs("2005-2023", euros = 2025)
pf2 <- tibble(part = 100 * erfs2$effet * recul / -baisse, bas = 100 * erfs2$bas * recul / -baisse,
              haut = 100 * erfs2$haut * recul / -baisse)
print(bind_rows(pf %>% mutate(effet = "2014-2023"), pf2 %>% mutate(effet = "2005-2023")))

parts <- tibble(
  facteur = c("Recul de la vie en couple", "Logement : petites surfaces",
              "Politique familiale", "Âge des couples"),
  part    = c(couple, logement, pf$part, age),
  fourchette = c("33 à 34 %", sprintf("%d à %d %%", round(log_bas), round(log_haut)),
                 gsub("-", "−", sprintf("%d à %d %%", round(pf$bas), round(pf$haut))), "2 à 4 %")) %>%
  mutate(valeur = pmax(part, 0))
parts <- bind_rows(parts, tibble(facteur = "Non expliqué", part = 100 - sum(parts$valeur),
                                 valeur = 100 - sum(parts$valeur), fourchette = ""))
print(parts)
signe <- function(x) gsub("-", "−", sprintf("%+d", round(x)))
hors_barre <- sprintf(paste("Hors de la barre : politique familiale %s %% (effet ERFS 2014-2023, intervalle %s ;",
                            "%s %% avec l'effet 2005-2023) ;\nstatuts d'occupation −10 %%."),
                      gsub("-", "−", round(pf$part)), parts$fourchette[parts$facteur == "Politique familiale"],
                      signe(pf2$part))
write_csv(parts, "Output/graph_parts_baisse_icf.csv")

# Palette catégorielle de référence (ordre fixe), gris pour le reste
COULEURS <- c("Recul de la vie en couple" = "#2a78d6", "Logement : petites surfaces" = "#eb6834",
              "Politique familiale" = "#8dd7bc", "Âge des couples" = "#eda100",
              "Non expliqué" = "#d9d9d6")
ENCRE <- c("#ffffff", "#0b0b0b", "#0b0b0b", "#0b0b0b", "#0b0b0b")

# Le premier facteur est empilé contre l'origine, à gauche.
p <- parts %>% mutate(milieu = cumsum(valeur) - valeur / 2, encre = ENCRE,
                      etiquette = paste0(round(valeur), " %"),
                      facteur = factor(facteur, rev(facteur)))
# Segments assez larges : étiquette dedans ; sinon au-dessus. La politique
# familiale, estimation non significative, est en teinte claire (dans la
# palette, pour que la légende corresponde).
p <- p %>% mutate(dedans = valeur >= 9, visible = valeur > 0)
if (pf$part > 0) hors_barre <- "Hors de la barre : statuts d'occupation −10 %."

g <- ggplot(p) +
  geom_col(aes(x = 1, y = valeur, fill = facteur), width = 0.55,
           colour = "white", linewidth = 0.8) +
  # Fourchettes sous la barre ; celle de la politique familiale une ligne plus bas, son segment
  # étant étroit et voisin de celui de l'âge
  geom_text(data = filter(p, fourchette != "", visible),
            aes(x = if_else(as.character(facteur) == "Politique familiale", 0.47, 0.6), y = milieu, label = fourchette),
            size = 3.4, colour = "#52514e") +
  geom_text(data = filter(p, dedans), aes(x = 1, y = milieu, label = etiquette, colour = I(encre)),
            size = 5.2, fontface = "bold") +
  geom_text(data = filter(p, !dedans, visible), aes(x = 1.42, y = milieu, label = etiquette),
            size = 4.2, colour = "#0b0b0b") +
  geom_segment(data = filter(p, !dedans, visible), aes(x = 1.29, xend = 1.36, y = milieu, yend = milieu),
               colour = "#52514e", linewidth = 0.3) +
  coord_flip(clip = "off") +
  scale_fill_manual(values = COULEURS, breaks = names(COULEURS), name = NULL) +
  scale_y_continuous(breaks = seq(0, 100, 20), labels = function(x) paste0(x, " %"),
                     expand = expansion(mult = c(0, 0.01))) +
  scale_x_continuous(limits = c(0.4, 1.5)) +
  labs(x = NULL, y = "Part de la baisse de l'ICF entre 2014 et 2025 (−22 %)", caption = hors_barre) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_minimal(base_size = 12) +
  theme(axis.text.y = element_blank(), panel.grid = element_blank(),
        axis.text.x = element_text(colour = "#52514e"),
        axis.title.x = element_text(colour = "#52514e", size = 10.5, margin = margin(t = 6)),
        legend.position = "bottom", legend.text = element_text(size = 10.5),
        plot.caption = element_text(colour = "#52514e", size = 9.5, hjust = 0),
        plot.margin = margin(4, 16, 4, 16))

for (f in c("Output/graph_parts_baisse_icf.png", "pdf/synthese/graph_parts_baisse_icf.png"))
  ggsave(f, g, width = 8, height = 3.7, dpi = 250, bg = "white")
cat("Exporte : Output/graph_parts_baisse_icf.{csv,png}\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  C08 · Décomposition SRCV par quartile de niveau de vie et par diplôme
#  Script d'origine : R/41_decomposition_icf_par_quartile.R
#  Période SRCV : 2014 (vagues 2014-2025)
#  Rôle : Synthèse, page (variante SRCV par quartile). Gains simulés de P01 (cache).
#  Écrit dans Output/ : decomposition_icf_par_quartile.csv, decomposition_icf_par_diplome.csv
# ════════════════════════════════════════════════════════════════════════════
section("C08", "Décomposition SRCV par quartile de niveau de vie et par diplôme", periode = 2014, {
# ============================================================================
#  SRCV — 41. La figure de synthèse par groupe social : part de la baisse de
#             l'ICF 2014-2025 associée à chaque facteur, par quartile de
#             niveau de vie et par diplôme de la femme
# ----------------------------------------------------------------------------
#  À lancer avec SRCV_DEBUT=2014 (réutilise les gains simulés du script 38).
#
#  Deux découpages :
#   - Quartiles du niveau de vie du MÉNAGE des femmes de 15 à 49 ans (revenu
#     disponible hors prestations familiales, minima et aides au logement, par
#     unité de consommation avant la naissance), seuils calculés dans chaque
#     vague sur les femmes, puis appliqués aux couples. ⚠️ Une femme qui vit
#     seule n'a qu'un revenu et tombe en Q1 : le recul de la vie en couple
#     remplit mécaniquement Q1, ce qui gonfle ce segment (66 % de la baisse en
#     Q1 ; même résultat à seuils 2014 fixes en euros constants).
#   - Diplôme de la femme (DDIPL : bac+3 ou plus, bac+2, bac, CAP-BEP ou
#     moins), qui ne dépend pas de la vie en couple. Femmes de 25 à 49 ans
#     seulement : avant 25 ans, beaucoup étudient encore et leur diplôme du
#     moment les classe à tort parmi les moins diplômées.
#
#  Facteurs, dans chaque groupe :
#   - Vie en couple : composition à taux fixés, comme le script 34 — part des
#     femmes en couple à âge donné, 2014 puis 2024-2025, avec les taux de
#     naissance de 2014 par âge et vie en couple (taux nationaux, plus stables
#     que ceux d'un groupe).
#   - Logement, petites surfaces : modèle en tranches 60/90/120 sur les
#     couples installés (script 30) ; surfaces de 2014 du groupe transposées
#     aux couples de 2025 du groupe.
#   - Âge des couples : modèle linéaire sur les installés (script 23) ; recul
#     NATIONAL de l'âge à parité donnée (2014 -> 2025), appliqué aux couples de
#     2025 du groupe. Mesuré groupe par groupe, il reflétait la recomposition
#     des groupes (−48 à +94 %), pas le report des naissances.
#   - Politique familiale : effet relatif de 1 000 € de gain estimé dans
#     l'ERFS 2014-2023 (script 57, 16 000 naissances), appliqué au recul du
#     gain d'un enfant des couples de 2025 du groupe entre les barèmes 2014 et
#     2025 (gains simulés du script 38), avec son intervalle à 95 % ; variante
#     avec l'effet estimé sur 2005-2023 (`pf_0523`), plus précis. L'estimation
#     de SRCV (modèle du script 38), trop imprécise, est gardée pour mémoire
#     (`politique_familiale_srcv`).
#  Toutes les parts sont rapportées à la baisse NATIONALE de l'ICF (−22 %) :
#  le « non expliqué » suppose que chaque groupe a baissé comme la moyenne.
#  Sorties : Output/decomposition_icf_par_quartile.csv,
#            Output/decomposition_icf_par_diplome.csv (graphiques : script 42)
# ============================================================================

bloc_38_donnees(); bloc_38_gain_moyen()   # §0-§1 du script 38
# (fin de l'emprunt au script 38)

BAISSE <- (ICF_2025 - ICF_2014) / ICF_2014
AGES <- c(14, 24, 29, 34, 39, 49)
ANS_Q <- c("2014", "2024", "2025")
DIPLOMES <- c("1" = "Supérieur (bac+3 ou plus)", "3" = "Bac+2", "4" = "Bac",
              "5" = "CAP-BEP ou moins", "6" = "CAP-BEP ou moins", "7" = "CAP-BEP ou moins")

# ── §1 Femmes de 15 à 49 ans : niveau de vie, quartile, diplôme ────────────
niveau_vie_menages <- function(an) {
  cfg <- VAGUES[[an]]; v <- cfg$vars
  m <- lire_srcv(cfg$men)
  tr <- function(x) { k <- names(m)[toupper(names(m)) == x]; coalesce(num(m[[k[1]]]), 0) }
  tibble(id_men = normaliser_id(m[[v[["id"]]]]), poids = num(m[[v[["poids"]]]]),
         remb = coalesce(num(m[[v[["rembours"]]]]), 0),
         revenu_hp = num(m[[v[["revenu"]]]]) - tr("HY050N") - tr("HY060N") - tr("HY070N"),
         uc = num(m$HX050)) %>%
    filter(!is.na(poids), poids > 0, remb <= MENSUALITE_MAX)
}
individus <- map(set_names(ANS_Q), function(an) {
  i <- lire_srcv(VAGUES[[an]]$ind); names(i) <- toupper(names(i))
  i %>% mutate(id_men = cle_menage_ind(i), rb030 = trimws(as.character(RB030)),
               age = ages_individus(i, an), anais = num(ANAIS),
               sexe = trimws(as.character(SEXE)), couple = num(COUPLE),
               lien = trimws(as.character(LIENPREF)),
               diplome = unname(DIPLOMES[trimws(as.character(DDIPL))]))
})
femmes <- imap_dfr(individus, function(i, an) {
  meres <- i %>% filter(anais >= as.integer(an) - 1, !is.na(RB230)) %>%
    transmute(rb030 = trimws(as.character(RB230))) %>% distinct() %>% mutate(naiss = 1L)
  i %>% filter(sexe == "2", age >= 15, age <= 49) %>%
    left_join(meres, by = "rb030") %>%
    mutate(naiss = coalesce(naiss, 0L), annee = an,
           en_couple = coalesce(couple == 1, FALSE),
           age_cl = cut(age, AGES)) %>%
    inner_join(niveau_vie_menages(an), by = "id_men") %>%
    group_by(id_men) %>% mutate(uc_avant = pmax(uc - 0.3 * sum(naiss), 1)) %>% ungroup() %>%
    mutate(nv = revenu_hp / uc_avant) %>%
    select(annee, age, age_cl, en_couple, naiss, nv, diplome, poids)
}) %>% filter(!is.na(nv))

seuils <- femmes %>% group_by(annee) %>%
  summarise(s1 = wquantile(nv, poids, .25), s2 = wquantile(nv, poids, .5),
            s3 = wquantile(nv, poids, .75), .groups = "drop")
classer <- function(d, nv) d %>% left_join(seuils, by = "annee") %>%
  mutate(q = case_when({{ nv }} < s1 ~ "Q1", {{ nv }} < s2 ~ "Q2",
                       {{ nv }} < s3 ~ "Q3", TRUE ~ "Q4")) %>%
  select(-s1, -s2, -s3)
femmes <- classer(femmes, nv) %>% mutate(periode = if_else(annee == "2014", "A", "B"))
cat("Seuils de niveau de vie (€ courants/an/UC) :\n"); print(as.data.frame(seuils))

# Diplôme de la femme du couple (personne de référence ou conjointe)
diplome_couples <- imap_dfr(individus, function(i, an)
  i %>% filter(sexe == "2", lien %in% c("00", "01", "0", "1")) %>%
    transmute(cle = paste(an, id_men, sep = "_"), diplome) %>% distinct(cle, .keep_all = TRUE))

# ── §2 Vie en couple : composition à taux fixés ────────────────────────────
taux_A <- femmes %>% filter(periode == "A") %>% group_by(age_cl, en_couple) %>%
  summarise(r = weighted.mean(naiss, poids), .groups = "drop")
effet_couple <- function(d) {
  p <- d %>% group_by(periode, age_cl, en_couple) %>% summarise(w = sum(poids), .groups = "drop") %>%
    group_by(periode, age_cl) %>% mutate(pg = w / sum(w)) %>% ungroup() %>%
    group_by(periode) %>% mutate(a = w / sum(w)) %>% ungroup()
  aB <- p %>% filter(periode == "B") %>% group_by(age_cl) %>% summarise(aB = sum(a), .groups = "drop")
  taux <- function(per) p %>% filter(periode == per) %>% select(age_cl, en_couple, pg) %>%
    left_join(taux_A, by = c("age_cl", "en_couple")) %>% group_by(age_cl) %>%
    summarise(R = sum(pg * r), .groups = "drop") %>% left_join(aB, by = "age_cl") %>%
    summarise(t = sum(aB * R, na.rm = TRUE)) %>% pull(t)
  taux("B") / taux("A") - 1
}
en_couple <- function(d) tibble(
  en_couple_2014 = 100 * weighted.mean(d$en_couple[d$periode == "A"], d$poids[d$periode == "A"]),
  en_couple_2425 = 100 * weighted.mean(d$en_couple[d$periode == "B"], d$poids[d$periode == "B"]))

# ── §3 Couples : logement, âge, politique familiale ────────────────────────
des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
fit <- function(d, f) { d <- droplevels(d)
  svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit")) }
F_POOLE <- naiss01 ~ surface_10 + cout_m2_reel + nv_10k + statut3 + age_c + I(age_c^2) +
  demenage + csp + urbain + zeat + factor(annee) + nb_enfants + taille_avant
F_PF <- update(F_POOLE, . ~ . + gain_1k + gain_ref_1k + I(nv_10k^2) + benjamin_3)
BORNES <- c(-Inf, 60, 90, 120, Inf)
tr <- function(x) x %>% mutate(surf_tr = factor(cut(surface, BORNES, labels = paste0("T", 1:4),
                                                    right = FALSE), levels = paste0("T", 1:4)))

df <- df %>% mutate(anciennete = annee_num - datent) %>%
  filter(if_all(all_of(setdiff(all.vars(F_PF), "annee")), ~ !is.na(.x)))
di <- filter(df, anciennete >= 3)
m_tr  <- fit(tr(di), update(F_POOLE, . ~ . - surface_10 + surf_tr))
m_lin <- fit(di, F_POOLE)
m_pf  <- fit(df, F_PF)
ERFS  <- effet_relatif_erfs("2014-2023", euros = 2025)   # retenu (période des réformes)
ERFS2 <- effet_relatif_erfs("2005-2023", euros = 2025)   # variante, plus précise
for (e in list(ERFS, ERFS2))
  cat("Effet relatif de 1 000 € (de 2025) de gain, ERFS", e$periode, ":", round(100 * e$effet, 2),
      "% [", round(100 * e$bas, 2), ";", round(100 * e$haut, 2), "]\n")

# `diplome` des données préparées est celui de la personne de référence : on le
# remplace par celui de la femme.
couples <- df %>% filter(annee %in% c("2014", "2025")) %>% classer(niveau_vie) %>%
  select(-any_of("diplome")) %>% left_join(diplome_couples, by = "cle")
predire <- function(m, d) weighted.mean(as.numeric(predict(m, newdata = d, type = "response")),
                                        d$poids)
transposer_par <- function(x, w, g, x_ref, w_ref, g_ref, n_min = 30) {
  out <- x
  for (lv in unique(as.character(g[!is.na(g)]))) {
    i <- which(as.character(g) == lv); j <- which(as.character(g_ref) == lv)
    if (length(j) >= n_min) out[i] <- transposer(x[i], w[i], x_ref[j], w_ref[j])
  }
  out
}
effets_couples <- function(d) {
  d25 <- filter(d, annee == "2025"); d14 <- filter(d, annee == "2014")
  cf_s <- d25 %>% mutate(surface = transposer(surface, poids, d14$surface, d14$poids),
                         surface_10 = surface / 10)
  cf_a <- d25 %>% mutate(age_femme = age_cf, age_c = (age_femme - 30) / 10)
  cf_p <- d25 %>% mutate(gain_1k = gain_ref_1k)
  dg <- weighted.mean(d25$gain_ref_1k - d25$gain_1k, d25$poids)   # k€ de 2025
  tibble(logement = predire(m_tr, tr(cf_s)) / predire(m_tr, tr(d25)) - 1,
         age = predire(m_lin, cf_a) / predire(m_lin, d25) - 1,
         politique_familiale = ERFS$effet * dg, pf_ic_bas = ERFS$bas * dg, pf_ic_haut = ERFS$haut * dg,
         pf_0523 = ERFS2$effet * dg, pf_0523_bas = ERFS2$bas * dg, pf_0523_haut = ERFS2$haut * dg,
         politique_familiale_srcv = predire(m_pf, cf_p) / predire(m_pf, d25) - 1,
         recul_gain_euros = 1000 * dg,
         n_couples_2025 = nrow(d25), naissances_2025 = sum(d25$naiss01))
}

# ── §4 Assemblage, pour chaque découpage ───────────────────────────────────
#  vie en couple : rel < 0 (le recul abaisse la natalité) ; les autres canaux :
#  rel > 0 (le retour à 2014 la relève). Parts de la baisse nationale.
decomposer <- function(f, cpl, groupe, niveaux) {
  # Âge : recul NATIONAL (dans la population du découpage), appliqué à chaque
  # couple de 2025 selon son rang à parité donnée. Transposé groupe par groupe,
  # il mesurait surtout la recomposition des groupes (les jeunes générations
  # plus diplômées vieillissent le groupe CAP-BEP), d'où des valeurs de −48 à
  # +94 % sans rapport avec le report des naissances.
  c25 <- filter(cpl, annee == "2025"); c14 <- filter(cpl, annee == "2014")
  cpl <- cpl %>% mutate(age_cf = age_femme)
  cpl$age_cf[cpl$annee == "2025"] <- transposer_par(c25$age_femme, c25$poids, c25$nb_enfants,
                                                    c14$age_femme, c14$poids, c14$nb_enfants)
  un <- function(ff, cc, lib) bind_cols(
    tibble(groupe = lib, vie_en_couple = 100 * effet_couple(ff) / BAISSE),
    effets_couples(cc) %>% mutate(across(c(logement, age, politique_familiale, pf_ic_bas, pf_ic_haut,
                                           pf_0523, pf_0523_bas, pf_0523_haut, politique_familiale_srcv),
                                         ~ 100 * .x / -BAISSE)),
    en_couple(ff))
  bind_rows(un(f, cpl, "Ensemble"),
            map_dfr(niveaux, ~ un(filter(f, .data[[groupe]] == .x),
                                  filter(cpl, .data[[groupe]] == .x), .x))) %>%
    mutate(non_explique = 100 - vie_en_couple - logement - age - politique_familiale,
           across(where(is.double), ~ round(.x, 1)))
}
par_quartile <- decomposer(femmes, couples, "q", c("Q1", "Q2", "Q3", "Q4"))
par_diplome <- decomposer(filter(femmes, age >= 25), filter(couples, age_femme >= 25),
                          "diplome", unique(unname(DIPLOMES)))
cat("\nPart de la baisse nationale de l'ICF (−22 %), par quartile de niveau de vie :\n")
print(as.data.frame(par_quartile), row.names = FALSE)
cat("\nPar diplôme de la femme (25-49 ans) :\n")
print(as.data.frame(par_diplome), row.names = FALSE)
write_csv(par_quartile, "Output/decomposition_icf_par_quartile.csv")
write_csv(par_diplome, "Output/decomposition_icf_par_diplome.csv")

# Graphiques : R/42_graphique_parts_icf_quartiles.R (lit les sorties ci-dessus).
})

# ════════════════════════════════════════════════════════════════════════════
#  C09 · Graphiques de la décomposition SRCV par quartile et diplôme
#  Script d'origine : R/42_graphique_parts_icf_quartiles.R
#  Période SRCV : sans objet
#  Rôle : Synthèse et page (figure par quartile).
# ════════════════════════════════════════════════════════════════════════════
section("C09", "Graphiques de la décomposition SRCV par quartile et diplôme", {
# ============================================================================
#  SRCV — 42. Graphiques : part de la baisse de l'ICF 2014-2025 associée à
#             chaque facteur, ensemble et par groupe (quartile de niveau de
#             vie, puis diplôme de la femme)
# ----------------------------------------------------------------------------
#  Même codage que la figure de synthèse (script 39), une barre par quartile.
#  Barres DIVERGENTES : dans un groupe, un facteur peut être négatif ou la
#  somme dépasser 100 % (« non expliqué » négatif) ; ces valeurs partent à
#  gauche de zéro au lieu d'être tronquées. Le trait pointillé marque 100 % de
#  la baisse nationale.
#  Entrées : Output/decomposition_icf_par_{quartile,diplome}.csv (script 41).
#  Sorties : Output/graph_parts_icf_{quartiles,diplome}.png (+ copies pour la
#            synthèse)
# ============================================================================

library(ggplot2)

FACTEURS <- c("Recul de la vie en couple" = "vie_en_couple",
              "Logement : petites surfaces" = "logement",
              "Politique familiale" = "politique_familiale",
              "Âge des couples" = "age", "Non expliqué" = "non_explique")
COULEURS <- c("Recul de la vie en couple" = "#2a78d6", "Logement : petites surfaces" = "#eb6834",
              "Politique familiale" = "#8dd7bc", "Âge des couples" = "#eda100",
              "Non expliqué" = "#d9d9d6")
ENCRE <- c("Recul de la vie en couple" = "#ffffff", "Logement : petites surfaces" = "#0b0b0b",
           "Politique familiale" = "#0b0b0b", "Âge des couples" = "#0b0b0b",
           "Non expliqué" = "#0b0b0b")
graphique <- function(entree, sortie, LIGNES) {
  # Positions des étiquettes : les valeurs positives s'empilent vers la droite,
  # les négatives vers la gauche, chacune dans l'ordre des facteurs.
  long <- read_csv(entree, show_col_types = FALSE) %>% select(groupe, all_of(FACTEURS)) %>%
    tidyr::pivot_longer(-groupe, names_to = "facteur", values_to = "valeur") %>%
    mutate(facteur = factor(facteur, names(FACTEURS)),
           ligne = factor(LIGNES[groupe], rev(LIGNES))) %>%
    group_by(ligne) %>% arrange(facteur, .by_group = TRUE) %>%
    mutate(pos = pmax(valeur, 0), neg = pmin(valeur, 0),
           milieu = if_else(valeur >= 0, cumsum(pos) - pos / 2, cumsum(neg) - neg / 2)) %>%
    ungroup()

  g <- ggplot(long, aes(ligne, valeur, fill = facteur)) +
    geom_col(width = 0.62, colour = "white", linewidth = 0.8,
             position = position_stack(reverse = TRUE)) +
    geom_hline(yintercept = 0, colour = "#52514e", linewidth = 0.4) +
    geom_hline(yintercept = 100, colour = "#52514e", linewidth = 0.4, linetype = "dashed") +
    geom_text(data = filter(long, abs(valeur) >= 6),
              aes(y = milieu, label = paste0(gsub("-", "−", round(valeur)), " %"),
                  colour = I(ENCRE[as.character(facteur)])),
              size = 3.7, fontface = "bold") +
    coord_flip(clip = "off") +
    scale_fill_manual(values = COULEURS, name = NULL) +
    scale_y_continuous(breaks = seq(-40, 160, 20),
                       labels = function(x) paste0(gsub("-", "−", x), " %"),
                       expand = expansion(mult = c(0.02, 0.02))) +
    labs(x = NULL, y = "Part de la baisse nationale de l'ICF entre 2014 et 2025 (−22 %)") +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank(), legend.position = "bottom",
          legend.text = element_text(size = 10.5),
          axis.text.y = element_text(colour = "#0b0b0b", size = 11),
          axis.text.x = element_text(colour = "#52514e"),
          axis.title.x = element_text(colour = "#52514e", size = 10.5, margin = margin(t = 6)),
          plot.margin = margin(4, 16, 4, 4))

  for (d in c("Output", "pdf/synthese"))
    ggsave(file.path(d, sortie), g, width = 8.5, height = 4.4, dpi = 250, bg = "white")
  cat("Exporte :", sortie, "\n")
}

graphique("Output/decomposition_icf_par_quartile.csv", "graph_parts_icf_quartiles.png",
          c("Ensemble" = "Ensemble", "Q1" = "Q1 (les plus modestes)", "Q2" = "Q2",
            "Q3" = "Q3", "Q4" = "Q4 (les plus aisés)"))
graphique("Output/decomposition_icf_par_diplome.csv", "graph_parts_icf_diplome.png",
          c("Ensemble" = "Ensemble (25-49 ans)",
            "Supérieur (bac+3 ou plus)" = "Supérieur (bac+3 ou plus)", "Bac+2" = "Bac+2",
            "Bac" = "Bac", "CAP-BEP ou moins" = "CAP-BEP ou moins"))
})

# ════════════════════════════════════════════════════════════════════════════
#  C10 · Décomposition de référence au recensement, 2014-2023
#  Script d'origine : R/68_decomposition_recensement.R
#  Période SRCV : sans objet
#  Rôle : Bilan 3.1, diaporama, synthèse : la part de chaque facteur, par diplôme (§5) et par
#         profession (§6). Lit C02, C03, P06 et P14 (fichier 2).
# ════════════════════════════════════════════════════════════════════════════
section("C10", "Décomposition de référence au recensement, 2014-2023", {
# ============================================================================
#  68. Décomposition de la baisse des naissances par femme au recensement,
#      2014 -> 2023 : la référence de la décomposition
# ----------------------------------------------------------------------------
#  SRCV (scripts 34, 39, 41) décompose la baisse de l'ICF 2014-2025 sur
#  quelques milliers de couples. Le recensement en compte 1,9 million par
#  millésime, avec 100 fois plus de naissances ; il contredit SRCV sur le
#  logement (pas de rétrécissement des surfaces) et sur l'âge des couples
#  (script 66, §2 bis). Il devient la référence ; SRCV reste en variante, seul
#  à mesurer le niveau de vie (quartiles).
#
#  Naissances par femme du recensement (somme des taux par âge, 15-49 ans,
#  script 66) : 1,77 (2014) -> 1,50 (2023), −15 % (ICF Insee −16 %).
#  1. Trois termes (script 66, §2) : part des femmes en couple à âge donné,
#     taux des couples, taux hors couple.
#  2. Le terme « taux des couples » se partage :
#     - logement : surface, place pour un enfant, statut d'occupation, et les
#       trois croisés ; répartition de 2014 à âge et nombre d'enfants donnés
#       (nombre d'enfants de 2023), taux de 2023, pondérée par la part en
#       couple de 2023 à chaque âge ; couples de la famille principale
#       (extraits du script 48) ;
#     - politique familiale (barème) : part de la baisse 2014-2023 estimée dans
#       l'ERFS (script 57), même période ; variante avec l'effet 2005-2023 ;
#     - offre d'accueil (script 65) : part du recul 2019-2023 du taux des
#       couples, rapportée au terme « taux des couples » ;
#     - âge des couples : neutralisé par construction (somme de taux par âge) ;
#       à parité donnée, il ne joue pas non plus sur le taux brut (script 66) ;
#     - le reste, non expliqué : moins de premiers enfants à âge donné, qui se
#       répercute sur les rangs suivants (script 66, §2 bis).
#  3. Vie en couple : part liée à la tension immobilière (script 67).
#  4. Par diplôme de la femme, 25-49 ans (avant 25 ans, beaucoup étudient).
#  ⚠️ Naissance = nouveau-né vivant avec sa mère ; nombre d'enfants = enfants
#     présents au logement (sous-estimé après 40 ans).
#  Entrées : cache du script 66 (cohabitation_cellules.rds), extraits du
#            script 48, sorties des scripts 57, 65, 66 et 67
#  Sortie  : Output/decomposition_recensement.csv
# ============================================================================


ANS    <- c("2014", "2023")
F_CELL <- file.path(DIR_RP, "_extrait", "cohabitation_cellules.rds")
if (!file.exists(F_CELL)) stop("Lancer d'abord R/66_vie_en_couple_recensement.R (cache des cellules).")
DIPLOMES <- c("Infra CAP", "CAP-BEP", "Bac", "Superieur")

# ── §1 Trois termes ────────────────────────────────────────────────────────
femmes <- as_tibble(readRDS(F_CELL)) %>% filter(annee %in% ANS, sexe == "2") %>% mutate(couple = cohab == "En couple")
par_age <- function(x) x %>% group_by(annee, age, couple) %>% summarise(n = sum(n), naiss = sum(naiss), .groups = "drop") %>%
  group_by(annee, age) %>% mutate(p = n / sum(n)) %>% ungroup() %>%
  mutate(r = if_else(n > 0, naiss / n, 0), k = if_else(couple, "c", "h")) %>% select(annee, age, k, p, r) %>%
  pivot_wider(names_from = k, values_from = c(p, r), values_fill = 0)
trois_termes <- function(l) {
  j <- inner_join(filter(l, annee == "2014"), filter(l, annee == "2023"), by = "age", suffix = c("0", "1"))
  tibble(icf_2014 = sum(j$p_c0 * j$r_c0 + j$p_h0 * j$r_h0), icf_2023 = sum(j$p_c1 * j$r_c1 + j$p_h1 * j$r_h1),
         vie_en_couple = sum((j$p_c1 - j$p_c0) * (j$r_c0 - j$r_h0)), taux_couples = sum(j$p_c1 * (j$r_c1 - j$r_c0)),
         hors_couple = sum(j$p_h1 * (j$r_h1 - j$r_h0))) %>% mutate(variation = icf_2023 - icf_2014, .after = icf_2023)
}
l_ens <- par_age(femmes)
tt <- trois_termes(l_ens)
cat("Naissances par femme du recensement :", round(tt$icf_2014, 3), "->", round(tt$icf_2023, 3),
    sprintf("(%+.1f %%)\n", 100 * tt$variation / tt$icf_2014))
print(as.data.frame(tt %>% mutate(across(c(vie_en_couple, taux_couples, hors_couple), ~ 100 * .x / tt$variation,
                                         .names = "part_{.col}_pct")) %>% mutate(across(where(is.double), ~ round(.x, 3)))))

# ── §2 Logement, à âge et nombre d'enfants donnés ──────────────────────────
cp <- map_dfr(ANS, ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", surf %in% as.character(1:7), !is.na(place), !is.na(stocd)) %>%
  transmute(annee, hh, poids, naiss01, age = age_femme, parite = pmin(nb_enf_avant, 3L), dipl = as.character(diplome4),
            surface = surf, surface3 = case_when(surf %in% c("1", "2", "3") ~ "Moins de 60 m2",
                                                 surf %in% c("4", "5") ~ "60 a 99 m2", TRUE ~ "100 m2 ou plus"),
            place = as.character(place),
            statut = case_when(stocd == "10" ~ "Proprietaire", stocd == "22" ~ "Locataire HLM",
                               stocd %in% c("21", "23") ~ "Locataire prive", TRUE ~ "Loge gratuitement"),
            croise = paste(statut, surface3, place, sep = " | "))
cat("\nCouples (famille principale, logement renseigné) :", paste(table(cp$annee), collapse = " / "), "\n")
LOGEMENT <- c("Surface (7 tranches)" = "surface", "Place pour un enfant" = "place",
              "Statut d'occupation" = "statut", "Statut x surface x place" = "croise")
#  Effet sur la somme des taux : sum_a p_c,2023(a) x [taux observé(a) − taux à logement de 2014(a)] ;
#  négatif si le logement des couples a évolué dans le sens de moins de naissances.
effet_logement <- function(x, l, var) {
  cel <- x %>% group_by(annee, age, parite, h = .data[[var]]) %>%
    summarise(w = sum(poids), nb = sum(poids * naiss01), .groups = "drop")
  ak <- cel %>% group_by(annee, age, parite) %>% summarise(W = sum(w), R = sum(nb) / sum(w), .groups = "drop") %>%
    group_by(annee, age) %>% mutate(S = W / sum(W)) %>% ungroup()
  a1 <- ak %>% filter(annee == "2023") %>% select(age, parite, S1 = S, R1 = R)
  cf <- cel %>% filter(annee == "2014") %>%
    left_join(ak %>% filter(annee == "2014") %>% select(age, parite, W), by = c("age", "parite")) %>%
    transmute(age, parite, h, s0 = w / W) %>%
    left_join(cel %>% filter(annee == "2023") %>% transmute(age, parite, h, r1 = nb / w), by = c("age", "parite", "h")) %>%
    inner_join(a1, by = c("age", "parite")) %>% mutate(r1 = coalesce(r1, R1)) %>%   # cellule absente en 2023 : taux de l'âge x parité
    group_by(age) %>% summarise(r_cf = sum(S1 * s0 * r1), .groups = "drop")
  a1 %>% group_by(age) %>% summarise(r_obs = sum(S1 * R1), .groups = "drop") %>% inner_join(cf, by = "age") %>%
    inner_join(l %>% filter(annee == "2023") %>% select(age, p_c1 = p_c), by = "age") %>%
    summarise(effet = sum(p_c1 * (r_obs - r_cf))) %>% pull(effet)
}
logement <- imap_dfr(LOGEMENT, ~ tibble(variable = .y, effet = effet_logement(cp, l_ens, .x))) %>%
  mutate(part_pct = 100 * effet / tt$variation)
cat("\nLogement : part de la baisse due à l'évolution du logement des couples, à âge et nombre d'enfants donnés (%) :\n")
print(as.data.frame(logement %>% mutate(across(where(is.double), ~ round(.x, 4)))), row.names = FALSE)
cat("\nRépartition des couples (%) :\n")
for (v in c("surface3", "place", "statut"))
  print(as.data.frame(cp %>% count(annee, m = .data[[v]], wt = poids) %>% group_by(annee) %>%
                        mutate(pct = round(100 * n / sum(n), 1)) %>% select(-n) %>% pivot_wider(names_from = annee, values_from = pct)))

# ── §3 Politique familiale, offre d'accueil, âge, tension ──────────────────
erfs <- read.csv("Output/erfs_politique_familiale.csv", encoding = "UTF-8") %>%
  filter(bloc == "Part de la baisse 2014-2023", mesure == "Gain et gain a bareme fixe", rang == "Ensemble, effet commun") %>%
  select(estimation, part_baisse_icf_pct, ic_bas, ic_haut)
stopifnot(nrow(erfs) == 2)
cat("\nPolitique familiale (ERFS, part de la baisse 2014-2023) :\n"); print(erfs)
acc <- read.csv("Output/accueil_jeune_enfant.csv", encoding = "UTF-8") %>%
  filter(!is.na(part_pct), niveau == "Departement", echantillon == "Ensemble")
stopifnot(nrow(acc) == 1)
k_couples <- tt$taux_couples / tt$variation          # le terme « taux des couples », en part de la baisse
accueil <- tibble(part = acc$part_pct * k_couples, bas = acc$part_bas * k_couples, haut = acc$part_haut * k_couples)
r66 <- read.csv("Output/vie_en_couple_recensement.csv", encoding = "UTF-8")
age_brut <- r66 %>% filter(bloc == "Recomposition du taux brut des couples", cellules == "age dans parite (parite de 2023)") %>%
  pull(part_de_la_baisse_pct)
r67 <- read.csv("Output/vie_en_couple_canton.csv", encoding = "UTF-8")
recul <- r67 %>% filter(startsWith(bloc, "Recul et tension"), sexe == "Femmes")
tens <- r67 %>% filter(bloc == "Modeles", sexe == "Femmes", annee == 2023, groupe == "25-29 ans", issue == "En couple",
                       specification == "+ departement x millesime") %>%
  mutate(moy = if_else(startsWith(tension, "Interne"), recul$tension_int_moy, recul$abc_moy),
         part_du_recul_pct = 100 * effet_pts * moy / 10 / recul$recul_pts,
         part_baisse_pct = part_du_recul_pct * tt$vie_en_couple / tt$variation)
stopifnot(nrow(tens) == 2)
cat("\nTension immobilière (script 67) : part du recul de la vie en couple à 25-29 ans, et de la baisse (%) :\n")
print(as.data.frame(tens %>% select(tension, effet_pts, moy, part_du_recul_pct, part_baisse_pct) %>%
                      mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §4 Synthèse ────────────────────────────────────────────────────────────
pc <- function(x) 100 * x / tt$variation
lg <- logement$part_pct[logement$variable == "Statut x surface x place"]
pf <- erfs %>% filter(estimation == "2014-2023"); pf2 <- erfs %>% filter(estimation == "2005-2023")
synthese <- tribble(
  ~facteur, ~part_pct, ~bas, ~haut, ~lecture,
  "Recul de la vie en couple", pc(tt$vie_en_couple), NA, NA, "Moins de femmes en couple a age donne",
  "  dont tension immobiliere", mean(tens$part_baisse_pct), min(tens$part_baisse_pct), max(tens$part_baisse_pct), "Script 67, deux mesures de la tension",
  "Naissances hors couple", pc(tt$hors_couple), NA, NA, "Taux des femmes qui ne vivent pas en couple",
  "Taux des couples a age donne", pc(tt$taux_couples), NA, NA, "Dont :",
  "  Logement (statut x surface x place)", lg, min(logement$part_pct), max(logement$part_pct), "Fourchette : chaque variable seule ou croisees",
  "  Politique familiale (bareme)", pf$part_baisse_icf_pct, pf$ic_bas, pf$ic_haut, "ERFS, effet 2014-2023, IC a 95 %",
  "  Politique familiale, effet 2005-2023", pf2$part_baisse_icf_pct, pf2$ic_bas, pf2$ic_haut, "Variante",
  "  Offre d'accueil", accueil$part, accueil$bas, accueil$haut, "Script 65, recul 2019-2023",
  "  Age des couples", 0, NA, NA, sprintf("Neutralise par construction ; taux brut, a parite donnee : %.1f %%", age_brut),
  "  Non explique", pc(tt$taux_couples) - lg - pf$part_baisse_icf_pct - accueil$part, NA, NA,
  "Moins de premiers enfants a age donne") %>%
  mutate(enfants_par_femme = -part_pct / 100 * tt$variation)
cat("\nSynthèse (parts en % de la baisse des naissances par femme, 2014-2023) :\n")
print(as.data.frame(synthese %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §5 Par diplôme de la femme, 25-49 ans ──────────────────────────────────
#  Parts rapportées à la baisse propre à chaque groupe (somme des taux de 25 à 49 ans).
par_diplome <- map_dfr(c("Ensemble (25-49 ans)", DIPLOMES), function(g) {
  f <- femmes %>% filter(age >= 25, if (g %in% DIPLOMES) dipl == g else TRUE)
  x <- cp %>% filter(age >= 25, if (g %in% DIPLOMES) dipl == g else TRUE)
  l <- par_age(f); t3 <- trois_termes(l)
  lo <- effet_logement(x, l, "croise")
  t3 %>% mutate(groupe = g, logement = lo, .before = 1)
}) %>% mutate(baisse_pct = 100 * variation / icf_2014,
              across(c(vie_en_couple, logement, taux_couples, hors_couple), ~ 100 * .x / variation, .names = "part_{.col}_pct"),
              part_taux_couples_hors_logement_pct = part_taux_couples_pct - part_logement_pct,
              part_femmes_2014_pct = NA_real_, part_femmes_2023_pct = NA_real_)
poids_dipl <- femmes %>% filter(age >= 25, dipl %in% DIPLOMES) %>% count(annee, dipl, wt = n) %>% group_by(annee) %>%
  mutate(pct = 100 * n / sum(n)) %>% select(-n) %>% pivot_wider(names_from = annee, values_from = pct, names_prefix = "p")
par_diplome <- par_diplome %>% left_join(poids_dipl, by = c("groupe" = "dipl")) %>%
  mutate(part_femmes_2014_pct = p2014, part_femmes_2023_pct = p2023) %>% select(-p2014, -p2023)
cat("\nPar diplôme (25-49 ans ; parts en % de la baisse du groupe) :\n")
print(as.data.frame(par_diplome %>% select(groupe, icf_2014, icf_2023, baisse_pct, part_vie_en_couple_pct, part_logement_pct,
                                           part_taux_couples_hors_logement_pct, part_hors_couple_pct,
                                           part_femmes_2014_pct, part_femmes_2023_pct) %>%
                      mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §6 Par groupe socioprofessionnel de la femme, 25-49 ans ───────────────
#  Le recensement ne mesure pas le revenu : le groupe socioprofessionnel remplace les quartiles de
#  niveau de vie de SRCV (script 41). Comme le diplôme, il ne dépend pas de la vie en couple (dans
#  SRCV, une femme seule n'a qu'un revenu et tombe en Q1).
#  Profession exercée, ou dernière profession pour les chômeuses : CS1 en 2014 (PCS 2003) ; STAT_GSEC
#  en 2023 (PCS 2020 ; GS n'y classe que les personnes en emploi). « Sans activité professionnelle » :
#  inactives, étudiantes, chômeuses n'ayant jamais travaillé — groupe qui dépend en partie des
#  naissances (mères qui cessent de travailler). Indépendantes : agricultrices, artisanes,
#  commerçantes, cheffes d'entreprise.
#  Cache : Data/recensement/_extrait/cellules_pcs.rds (relit les fichiers détail, ~2 min).
F_PCS   <- file.path(DIR_RP, "_extrait", "cellules_pcs.rds")
GROUPES <- c("Independantes", "Cadres", "Professions intermediaires", "Employees", "Ouvrieres", "Sans activite professionnelle")
groupe_pcs <- function(code, an) {
  code <- trimws(code)
  if (an == "2023") {   # STAT_GSEC : 1x en emploi, 2x chômeuses ayant travaillé (x = groupe 1 à 6)
    g <- if_else(substr(code, 1, 1) %in% c("1", "2") & substr(code, 2, 2) %in% as.character(1:6), substr(code, 2, 2), "0")
  } else g <- if_else(code %in% as.character(1:6), code, "0")   # CS1 : 7 retraitées, 8 autres sans activité
  case_when(g %in% c("1", "2") ~ GROUPES[1], g == "3" ~ GROUPES[2], g == "4" ~ GROUPES[3],
            g == "5" ~ GROUPES[4], g == "6" ~ GROUPES[5], TRUE ~ GROUPES[6])
}
if (!file.exists(F_PCS)) {
  suppressPackageStartupMessages(library(data.table))
  FICH <- c("2014" = "FD_INDCVI_2014.txt", "2023" = "FD_INDCVI_2023.csv"); CSV <- c("2014" = "CS1", "2023" = "STAT_GSEC")
  ext <- lapply(set_names(ANS), function(an) {
    t0 <- Sys.time()
    x <- fread(file.path(DIR_RP, FICH[[an]]), sep = ";", colClasses = "character", showProgress = FALSE,
               select = c("CANTVILLE", "NUMMI", "NUMF", "LPRF", "AGEREV", "SEXE", "IPONDI", "METRODOM", "MOCO", CSV[[an]]))
    setnames(x, CSV[[an]], "CS")
    x <- x[METRODOM == "M"]
    x[, `:=`(age = as.integer(AGEREV), w = as.numeric(IPONDI), fam = paste(CANTVILLE, NUMMI, NUMF))]
    bebes <- unique(x[LPRF == "3" & age == 0 & MOCO %in% c("11", "12"), .(fam)])[, bebe := 1L]   # comme au script 66
    x <- x[SEXE == "2" & age >= 15 & age <= 49]
    x[bebes, bebe := i.bebe, on = "fam"]
    x[, `:=`(naiss = as.integer(LPRF %in% c("1", "2") & !is.na(bebe)), couple = MOCO %in% c("21", "22"),
             grp = groupe_pcs(CS, an))]
    cel <- x[, .(n = sum(w), naiss = sum(w * naiss)), by = .(age, couple, grp)][, annee := an]
    # Clé des femmes en couple, pour classer les couples des extraits du script 48 (hh = canton-ou-ville + ménage)
    cle <- x[couple == TRUE & LPRF %in% c("1", "2"), .(hh = paste(CANTVILLE, NUMMI), age_femme = age, grp)]
    cle <- cle[, if (.N == 1) .SD, by = .(hh, age_femme)]   # clés ambiguës écartées
    cat(an, ": femmes de 15 à 49 ans", nrow(x), "; ", round(difftime(Sys.time(), t0, units = "secs")), "s\n")
    rm(x); gc(verbose = FALSE)
    list(cel = as_tibble(cel), cle = as_tibble(cle) %>% mutate(annee = an))
  })
  saveRDS(list(cel = map_dfr(ext, "cel"), cle = map_dfr(ext, "cle")), F_PCS)
}
pcs <- readRDS(F_PCS)
#  Contrôle : mêmes effectifs et naissances que les cellules du script 66
ctl <- inner_join(pcs$cel %>% group_by(annee, age) %>% summarise(n1 = sum(n), b1 = sum(naiss), .groups = "drop"),
                  femmes %>% group_by(annee, age) %>% summarise(n0 = sum(n), b0 = sum(naiss), .groups = "drop"), by = c("annee", "age"))
cat("\nGroupe socioprofessionnel : écart maximal aux cellules du script 66 (effectifs, naissances) :",
    signif(max(abs(ctl$n1 / ctl$n0 - 1)), 2), signif(max(abs(ctl$b1 / ctl$b0 - 1)), 2), "\n")
stopifnot(max(abs(ctl$n1 / ctl$n0 - 1)) < 1e-6, max(abs(ctl$b1 / ctl$b0 - 1)) < 1e-6)
fp <- pcs$cel %>% rename(dipl = grp)   # même forme que `femmes` pour par_age()
xp <- cp %>% select(-dipl) %>% left_join(pcs$cle, by = c("annee", "hh", "age" = "age_femme")) %>% rename(dipl = grp)
cat("Couples des extraits classés :", paste(round(100 * tapply(!is.na(xp$dipl), xp$annee, mean), 1), collapse = " / "), "%\n")
xp <- xp %>% filter(!is.na(dipl))
par_pcs <- map_dfr(c("Ensemble (25-49 ans)", GROUPES), function(g) {
  f <- fp %>% filter(age >= 25, if (g %in% GROUPES) dipl == g else TRUE)
  x <- xp %>% filter(age >= 25, if (g %in% GROUPES) dipl == g else TRUE)
  l <- par_age(f); t3 <- trois_termes(l)
  t3 %>% mutate(groupe = g, logement = effet_logement(x, l, "croise"), .before = 1)
}) %>% mutate(baisse_pct = 100 * variation / icf_2014,
              across(c(vie_en_couple, logement, taux_couples, hors_couple), ~ 100 * .x / variation, .names = "part_{.col}_pct"),
              part_taux_couples_hors_logement_pct = part_taux_couples_pct - part_logement_pct,
              taux_couples_hors_logement = taux_couples - logement)
poids_pcs <- fp %>% filter(age >= 25) %>% count(annee, dipl, wt = n) %>% group_by(annee) %>%
  mutate(pct = 100 * n / sum(n)) %>% select(-n) %>% pivot_wider(names_from = annee, values_from = pct, names_prefix = "p")
couple_pcs <- fp %>% filter(age >= 25) %>% group_by(annee, dipl) %>% summarise(c = 100 * sum(n[couple]) / sum(n), .groups = "drop") %>%
  pivot_wider(names_from = annee, values_from = c, names_prefix = "c")
par_pcs <- par_pcs %>% left_join(poids_pcs, by = c("groupe" = "dipl")) %>% left_join(couple_pcs, by = c("groupe" = "dipl")) %>%
  rename(part_femmes_2014_pct = p2014, part_femmes_2023_pct = p2023, en_couple_2014_pct = c2014, en_couple_2023_pct = c2023)
cat("\nPar groupe socioprofessionnel (25-49 ans ; parts en % de la baisse du groupe) :\n")
print(as.data.frame(par_pcs %>% select(groupe, icf_2014, icf_2023, baisse_pct, part_vie_en_couple_pct, part_logement_pct,
                                       part_taux_couples_hors_logement_pct, part_hors_couple_pct,
                                       part_femmes_2014_pct, part_femmes_2023_pct, en_couple_2014_pct, en_couple_2023_pct) %>%
                      mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)
cat("\nEn enfants par femme (somme des taux de 25 à 49 ans du groupe) :\n")
print(as.data.frame(par_pcs %>% select(groupe, variation, vie_en_couple, logement, taux_couples_hors_logement, hors_couple) %>%
                      mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
ecrire(bind_rows(tt %>% mutate(bloc = "Trois termes", .before = 1),
                 logement %>% mutate(bloc = "Logement", .before = 1),
                 synthese %>% mutate(bloc = "Synthese", .before = 1),
                 tens %>% select(tension, effet_pts, moy, part_du_recul_pct, part_baisse_pct) %>% mutate(bloc = "Tension", .before = 1),
                 par_diplome %>% mutate(bloc = "Par diplome", .before = 1),
                 par_pcs %>% mutate(bloc = "Par groupe socioprofessionnel", .before = 1)),
       "Output/decomposition_recensement.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  C11 · Graphique de la décomposition de référence
#  Script d'origine : R/69_graphique_decomposition_recensement.R
#  Période SRCV : sans objet
#  Rôle : Synthèse, figure 1.
#  Écrit dans Output/ : graph_parts_baisse_recensement.csv
# ════════════════════════════════════════════════════════════════════════════
section("C11", "Graphique de la décomposition de référence", {
# ============================================================================
#  69. Graphique de synthèse : part de la baisse des naissances par femme
#      2014-2023 (recensement, −15 %) associée à chaque facteur
# ----------------------------------------------------------------------------
#  La décomposition de référence (script 68) en une barre : vie en couple,
#  politique familiale (barème, ERFS), naissances hors couple et non expliqué
#  à droite de zéro ; le logement, négatif, à gauche. Remplace, comme figure 1
#  de la synthèse Word, la barre SRCV 2014-2025 du script 39.
#  Entrée : Output/decomposition_recensement.csv (script 68)
#  Sorties : Output/graph_parts_baisse_recensement.png (+ copie pour la synthèse Word)
# ============================================================================

library(ggplot2)

syn <- read_csv("Output/decomposition_recensement.csv", show_col_types = FALSE) %>% filter(bloc == "Synthese")
val <- function(f) syn$part_pct[trimws(syn$facteur) == f]
bornes <- function(f) unlist(syn[trimws(syn$facteur) == f, c("bas", "haut")])
pf <- bornes("Politique familiale (bareme)"); lo <- bornes("Logement (statut x surface x place)")
acc <- val("Offre d'accueil")
num <- function(x) gsub("-", "−", round(x))
parts <- tibble(
  facteur = c("Recul de la vie en couple", "Logement", "Politique familiale (barème)",
              "Naissances hors couple", "Non expliqué"),
  part = c(val("Recul de la vie en couple"), val("Logement (statut x surface x place)"),
           val("Politique familiale (bareme)"), val("Naissances hors couple"), val("Non explique")),
  fourchette = c(sprintf("dont tension : %s à %s %%", gsub("\\.", ",", round(bornes("dont tension immobiliere")[1], 1)),
                         gsub("\\.", ",", round(bornes("dont tension immobiliere")[2], 1))),
                 sprintf("%s à %s %%", num(lo[1]), num(lo[2])),
                 sprintf("%s à %s %%", num(pf[1]), num(pf[2])), "", ""))
print(parts)
stopifnot(abs(sum(parts$part) + acc - 100) < 0.5)
write_csv(parts, "Output/graph_parts_baisse_recensement.csv")

COULEURS <- c("Recul de la vie en couple" = "#2a78d6", "Logement" = "#eb6834",
              "Politique familiale (barème)" = "#8dd7bc", "Naissances hors couple" = "#9a9890",
              "Non expliqué" = "#d9d9d6")
ENCRE <- c("Recul de la vie en couple" = "#ffffff", "Logement" = "#0b0b0b", "Politique familiale (barème)" = "#0b0b0b",
           "Naissances hors couple" = "#ffffff", "Non expliqué" = "#0b0b0b")
# Positifs empilés depuis zéro vers la droite, dans l'ordre ; le logement, négatif, à gauche
pos <- parts %>% filter(part > 0) %>% mutate(fin = cumsum(part), debut = fin - part)
neg <- parts %>% filter(part <= 0) %>% mutate(debut = part, fin = 0)
p <- bind_rows(pos, neg) %>%
  mutate(milieu = (debut + fin) / 2, dedans = abs(part) >= 9, encre = ENCRE[facteur],
         etiquette = paste0(num(part), " %"), facteur = factor(facteur, names(COULEURS)))

g <- ggplot(p) +
  geom_rect(aes(xmin = debut, xmax = fin, ymin = 0.72, ymax = 1.28, fill = facteur), colour = "white", linewidth = 0.8) +
  annotate("segment", x = 0, xend = 0, y = 0.66, yend = 1.34, colour = "#52514e", linewidth = 0.4) +
  geom_text(data = filter(p, dedans), aes(x = milieu, y = 1, label = etiquette, colour = I(encre)),
            size = 5.2, fontface = "bold") +
  geom_text(data = filter(p, !dedans, part > 0), aes(x = milieu, y = 1.45, label = etiquette), size = 4.2, colour = "#0b0b0b") +
  # Logement, négatif : étiquette et fourchette à gauche de la barre
  geom_text(data = filter(p, part < 0), aes(x = debut - 1, y = 1.1, label = etiquette), hjust = 1, size = 4.2, colour = "#0b0b0b") +
  geom_text(data = filter(p, part < 0), aes(x = debut - 1, y = 0.9, label = fourchette), hjust = 1, size = 3.4, colour = "#52514e") +
  geom_text(data = filter(p, fourchette != "", part > 0), aes(x = milieu, y = 0.56, label = fourchette),
            size = 3.4, colour = "#52514e") +
  scale_fill_manual(values = COULEURS, breaks = names(COULEURS), name = NULL) +
  scale_x_continuous(breaks = seq(0, 100, 20), labels = function(x) paste0(x, " %"),
                     limits = c(-24, 106), expand = expansion(mult = c(0, 0.01))) +
  scale_y_continuous(limits = c(0.45, 1.55)) +
  labs(x = NULL, y = NULL,
       caption = paste0("Recensement : 1,77 enfant par femme en 2014, 1,50 en 2023 (−15 %). Offre d'accueil ≈ 0 ; âge des couples neutre.\n",
                        "Politique familiale : effet estimé dans l'ERFS 2014-2023 ; 20 % avec l'effet estimé sur 2005-2023.")) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_minimal(base_size = 12) +
  theme(axis.text.y = element_blank(), panel.grid = element_blank(),
        axis.text.x = element_text(colour = "#52514e"),
        legend.position = "bottom", legend.text = element_text(size = 10.5),
        plot.caption = element_text(colour = "#52514e", size = 9.5, hjust = 0),
        plot.margin = margin(4, 16, 4, 16))

for (f in c("Output/graph_parts_baisse_recensement.png", "pdf/synthese/graph_parts_baisse_recensement.png"))
  ggsave(f, g, width = 8, height = 3.4, dpi = 250, bg = "white")
cat("Exporte : Output/graph_parts_baisse_recensement.{csv,png}\n")
})

bilan_final()
