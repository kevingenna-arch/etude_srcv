# ============================================================================
#  ÉTUDE 2 — POLITIQUES FAMILIALES ET NATALITÉ : le fichier compact
# ----------------------------------------------------------------------------
#  Reproduit la note « Politique familiale et fécondité dans l'ERFS 2005-2023 »
#  et les parties politique familiale du bilan (page, diaporama, synthèse :
#  section 3.7) : gain d'un enfant simulé par OpenFisca dans SRCV et dans
#  l'ERFS, effet du barème, plafonds de la PAJE, prestations ou quotient
#  familial, emploi des femmes, congé parental, gain complet, offre d'accueil.
#
#  Fichier ENGENDRÉ par R compact/assembler_compacts.py à partir des scripts
#  de R/ (une section par script, code repris tel quel) : à régénérer après
#  toute modification d'un script plutôt qu'à corriger à la main.
#
#  À LANCER DEPUIS LA RACINE DU PROJET, après le fichier 1 :
#     Rscript "R compact/2_politique_familiale.R"
#
#  Dépendances : socle R/00_*.R ; données Data/ (SRCV, ERFS, recensements,
#  Cnaf) ; extractions du recensement du fichier 1 (L21). Les simulations
#  OpenFisca restent dans les scripts Python de R/ (38, 50, 57, 59, 60, 64),
#  appelés seulement quand leur cache manque dans Output/ (environnement
#  Python : C:/Users/kgenn/of). Les analyses des premières notes (scripts 03
#  à 05 et 08) restent dans R/ et dans ancien/D_politique_familiale.R.
# ============================================================================

# ── Sommaire ───────────────────────────────────────────────────────────────
#  P01  Politique familiale dans SRCV : gain d'un enfant et décomposition  (R/38_politique_familiale.R)  [période SRCV]
#  P02  Graphique : recul du gain d'un enfant par quartile  (R/40_graphique_pf_quartiles.R)
#  P03  Affiner l'estimation de l'effet du barème  (R/50_politique_familiale_precision.R)  [période 2006]
#  P04  Le retour à l'emploi des mères (SRCV)  (R/25_retour_emploi_meres.R)
#  P05  ERFS : extraction des couples féconds, 2005-2023  (R/56_erfs_extraction.R)
#  P06  ERFS : politique familiale et naissances  (R/57_erfs_politique_familiale.R)
#  P07  ERFS : graphique de l'étude d'événement  (R/58_graphique_erfs_evenement.R)
#  P08  ERFS : autour des plafonds de la PAJE  (R/59_erfs_plafonds_paje.R)
#  P09  ERFS : prestations ou quotient familial  (R/60_erfs_qf_prestations.R)
#  P10  ERFS : emploi des conjoints et naissance de l'année suivante  (R/61_erfs_emploi_couple.R)
#  P11  ERFS : la réforme du congé parental de 2015  (R/62_erfs_prepare_2015.R)
#  P12  ERFS : trois vérifications de l'effet du barème  (R/63_erfs_bareme_verifications.R)
#  P13  ERFS : gain complet (RSA, prime d'activité, aides au logement)  (R/64_erfs_gain_complet.R)
#  P14  Offre d'accueil du jeune enfant et naissances (recensement)  (R/65_accueil_jeune_enfant.R)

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
#  Script 38, §0-§1 : couples SRCV, âge des enfants, simulation OpenFisca (cache).
#  Utilisé par P01 (script 38) et P03 (script 50).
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
#  Script 38, gain moyen par vague et par rang (fin du §1). Utilisé par P01.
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
#  Bloc partagé bloc_57_preparation
#  Script 57_erfs_preparation : couples de l'ERFS, contrôles, gain d'un enfant
#  simulé par OpenFisca (cache). Utilisé par P06, P09 à P13.
# ════════════════════════════════════════════════════════════════════════════
bloc_57_preparation <- bloc({
# ============================================================================
#  ERFS — 57. Préparation : couples, gain d'un enfant simulé par OpenFisca
# ----------------------------------------------------------------------------
#  §0 et §1 du script 57, partagés avec le script 60 : couples de l'ERFS
#  2005-2023 (script 56), variables de contrôle, simulation OpenFisca du gain
#  d'un enfant sous le barème de l'année et sous les barèmes fixes (cache
#  Output/gain_enfant_erfs.csv). Crée `df` (un couple par ligne, gains en
#  € de 2023), `sim` (toutes les simulations), `ligne()` et `simuler()`, et
#  la spécification commune des modèles de gain (FE, FE_COMMUNS).
# ============================================================================

suppressPackageStartupMessages(library(fixest))
#  Un seul fil : avec les effets fixes croisés, le calcul parallèle de fixest
#  (compilé pour R 4.5.2) faisait planter R 4.5.1 (« recursive gc invocation »).
setFixest_nthreads(1); setFixest_notes(FALSE)
IPC <- charger_ipc()

PYTHON          <- "C:/Users/kgenn/of/Scripts/python.exe"
PROCESSUS       <- 10
BAREME_REF      <- 2014
BAREMES_REFORME <- c(2013, 2016, 2017, 2019)
EUROS           <- 2023     # euros constants de 2023
pond <- function(x, w) weighted.mean(x, w, na.rm = TRUE)

# ── §0 Données ─────────────────────────────────────────────────────────────
df <- as_tibble(readRDS(file.path(DIR_ERFS, "_extrait", "couples_ERFS.rds"))) %>%
  mutate(cle      = paste(annee, ident, sep = "_"),
         conj_sim = if_else(conj == "inconnu", "marie", conj),
         rev1     = round(pmax(rev_femme, rev_homme)), rev2 = round(pmin(rev_femme, rev_homme)),
         nv_reel  = pmin(pmax(deflater(nv_hp, annee, IPC, base = EUROS), 0), 150000),
         nv_10k   = nv_reel / 1e4,
         rang3    = factor(case_when(nb_enf_avant == 0 ~ "1er enfant", nb_enf_avant == 1 ~ "2e enfant",
                                     TRUE ~ "3e enfant ou plus")),
         nb_enf   = factor(pmin(nb_enf_avant, 4)),
         benjamin_cl = factor(case_when(is.na(benjamin) ~ "Aucun", benjamin < 3 ~ "0-2 ans",
                                        benjamin < 6 ~ "3-5 ans", TRUE ~ "6 ans ou plus")),
         age_f    = factor(age_femme),
         age_h_cl = cut(coalesce(age_homme, age_femme), c(-Inf, 24, 29, 34, 39, 44, 49, 54, Inf)),
         across(c(conj, cs_femme, cs_homme), ~ factor(coalesce(.x, "NR"))),
         across(c(prest_pe, prest_autres, irpp), ~ deflater(.x, annee, IPC, base = EUROS), .names = "{.col}_reel")) %>%
  group_by(annee) %>%
  mutate(q_nv = cut(nv_reel, c(-Inf, wquantile(nv_reel, poids, c(.25, .5, .75)), Inf),
                    labels = c("Q1", "Q2", "Q3", "Q4")),
         d_nv = factor(findInterval(nv_reel, wquantile(nv_reel, poids, seq(0.1, 0.9, 0.1))))) %>%
  ungroup() %>%
  mutate(age_cl  = cut(age_femme, c(-Inf, 24, 29, 34, 39, Inf)),
         groupe  = paste(d_nv, nb_enf),                         # grappes : décile x nombre d'enfants (50)
         rev_men = nv_reel * pmax(uc_avant, 1))                 # revenu disponible hors prestations, € de 2023 par an
cat("Champ :", nrow(df), "couples |", sum(df$naiss01), "naissances |", n_distinct(df$annee), "millésimes\n")

# ── Spécification des modèles de gain (scripts 57, 60, 63, 64) ─────────────
#  FE_COMMUNS : effets d'année communs à tous les couples (référence jusqu'au
#  12/11/2026). Ils supposent que, hors barème, la natalité évolue de la même
#  façon à tout âge, revenu et rang. Ce n'est pas le cas : de 2012-2014 à
#  2021-2023, les naissances reculent de 22 à 25 % avant 30 ans et progressent
#  de 16 à 18 % après 35 ans (report), quand les plus âgés perdent le plus au
#  barème ; l'effet estimé s'en trouve tiré vers zéro. FE (référence) donne
#  ses effets d'année à chaque cellule décile de niveau de vie x nombre
#  d'enfants x âge de la femme en 5 classes (4 750 cellules) : le report
#  diffère selon le rang, et une tendance d'âge commune aux rangs gonflait
#  l'effet (0,23 contre 0,16 point pour 1 000 €). Le placebo ne départage pas
#  ces spécifications : toutes le passent avec un test fiable (script 57,
#  bloc « Effets temporels »).
FE_COMMUNS <- "annee + age_f + age_h_cl + nb_enf + benjamin_cl + dipl_femme + dipl_homme + act_homme + conj + statut + tuu + region"
FE         <- paste(FE_COMMUNS, "+ annee^d_nv^nb_enf^age_cl")
#  Gain relatif : en % du revenu du ménage hors prestations, plancher au 5e
#  centile (les revenus quasi nuls donneraient des parts démesurées).
PLANCHER_REVENU <- wquantile(df$rev_men, df$poids, 0.05)

# ── §1 Simulation OpenFisca (seules les situations manquantes sont simulées)
#  Clés : `cle` = barème de l'année ; `cle_bAAAA` = barème AAAA, revenus
#  ramenés en euros de AAAA.
ligne <- function(d, b = NULL) d %>%
  transmute(cle = if (is.null(b)) cle else paste0(cle, "_b", b), legis = b %||% annee,
            rev1 = if (is.null(b)) rev1 else round(deflater(rev1, annee, IPC, base = b)),
            rev2 = if (is.null(b)) rev2 else round(deflater(rev2, annee, IPC, base = b)),
            conj = conj_sim, ages)
simuler <- function(entree, f_out, script = "R/57_gain_enfant_erfs.py") {
  deja <- if (file.exists(f_out)) read_csv(f_out, show_col_types = FALSE) else NULL
  manque <- if (is.null(deja)) entree else anti_join(entree, deja, by = c("cle", "legis"))
  if (nrow(manque)) {
    cat("Simulation OpenFisca :", nrow(manque), "situations\n")
    f_in <- "Output/gain_erfs_entree.csv"; f_tmp <- "Output/gain_erfs_lot.csv"
    write_csv(manque, f_in)
    code <- system2(PYTHON, c("-X", "utf8", script, f_in, f_tmp, PROCESSUS))
    # Les lots terminés sont gardés même en cas d'échec : le passage suivant reprend.
    if (file.exists(f_tmp)) {
      deja <- bind_rows(deja, read_csv(f_tmp, show_col_types = FALSE)) %>% distinct(cle, legis, .keep_all = TRUE)
      write_csv(deja, f_out); file.remove(f_tmp)
    }
    if (code != 0) stop("Simulation OpenFisca en échec (code ", code, ")")
    file.remove(f_in)
  }
  deja %>% semi_join(entree, by = c("cle", "legis"))
}
entree <- bind_rows(ligne(df), map_dfr(c(BAREME_REF, BAREMES_REFORME), ~ ligne(df, .x)))
COMPOSANTES <- c("af", "cf", "paje_base", "paje_naissance", "ir")
sim <- simuler(entree, "Output/gain_enfant_erfs.csv") %>%
  mutate(across(c(all_of(COMPOSANTES), paste0(COMPOSANTES, "_sans"), gain),
                ~ deflater(.x, legis, IPC, base = EUROS)),
         base = sub("_b[0-9]{4}$", "", cle),
         variante = if_else(grepl("_b[0-9]{4}$", cle), sub("^.*_(b[0-9]{4})$", "\\1", cle), "propre"))
propre <- sim %>% filter(variante == "propre") %>%
  select(cle = base, all_of(COMPOSANTES), ends_with("_sans"), gain)
baremes <- sim %>% filter(variante != "propre") %>% select(cle = base, variante, gain) %>%
  pivot_wider(names_from = variante, values_from = gain)
df <- df %>% left_join(propre, by = "cle") %>% left_join(baremes, by = "cle") %>%
  mutate(gain_1k     = gain / 1000,
         gain_ref_1k = .data[[paste0("b", BAREME_REF)]] / 1000,
         expo_1k     = (b2019 - b2013) / 1000,
         expo1415_1k = (b2016 - b2013) / 1000,
         expo18_1k   = (b2019 - b2017) / 1000,
         rev_d        = pmax(rev_men, PLANCHER_REVENU),
         gain_rel     = 100 * 1000 * gain_1k / rev_d,          # gain en % du revenu
         gain_rel_ref = 100 * 1000 * gain_ref_1k / rev_d,
         expo_rel     = 100 * 1000 * expo_1k / rev_d)
stopifnot(!anyNA(df$gain_1k), !anyNA(df$gain_ref_1k), !anyNA(df$expo_1k), !anyNA(df$gain_rel))
})

# ════════════════════════════════════════════════════════════════════════════
#  Bloc partagé bloc_61_panel
#  Script 61_erfs_panel : couples suivis de N à N+1. Utilisé par P10 et P12.
# ════════════════════════════════════════════════════════════════════════════
bloc_61_panel <- bloc({
# ============================================================================
#  ERFS — 61. Panel d'un an : couples suivis de N à N+1
# ----------------------------------------------------------------------------
#  Partagé par les scripts 61 et 63 ; suppose `df` (R/57_erfs_preparation.R).
#  L'enquête Emploi interroge chaque logement six trimestres de suite : les
#  ménages en 1re ou 2e interrogation au 4e trimestre de N le sont encore au
#  4e trimestre de N+1, en 5e ou 6e. Les identifiants changent d'un millésime
#  à l'autre : les couples sont appariés sur la région et les années et mois
#  de naissance des deux conjoints, et le rang d'interrogation doit avancer de
#  quatre.
#  Crée `appariement` (bilan par année) et `panel` : une ligne par couple
#  suivi, avec les variables de N, et de N+1 la clé (`cle_b`), la composition
#  avant la naissance (`nb_enf_b`, `benjamin_b`, `ages_b`) et la naissance :
#  `naiss` (enfant né après la semaine de référence de N) et `naiss_concue`
#  (né au moins neuf mois après, donc conçu après l'enquête de N).
# ============================================================================

CLE <- c("reg_code", "naia_femme", "naim_femme", "naia_homme", "naim_homme")

uniques <- function(d) d %>% filter(if_all(all_of(CLE), ~ !is.na(.x))) %>%
  group_by(across(all_of(CLE))) %>% filter(n() == 1) %>% ungroup()
annees <- sort(unique(df$annee))
appariement <- map_dfr(head(annees, -1), function(a) {
  A <- uniques(filter(df, annee == a, rga %in% c("1", "2")))
  B <- uniques(filter(df, annee == a + 1, rga %in% c("5", "6"))) %>%
    transmute(across(all_of(CLE)), cle_b = cle, rga_b = rga, naiss01_b = naiss01, naiss_am_b = naiss_am,
              nb_enf_b = nb_enf_avant, benjamin_b = benjamin, ages_b = ages)
  m <- inner_join(A, B, by = CLE)
  tibble(annee = a, attendus = nrow(A), apparies = nrow(m),
         rga_coherent = sum(as.integer(m$rga_b) == as.integer(m$rga) + 4),
         donnees = list(filter(m, as.integer(rga_b) == as.integer(rga) + 4)))
})
cat("\nAppariement de N à N+1 (couples en 1re ou 2e interrogation en N) :\n")
print(as.data.frame(appariement %>% select(-donnees) %>% mutate(taux_pct = round(100 * rga_coherent / attendus, 1))),
      row.names = FALSE)

panel <- bind_rows(appariement$donnees) %>%
  mutate(naiss = as.integer(naiss01_b == 1 & !is.na(naiss_am_b) & naiss_am_b > datref),
         naiss_concue = as.integer(naiss == 1 & naiss_am_b >= datref + 9))
})

# ════════════════════════════════════════════════════════════════════════════
#  Bloc partagé bloc_60_qf_prestations
#  Script 60 en entier (prestations ou quotient familial). Utilisé par P09
#  et, comme dans le script d'origine, par P12 (script 63).
# ════════════════════════════════════════════════════════════════════════════
bloc_60_qf_prestations <- bloc({
# ============================================================================
#  ERFS — 60. Prestations familiales ou quotient familial : lequel compte ?
# ----------------------------------------------------------------------------
#  Question : reverser l'avantage fiscal du quotient familial (QF) en
#  prestations familiales augmenterait-il la natalité ? Trois étapes.
#  1. Valeur d'un enfant sur toute son enfance (0 à 19 ans), en deux parts :
#     prestations (allocations familiales, complément familial, allocation de
#     base et prime de la PAJE) et QF. Simulée par OpenFisca, revenus réels et
#     législation de l'année figés (et barème fixe de 2014), actualisée à 2 % :
#     âge 0 (script 57), âges 1-2 (âge 0 sans la prime), âges 3-19 (grille de
#     quatre âges). Modèle du script 57 avec deux termes : naissance ~
#     prestations + QF + leurs valeurs au barème de 2014 + contrôles | effets
#     fixes de la référence (année x décile x enfants x âge) ; variantes avec
#     effets d'année communs, année x décile, année x décile x enfants.
#     Erreurs-types : la plus grande de la robuste et de la groupée.
#  2. Plafonnement du QF de 2012-2013 (avantage par demi-part de 2 336 € sur
#     les revenus de 2011, 2 000 € en 2012, 1 500 € en 2013) : exposition =
#     QF de l'enfance au barème de 2014 moins au même barème avec le plafond
#     de 2011 (en euros de 2014), pour ne garder que le plafonnement (et pas
#     le gel du barème ni la décote) ; étude d'événement (référence 2011) et
#     double différence.
#  3. Réforme simulée à budget constant, couples de 2023 : avantage du QF par
#     demi-part abaissé à 1 000 € ou annulé, recette reversée en allocation
#     forfaitaire par enfant de moins de 20 ans ; naissances prédites avec les
#     effets estimés à l'étape 1.
#  ⚠️ Revenus et législation figés sur 20 ans ; allocation de rentrée scolaire
#     et modes de garde exclus ; budget équilibré sur les seuls couples du
#     champ (femme de 15 à 49 ans) ; effet revenu des transferts sur les
#     enfants déjà nés non compté. Plafond nul : l'enfant ne réduit plus
#     l'impôt par le quotient, mais les seuils de décote et de réduction
#     d'impôt qui dépendent du nombre de parts restent.
#  Entrées : R/57_erfs_preparation.R (couples, cache du script 57),
#            R/60_gain_vie_enfant.py (OpenFisca, local)
#  Sorties : Output/gain_vie_enfant_erfs.csv (simulations, cache),
#            Output/erfs_qf_prestations.csv
# ============================================================================

bloc_57_preparation()   # df, sim, ligne(), simuler()

F_VIE    <- "Output/gain_vie_enfant_erfs.csv"
GRILLE   <- tibble(k = c(4, 9, 14, 18), debut = c(3, 7, 12, 17), fin = c(6, 11, 16, 19))
TAUX     <- 0.02
PLAFONDS <- c("Avantage du QF plafonne a 1 000 EUR" = "1000", "Avantage du QF des enfants supprime" = "0")
CTRL     <- "nv_10k + I(nv_10k^2)"   # comme au script 57 ; FE et FE_COMMUNS : R/57_erfs_preparation.R
SPECS    <- c("Reference" = FE, "Effets d'annee communs" = FE_COMMUNS,
              "Annee x decile" = paste(FE_COMMUNS, "+ annee^d_nv"),
              "Annee x decile x nombre d'enfants" = paste(FE_COMMUNS, "+ annee^d_nv^nb_enf"))
variante_de <- function(cle) if_else(grepl("_b[0-9]{4}$", cle), sub("^.*_(b[0-9]{4})$", "\\1", cle), "propre")
#  Erreur-type d'une combinaison a'b : la plus grande de la robuste et de la groupée (décile x enfants)
se_comb <- function(m, a, termes) {
  a <- matrix(a, ncol = 1)
  max(sqrt(drop(t(a) %*% vcov(m)[termes, termes] %*% a)),
      sqrt(drop(t(a) %*% vcov(m, vcov = ~groupe)[termes, termes] %*% a)))
}

# ── §0 Simulations ─────────────────────────────────────────────────────────
#  60_gain_vie_enfant.py : âges de la grille aux barèmes de l'année et de
#  2014 ; barème de 2014 avec le plafond du QF de 2011, âge 0 compris ;
#  couples de 2023 sous les deux réformes, âge 0 compris.
PLAFOND_2011 <- as.character(round(deflater(2336, 2011, IPC, base = 2014)))
lire_vie <- function(f) read_csv(f, show_col_types = FALSE,
                                 col_types = cols(cle = "c", plafond = "c", .default = "d"))
simuler_vie <- function(entree) {
  cles <- c("cle", "legis", "k", "plafond")
  deja <- if (file.exists(F_VIE)) lire_vie(F_VIE) else NULL
  manque <- if (is.null(deja)) entree else anti_join(entree, deja, by = cles)
  if (nrow(manque)) {
    cat("Simulation OpenFisca sur l'enfance :", nrow(manque), "situations\n")
    f_in <- "Output/gain_vie_entree.csv"; f_tmp <- "Output/gain_vie_lot.csv"
    write_csv(manque, f_in, na = "")
    code <- system2(PYTHON, c("-X", "utf8", "R/60_gain_vie_enfant.py", f_in, f_tmp, PROCESSUS))
    # Les lots terminés sont gardés même en cas d'échec : le passage suivant reprend.
    if (file.exists(f_tmp)) {
      deja <- bind_rows(deja, lire_vie(f_tmp)) %>% distinct(across(all_of(cles)), .keep_all = TRUE)
      write_csv(deja, F_VIE, na = ""); file.remove(f_tmp)
    }
    if (code != 0) stop("Simulation OpenFisca en échec (code ", code, ")")
    file.remove(f_in)
  }
  deja %>% semi_join(entree, by = cles)
}
grille <- function(lignes, ks, plafond = NA_character_)
  tidyr::expand_grid(lignes, k = ks) %>% mutate(plafond = plafond)
d23 <- filter(df, annee == 2023)
entree <- bind_rows(
  grille(bind_rows(ligne(df), ligne(df, 2014)), GRILLE$k),
  grille(ligne(df, 2014), c(0, GRILLE$k), PLAFOND_2011),
  map_dfr(PLAFONDS, ~ grille(ligne(d23), c(0, GRILLE$k), .x)))
vie <- simuler_vie(entree) %>%
  mutate(across(c(af, cf, paje_base, paje_naissance, ir, ir_sans), ~ deflater(.x, legis, IPC, base = EUROS)),
         base = sub("_b[0-9]{4}$", "", cle),
         variante = if_else(coalesce(plafond, "") == PLAFOND_2011, "plafond2011", variante_de(cle)))

# ── §1 Valeur d'un enfant sur l'enfance ────────────────────────────────────
#  Âge 0 complet ; âges 1-2 = âge 0 sans la prime ; âges 3-19 = valeur de la
#  grille sur sa tranche. k€ de 2023, actualisés au taux r.
valeur_vie <- function(age0, ages, r = TAUX) {
  act <- function(j) (1 + r)^(-j)
  poids_g <- GRILLE %>% mutate(D = map2_dbl(debut, fin, ~ sum(act(.x:.y)))) %>% select(k, D)
  g <- ages %>% inner_join(poids_g, by = "k") %>% group_by(base, variante) %>%
    summarise(pf_g = sum((af + cf) * D), qf_g = sum(ir * D), n_g = n(), .groups = "drop")
  v <- age0 %>% inner_join(g, by = c("base", "variante")) %>%
    transmute(base, variante,
              pf = (af + cf + paje_base + paje_naissance + (af + cf + paje_base) * (act(1) + act(2)) + pf_g) / 1000,
              qf = (ir * (1 + act(1) + act(2)) + qf_g) / 1000, n_g)
  stopifnot(all(v$n_g == nrow(GRILLE)))
  select(v, -n_g)
}
age0 <- bind_rows(sim %>% filter(variante %in% c("propre", "b2014")),
                  vie %>% filter(variante == "plafond2011", k == 0)) %>%
  select(base, variante, af, cf, paje_base, paje_naissance, ir)
ages_loi <- vie %>% filter(is.na(plafond) | variante == "plafond2011", k > 0) %>% select(base, variante, k, af, cf, ir)
v_loi <- valeur_vie(age0, ages_loi) %>%
  pivot_wider(names_from = variante, values_from = c(pf, qf))
d <- df %>% left_join(v_loi, by = c("cle" = "base")) %>%
  rename(pf_vie = pf_propre, qf_vie = qf_propre, pf_vie_ref = pf_b2014, qf_vie_ref = qf_b2014) %>%
  mutate(vie = pf_vie + qf_vie, vie_ref = pf_vie_ref + qf_vie_ref)
stopifnot(!anyNA(select(d, pf_vie, qf_vie, pf_vie_ref, qf_vie_ref, qf_plafond2011)))

valeurs <- bind_rows(
  d %>% group_by(groupe = as.character(annee)) %>%
    summarise(prestations_keur = pond(pf_vie, poids), qf_keur = pond(qf_vie, poids), .groups = "drop"),
  d %>% filter(annee == 2023) %>% group_by(groupe = paste("2023", q_nv)) %>%
    summarise(prestations_keur = pond(pf_vie, poids), qf_keur = pond(qf_vie, poids), .groups = "drop")) %>%
  mutate(part_qf_pct = 100 * qf_keur / (prestations_keur + qf_keur))
cat("\nValeur d'un enfant sur l'enfance (k€ de 2023, actualisée à 2 %) :\n")
print(as.data.frame(valeurs %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §2 Effets séparés des prestations et du QF ─────────────────────────────
estimer <- function(dd, fe, vars = c("pf_vie", "qf_vie")) {
  refs <- paste0(vars, "_ref")
  feols(as.formula(paste0("naiss01 ~ ", paste(c(vars, refs), collapse = " + "), " + ", CTRL, " | ", fe)),
        data = dd, weights = ~poids, vcov = "hetero")
}
resumer <- function(m, m_tot, dd) {
  t2 <- c("pf_vie", "qf_vie")
  dlt <- coef(m)[["pf_vie"]] - coef(m)[["qf_vie"]]; s <- se_comb(m, c(1, -1), t2)
  tibble(prestations_pts = 100 * coef(m)[["pf_vie"]], se_prestations = 100 * se_comb(m, c(1, 0), t2),
         qf_pts = 100 * coef(m)[["qf_vie"]], se_qf = 100 * se_comb(m, c(0, 1), t2),
         ecart_pts = 100 * dlt, se_ecart = 100 * s, p_ecart = 2 * pnorm(-abs(dlt / s)),
         commun_pts = 100 * coef(m_tot)[["vie"]], se_commun = 100 * se_comb(m_tot, 1, "vie"),
         n = nobs(m), naissances = sum(dd$naiss01), taux_pct = 100 * pond(dd$naiss01, dd$poids))
}
ECHANTILLONS <- list("2005-2023" = function(x) x, "2014-2023" = function(x) filter(x, annee >= 2014),
                     "Moitie modeste (Q1-Q2)" = function(x) filter(x, q_nv %in% c("Q1", "Q2")),
                     "Moitie aisee (Q3-Q4)" = function(x) filter(x, q_nv %in% c("Q3", "Q4")),
                     "Rang 2 et plus" = function(x) filter(x, rang3 != "1er enfant"))
MODELES <- list()
effets <- imap_dfr(SPECS, function(fe, spec) imap_dfr(ECHANTILLONS, function(f, ech) {
  dd <- f(d)
  m <- estimer(dd, fe); m_tot <- estimer(dd, fe, "vie")
  MODELES[[paste(spec, ech, sep = " | ")]] <<- list(m = m, m_tot = m_tot)
  resumer(m, m_tot, dd) %>% mutate(specification = spec, echantillon = ech, .before = 1)
}))
cat("\nEffet de 1 000 € de valeur sur l'enfance (points de probabilité de naissance) :\n")
print(as.data.frame(effets %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §3 Le plafonnement du QF de 2012-2013 ──────────────────────────────────
#  Exposition (k€ de l'enfance) = QF au barème de 2014 - QF au même barème
#  avec le plafond de 2011 : négative pour les seuls couples dont l'avantage
#  par enfant dépassait le nouveau plafond. Exposition aux réformes des
#  prestations (âge 0, barème 2019 - barème 2013) en contrôle.
pf_age0 <- sim %>% filter(variante %in% c("b2013", "b2019")) %>%
  transmute(cle = base, variante = paste0("pf0_", variante), pf = (af + cf + paje_base + paje_naissance) / 1000) %>%
  pivot_wider(names_from = variante, values_from = pf)
d <- d %>% left_join(pf_age0, by = "cle") %>%
  mutate(expo_qf = qf_vie_ref - qf_plafond2011, expo_pf = pf0_b2019 - pf0_b2013,
         touche = expo_qf < -0.5, apres = annee >= 2013)
exposition <- d %>% filter(annee %in% 2011:2014) %>% group_by(groupe = as.character(q_nv)) %>%
  summarise(part_touches_pct = 100 * pond(touche, poids), perte_moyenne_keur = -pond(expo_qf, poids),
            perte_touches_keur = -pond(if_else(touche, expo_qf, NA_real_), poids), .groups = "drop")
cat("\nExposition au plafonnement (couples de 2011-2014, k€ de valeur sur l'enfance) :\n")
print(as.data.frame(exposition %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

plafonnement <- imap_dfr(SPECS[1:2], function(fe, spec) {
  dd <- filter(d, annee != 2012)
  base_f <- paste0("expo_qf + expo_pf + i(annee, expo_pf, ref = 2011) + pf_vie_ref + qf_vie_ref + ", CTRL, " | ", fe)
  #  Tests joints en erreurs robustes (groupées : matrice non définie positive avec 50 grappes)
  ev <- feols(as.formula(paste0("naiss01 ~ i(annee, expo_qf, ref = 2011) + ", base_f)),
              data = d, weights = ~poids, vcov = "hetero")
  dd_m <- feols(as.formula(paste0("naiss01 ~ expo_qf:apres + ", base_f)), data = dd, weights = ~poids, vcov = ~groupe)
  ct <- as.data.frame(coeftable(ev)); ct$terme <- rownames(ct)
  annees <- ct %>% filter(grepl("^annee::[0-9]+:expo_qf$", terme)) %>%
    transmute(annee = as.integer(sub("annee::([0-9]+):.*", "\\1", terme)),
              coef_pts = 100 * Estimate, se = 100 * `Std. Error`)
  test <- function(ans) wald(ev, keep = paste0("^annee::(", paste(ans, collapse = "|"), "):expo_qf$"), print = FALSE)$p
  dd_t <- as.data.frame(coeftable(dd_m))["expo_qf:apresTRUE", ]
  bind_rows(annees %>% mutate(mesure = "Annee"),
            tibble(mesure = c("p joint 2005-2010", "p joint 2013-2023"), coef_pts = c(test(2005:2010), test(2013:2023))),
            tibble(mesure = "Double difference (apres 2013, sans 2012)", coef_pts = 100 * dd_t$Estimate,
                   se = 100 * dd_t$`Std. Error`, p = dd_t$`Pr(>|t|)`)) %>%
    mutate(specification = spec, .before = 1)
})
cat("\nPlafonnement du QF : effet de 1 000 € de QF sur l'enfance (points), référence 2011 :\n")
print(as.data.frame(plafonnement %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §4 Réforme à budget constant, couples de 2023 ──────────────────────────
#  Recette = hausse de l'impôt des couples sans l'enfant à naître ; forfait
#  par enfant de moins de 20 ans = recette / nombre d'enfants (pondérés).
#  Pour un enfant de plus : prestations + forfait sur 20 ans actualisé,
#  QF sous la réforme. Naissances prédites avec les effets de l'étape 1.
loi23 <- sim %>% filter(variante == "propre", legis == 2023) %>% select(cle = base, ir_sans_loi = ir_sans)
n_enf <- d23 %>% transmute(cle, poids, q_nv, rang3, naiss01,
                           enfants = map_int(strsplit(coalesce(ages, ""), ";"), ~ sum(as.integer(.x) < 20, na.rm = TRUE)))
#  La référence (effets d'année par décile x enfants x âge) d'abord : avec des
#  effets d'année communs, l'effet négatif des prestations (signe non
#  crédible) tient à des tendances propres au revenu, à la taille de la
#  famille et à l'âge.
SPECS_PREDICTION <- c("Reference | 2005-2023", "Annee x decile x nombre d'enfants | 2005-2023",
                      "Effets d'annee communs | 2005-2023", "Reference | 2014-2023")
reforme <- imap_dfr(PLAFONDS, function(pl, nom) {
  vr <- vie %>% filter(plafond == pl)
  qf_r <- valeur_vie(vr %>% filter(k == 0) %>% select(base, variante, af, cf, paje_base, paje_naissance, ir),
                     vr %>% filter(k > 0) %>% select(base, variante, k, af, cf, ir)) %>%
    transmute(cle = base, qf_reforme = qf)
  x <- n_enf %>%
    left_join(vr %>% filter(k == 0) %>% transmute(cle = base, ir_sans_ref = ir_sans), by = "cle") %>%
    left_join(loi23, by = "cle") %>% left_join(qf_r, by = "cle") %>%
    left_join(select(d, cle, qf_vie), by = "cle") %>%
    mutate(hausse_impot = ir_sans_loi - ir_sans_ref)
  stopifnot(!anyNA(x$hausse_impot), !anyNA(x$qf_reforme))
  recette <- sum(x$poids * x$hausse_impot)
  forfait <- recette / sum(x$poids * x$enfants)                       # € par enfant et par an
  x <- x %>% mutate(d_pf = forfait * sum((1 + TAUX)^(-(0:19))) / 1000, d_qf = qf_reforme - qf_vie)
  map_dfr(SPECS_PREDICTION, function(sp) {
    mm <- MODELES[[sp]]; b <- coef(mm$m)[c("pf_vie", "qf_vie")]
    groupes <- list("Ensemble" = x, "Moitie modeste (Q1-Q2)" = filter(x, q_nv %in% c("Q1", "Q2")),
                    "Moitie aisee (Q3-Q4)" = filter(x, q_nv %in% c("Q3", "Q4")))
    imap_dfr(groupes, function(g, nom_g) {
      a <- c(pond(g$d_pf, g$poids), pond(g$d_qf, g$poids))
      dp <- sum(a * b); s <- se_comb(mm$m, a, names(b))
      tibble(scenario = nom, specification = sp, groupe = nom_g,
             recette_md_eur = recette / 1e9, forfait_eur_mois = forfait / 12,
             gain_prestations_keur = a[1], perte_qf_keur = -a[2],
             part_valeur_en_hausse_pct = 100 * pond(g$d_pf + g$d_qf > 0, g$poids),
             taux_pct = 100 * pond(g$naiss01, g$poids),
             effet_pts = 100 * dp, bas_pts = 100 * (dp - 1.96 * s), haut_pts = 100 * (dp + 1.96 * s),
             effet_naissances_pct = 100 * dp / pond(g$naiss01, g$poids),
             bas_naissances_pct = 100 * (dp - 1.96 * s) / pond(g$naiss01, g$poids),
             haut_naissances_pct = 100 * (dp + 1.96 * s) / pond(g$naiss01, g$poids),
             # Même effet par euro pour les deux instruments
             effet_commun_pts = 100 * coef(mm$m_tot)[["vie"]] * sum(a),
             se_commun_pts = 100 * se_comb(mm$m_tot, 1, "vie") * abs(sum(a)))
    })
  })
})
cat("\nRéforme à budget constant (couples de 2023) : effet sur la probabilité de naissance :\n")
print(as.data.frame(reforme %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
bind_rows(valeurs %>% mutate(bloc = "Valeur sur l'enfance"),
          effets %>% mutate(bloc = "Effets separes"),
          exposition %>% mutate(bloc = "Plafonnement, exposition"),
          plafonnement %>% mutate(bloc = "Plafonnement, effets"),
          reforme %>% mutate(bloc = "Reforme a budget constant")) %>%
  relocate(bloc) %>%
  write_csv("Output/erfs_qf_prestations.csv")
cat("Résultats écrits : Output/erfs_qf_prestations.csv\n")
})


# ────────────────────────────────────────────────────────────────────────────
#  SECTIONS
# ────────────────────────────────────────────────────────────────────────────

# ════════════════════════════════════════════════════════════════════════════
#  P01 · Politique familiale dans SRCV : gain d'un enfant et décomposition
#  Script d'origine : R/38_politique_familiale.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Synthèse (modèle, instruments, quartiles), diaporama ; décomposition SRCV du fichier 3.
#         OpenFisca (R/38_gain_enfant_openfisca.py) ne simule que les situations absentes du cache.
#  Écrit dans Output/ : politique_familiale_modele.csv, politique_familiale_decomposition.csv, politique_familiale_par_instrument.csv, politique_familiale_par_quartile.csv
# ════════════════════════════════════════════════════════════════════════════
section("P01", "Politique familiale dans SRCV : gain d'un enfant et décomposition", periode = "SRCV", {
bloc_38_donnees()      # §0-§1 (bloc partagé avec P03)
bloc_38_gain_moyen()   # fin du §1
# ── §2 Modèle : celui de 23, plus le gain et le gain à barème fixe ─────────
des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
F_BASE  <- naiss01 ~ gain_1k + gain_ref_1k + surface_10 + cout_m2_reel + nv_10k + I(nv_10k^2) +
  statut3 + age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee)
F_POOLE <- update(F_BASE, . ~ . + nb_enfants + taille_avant + benjamin_3)

champs <- list("Ensemble"       = list(d = df,                               f = F_POOLE),
               "1er enfant"     = list(d = filter(df, rang == "1er enfant"), f = F_BASE),
               "Rang 2 et plus" = list(d = filter(df, rang == "Rang 2+"),    f = F_POOLE))
modeles <- map(champs, ~ svyglm(elaguer(.x$f, droplevels(.x$d)), design = des(.x$d),
                                family = quasibinomial(link = "probit")))
# Variante sans le gain à barème fixe : montre l'effet de structure qu'il retire
sans_ref <- map(champs, ~ svyglm(elaguer(update(.x$f, . ~ . - gain_ref_1k), droplevels(.x$d)),
                                 design = des(.x$d), family = quasibinomial(link = "probit")))
effet <- function(ms, lib) imap_dfr(ms, function(m, ch) {
  a <- as_tibble(avg_slopes(m, variables = "gain_1k", wts = m$prior.weights))
  tibble(specification = lib, echantillon = ch, ame_pts = 100 * a$estimate,
         se = 100 * a$std.error, conf.low = 100 * a$conf.low, conf.high = 100 * a$conf.high,
         p.value = a$p.value)
})
ame <- bind_rows(effet(modeles, "Avec gain a bareme fixe (retenu)"),
                 effet(sans_ref, "Sans gain a bareme fixe"))
cat("\nEffet d'un gain de 1 000 € de 2025 par an sur la probabilité de naissance (points) :\n")
print(as.data.frame(ame %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)
ecrire(ame, "Output/politique_familiale_modele.csv")

# ── §3 Contrefactuel : barèmes de 2010 et de 2014 appliqués aux couples de 2025
#  Couples de 2025 complets sur les variables du modèle (ceux qu'il a retenus).
d25 <- df %>% filter(annee == "2025") %>%
  filter(if_all(all_of(setdiff(all.vars(F_POOLE), c("naiss01", "annee"))), ~ !is.na(.x)))
predire <- function(m, d) weighted.mean(as.numeric(predict(m, newdata = d, type = "response")),
                                        d$poids)
decompo <- map_dfr(BAREMES_CF, function(b) {
  g <- gains %>% filter(cle %in% paste0(d25$cle, "_bareme", b)) %>%
    transmute(cle = sub("_bareme[0-9]+$", "", cle), gain_cf = gain_reel)
  d_cf <- d25 %>% left_join(g, by = "cle") %>% mutate(gain_1k = gain_cf / 1000)
  icf_b <- get(paste0("ICF_", b))
  baisse <- (ICF_2025 - icf_b) / icf_b
  imap_dfr(modeles, function(m, lib) {
    garder <- function(d) if (lib == "Ensemble") d else
      filter(d, rang == if (lib == "1er enfant") "1er enfant" else "Rang 2+")
    o <- garder(d25); c1 <- garder(d_cf)
    p0 <- predire(m, o)
    rel <- predire(m, c1) / p0 - 1
    # Intervalle : écart de gain × bornes de l'effet marginal (approximation
    # linéaire, l'écart de gain étant le même pour tous les tirages)
    a <- ame %>% filter(specification == "Avec gain a bareme fixe (retenu)", echantillon == lib)
    dg <- weighted.mean(c1$gain_1k - o$gain_1k, o$poids)
    tibble(bareme = b, echantillon = lib,
           gain_2025 = weighted.mean(o$gain_1k * 1000, o$poids),
           gain_bareme = weighted.mean(c1$gain_1k * 1000, c1$poids),
           ecart_relatif_pct = 100 * rel,
           baisse_icf_pct = 100 * baisse,
           part_de_la_baisse_pct = 100 * rel / -baisse,
           part_ic_bas  = a$conf.low  / 100 * dg / p0 / -baisse * 100,
           part_ic_haut = a$conf.high / 100 * dg / p0 / -baisse * 100)
  })
}) %>% mutate(across(where(is.double), ~ round(.x, 2)))
cat("\nContrefactuel : couples de 2025 sous les barèmes de 2010 et 2014 (€ constants) :\n")
print(as.data.frame(decompo), row.names = FALSE)
ecrire(decompo, "Output/politique_familiale_decomposition.csv")

# ── §4 Par instrument : prestations monétaires ou avantage fiscal ──────────
#  On ne rend aux couples de 2025 que la composante de 2014 (ou de 2010) d'un
#  instrument, les autres restant au barème de 2025, et on re-prédit. Les
#  services en nature (crèches, assistantes maternelles) ne sont pas dans
#  SRCV : ils ne figurent pas ici.
INSTRUMENTS <- list(
  "Prestations monetaires (AF, CF, PAJE)" = c("af", "cf", "paje_base", "paje_naissance"),
  "  dont PAJE (allocation de base et prime)" = c("paje_base", "paje_naissance"),
  "  dont allocations familiales et complement familial" = c("af", "cf"),
  "Avantage fiscal (quotient familial)" = "ir")
m <- modeles[["Ensemble"]]
a <- ame %>% filter(specification == "Avec gain a bareme fixe (retenu)", echantillon == "Ensemble")
par_instrument <- map_dfr(BAREMES_CF, function(b) {
  comp <- c("af", "cf", "paje_base", "paje_naissance", "ir")
  cf_b <- gains %>% filter(cle %in% paste0(d25$cle, "_bareme", b)) %>%
    transmute(cle = sub("_bareme[0-9]+$", "", cle),
              across(all_of(paste0(comp, "_reel")), ~ .x, .names = "b_{.col}"))
  d <- d25 %>% left_join(cf_b, by = "cle")
  baisse <- (ICF_2025 - get(paste0("ICF_", b))) / get(paste0("ICF_", b))
  p0 <- predire(m, d)
  imap_dfr(INSTRUMENTS, function(vars, lib) {
    dg <- rowSums(as.matrix(d[paste0("b_", vars, "_reel")])) -
      rowSums(as.matrix(d[paste0(vars, "_reel")]))
    d_cf <- d %>% mutate(gain_1k = gain_1k + dg / 1000)
    rel <- predire(m, d_cf) / p0 - 1
    tibble(bareme = b, instrument = lib,
           gain_2025 = weighted.mean(rowSums(as.matrix(d[paste0(vars, "_reel")])), d$poids),
           gain_bareme = weighted.mean(rowSums(as.matrix(d[paste0("b_", vars, "_reel")])), d$poids),
           ecart_relatif_pct = 100 * rel,
           part_de_la_baisse_pct = 100 * rel / -baisse,
           part_ic_bas  = a$conf.low  / 100 * weighted.mean(dg / 1000, d$poids) / p0 / -baisse * 100,
           part_ic_haut = a$conf.high / 100 * weighted.mean(dg / 1000, d$poids) / p0 / -baisse * 100)
  })
}) %>% mutate(ecart_gain = gain_bareme - gain_2025, .after = gain_bareme) %>%
  mutate(across(where(is.double), ~ round(.x, 2)))
cat("\nPar instrument : couples de 2025, une seule composante rendue au barème de référence :\n")
print(as.data.frame(par_instrument), row.names = FALSE)
ecrire(par_instrument, "Output/politique_familiale_par_instrument.csv")

# ── §5 Par quartile de niveau de vie : qui a perdu ? ───────────────────────
#  Quartiles de niveau de vie (avant la naissance, hors prestations) dans
#  chaque vague. Pour les couples de 2025 : gain sous le barème de référence
#  et sous celui de 2025, et natalité supplémentaire prédite si l'on rendait
#  le barème de référence (même modèle qu'au §3).
quartile <- df %>% group_by(annee) %>%
  mutate(q = cut(niveau_vie_reel,
                 c(-Inf, wquantile(niveau_vie_reel, poids, c(.25, .5, .75)), Inf),
                 labels = c("Q1", "Q2", "Q3", "Q4"))) %>%
  ungroup() %>% select(cle, q)
comp <- c("af", "cf", "paje_base", "paje_naissance", "ir")
ref_comp <- gains %>% filter(cle %in% paste0(d25$cle, "_bareme", BAREME_REF)) %>%
  transmute(cle = sub("_bareme[0-9]+$", "", cle),
            across(all_of(paste0(comp, "_reel")), ~ .x, .names = "r_{.col}"))
ecart_moyen <- function(d, v) weighted.mean(rowSums(as.matrix(d[paste0(v, "_reel")])) -
                                              rowSums(as.matrix(d[paste0("r_", v, "_reel")])), d$poids)
par_quartile <- d25 %>% left_join(quartile, by = "cle") %>% left_join(ref_comp, by = "cle") %>%
  group_by(q) %>%
  group_modify(function(d, k) {
    d_cf <- d %>% mutate(gain_1k = gain_ref_1k)
    tibble(n = nrow(d),
           gain_bareme_ref = 1000 * weighted.mean(d$gain_ref_1k, d$poids),
           gain_2025 = 1000 * weighted.mean(d$gain_1k, d$poids),
           paje_2025 = weighted.mean(d$paje_base_reel + d$paje_naissance_reel, d$poids),
           # Écart par instrument (barème 2025 - barème de référence), € de 2025
           ecart_paje = ecart_moyen(d, c("paje_base", "paje_naissance")),
           ecart_af_cf = ecart_moyen(d, c("af", "cf")),
           ecart_qf = ecart_moyen(d, "ir"),
           natalite_supplementaire_pct = 100 * (predire(m, d_cf) / predire(m, d) - 1))
  }) %>% ungroup() %>%
  mutate(ecart = gain_2025 - gain_bareme_ref,
         ecart_pct = 100 * (gain_2025 / gain_bareme_ref - 1), bareme_ref = BAREME_REF,
         across(where(is.double), ~ round(.x, 2)))
cat("\nPar quartile de niveau de vie, couples de 2025 :\n")
print(as.data.frame(par_quartile), row.names = FALSE)
ecrire(par_quartile, "Output/politique_familiale_par_quartile.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  P02 · Graphique : recul du gain d'un enfant par quartile
#  Script d'origine : R/40_graphique_pf_quartiles.R
#  Période SRCV : sans objet
#  Rôle : Synthèse : figure du recul du gain par quartile de niveau de vie. Après P01 (période 2014).
# ════════════════════════════════════════════════════════════════════════════
section("P02", "Graphique : recul du gain d'un enfant par quartile", {
# ============================================================================
#  SRCV — 40. Graphique : recul du gain d'un enfant supplémentaire entre le
#             barème de 2014 et celui de 2025, par quartile de niveau de vie
# ----------------------------------------------------------------------------
#  Une barre par quartile, découpée par instrument (PAJE, allocations
#  familiales et complément familial, quotient familial) ; sous chaque barre,
#  l'écart total et l'effet estimé sur la natalité (modèle du script 38, non
#  significatif : ordre de grandeur).
#  Entrée : Output/politique_familiale_par_quartile_2014.csv (script 38 lancé
#  avec SRCV_DEBUT=2014).
#  Sortie : Output/graph_pf_quartiles.png (+ copie pour la synthèse Word)
# ============================================================================

library(ggplot2)

q <- read_csv("Output/politique_familiale_par_quartile_2014.csv", show_col_types = FALSE) %>%
  mutate(quartile = factor(q, c("Q1", "Q2", "Q3", "Q4"),
                           c("Q1\n(les plus modestes)", "Q2", "Q3", "Q4\n(les plus aisés)")))

INSTRUMENTS <- c("PAJE (allocation de base et prime)" = "ecart_paje",
                 "Allocations familiales et complément familial" = "ecart_af_cf",
                 "Quotient familial" = "ecart_qf")
long <- q %>% select(quartile, all_of(INSTRUMENTS)) %>%
  pivot_longer(-quartile, names_to = "instrument", values_to = "ecart") %>%
  mutate(instrument = factor(instrument, names(INSTRUMENTS)))

euros <- function(x) paste0(gsub("-", "−", format(round(x), big.mark = " ", trim = TRUE)), " €")
etiq <- q %>% mutate(
  bas = pmin(0, ecart_paje) + pmin(0, ecart_af_cf) + pmin(0, ecart_qf),
  total = paste0(euros(ecart), " (", gsub("-", "−", round(ecart_pct)), " %)"),
  natalite = paste0("natalité : −", format(round(natalite_supplementaire_pct, 1),
                                           decimal.mark = ","), " %"))

COULEURS <- c("PAJE (allocation de base et prime)" = "#2a78d6",
              "Allocations familiales et complément familial" = "#eb6834",
              "Quotient familial" = "#1baf7a")

g <- ggplot(long, aes(quartile, ecart, fill = instrument)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.8) +
  geom_hline(yintercept = 0, colour = "#52514e", linewidth = 0.4) +
  geom_text(data = etiq, aes(quartile, bas - 110, label = total), inherit.aes = FALSE,
            size = 3.9, fontface = "bold", colour = "#0b0b0b") +
  geom_text(data = etiq, aes(quartile, bas - 300, label = natalite), inherit.aes = FALSE,
            size = 3.4, colour = "#52514e") +
  scale_fill_manual(values = COULEURS, name = NULL) +
  scale_y_continuous(labels = euros, breaks = seq(-2000, 500, 500),
                     expand = expansion(mult = c(0.12, 0.05))) +
  labs(x = "Quartile de niveau de vie", y = "Écart de gain par an (€ de 2025)") +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", legend.text = element_text(size = 10),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(colour = "#e6e6e3"),
        axis.text = element_text(colour = "#52514e"),
        axis.title = element_text(colour = "#52514e", size = 10.5))

for (f in c("Output/graph_pf_quartiles.png", "pdf/synthese/graph_pf_quartiles.png"))
  ggsave(f, g, width = 8, height = 4.6, dpi = 250, bg = "white")
cat("Exporte : Output/graph_pf_quartiles.png\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  P03 · Affiner l'estimation de l'effet du barème
#  Script d'origine : R/50_politique_familiale_precision.R
#  Période SRCV : 2006, défaut de 00_config.R (8 vagues, base 2010)
#  Rôle : Bilan 3.7 (affiner l'estimation). OpenFisca (R/50_gain_enfant_openfisca.py) si le cache manque.
# ════════════════════════════════════════════════════════════════════════════
section("P03", "Affiner l'estimation de l'effet du barème", periode = 2006, {
# ============================================================================
#  SRCV — 50. Politique familiale : affiner l'estimation de l'effet du barème
# ----------------------------------------------------------------------------
#  Le script 38 trouve +0,29 point de probabilité de naissance pour 1 000 € de
#  gain annuel d'un enfant supplémentaire (2014-2025, p = 0,26). Trois pistes
#  pour gagner en précision, sur les vagues dont on dispose :
#
#  1. Mieux mesurer l'incitation (simulation R/50_gain_enfant_openfisca.py) :
#     - revenu réparti entre les parents selon leurs revenus d'activité
#       observés (PY010N + PY050N), au lieu d'un partage forfaitaire ;
#     - statut conjugal réel : mariés ou pacsés, une déclaration commune ;
#       sinon deux foyers, enfants à la charge du parent qui gagne le plus ;
#     - gain moyen des trois premières années de l'enfant (même barème), en
#       plus du gain de la première année.
#  2. S'appuyer sur les réformes : exposition de chaque couple aux réformes de
#     2014-2015 (PAJE sous conditions de ressources, modulation des
#     allocations familiales, quotient familial) et de 2018 (PAJE alignée sur
#     le complément familial) = gain sous le barème 2019 moins gain sous le
#     barème 2013, en euros constants. Étude d'événement sur les 8 vagues :
#     2006 et 2010 servent de placebo, 2014 de référence, 2018 et 2022-2025
#     sont après les réformes. Modèle linéaire de probabilité (effets en
#     points, forme réduite).
#  3. Cibler les rangs : premier, deuxième, troisième enfant ou plus.
#
#  Reprend §0-§1 du script 38 (données, gains de référence). À lancer SANS
#  SRCV_DEBUT (8 vagues) ; les modèles de gain sont estimés sur 2014-2025
#  (période de l'article) et sur les 8 vagues.
#  Sorties : Output/gain_enfant_affine.csv (simulations, réutilisées),
#            Output/politique_familiale_precision.csv
# ============================================================================

bloc_38_donnees()   # début du script 38
# (fin de l'emprunt au script 38)
PROCESSUS <- 10
BAREMES_REFORME <- c(2013, 2016, 2017, 2019)
des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
predire <- function(m, d) weighted.mean(as.numeric(predict(m, newdata = d, type = "response")), d$poids)

# ── §1 Statut conjugal et partage des revenus d'activité ───────────────────
conjugal <- imap_dfr(VAGUES[unique(df$annee)], function(cfg, an) {
  i <- lire_srcv(cfg$ind); names(i) <- toupper(names(i))
  code <- function(v) if (v %in% names(i)) trimws(as.character(i[[v]])) else rep(NA_character_, nrow(i))
  tibble(cle = paste(an, cle_menage_ind(i), sep = "_"), lien = code("LIENPREF"),
         marie = if ("SITUMATRI" %in% names(i)) code("SITUMATRI") == "1" else code("ETAMATRI") == "2",
         pacse = if ("SITUMATRI" %in% names(i)) code("SITUMATRI") == "2" else code("PACS") %in% "1",
         activite = coalesce(num(i$PY010N), 0) + coalesce(num(i$PY050N), 0)) %>%
    filter(lien %in% c("00", "0", "01", "1"))
}) %>%
  group_by(cle) %>%
  summarise(conj = case_when(any(marie, na.rm = TRUE) ~ "marie", any(pacse, na.rm = TRUE) ~ "pacse",
                             TRUE ~ "celibataire"),
            act_tot = sum(pmax(activite, 0)), act_max = max(pmax(activite, 0)), .groups = "drop") %>%
  mutate(part1_obs = if_else(act_tot > 0, act_max / act_tot, 1))
df <- df %>% left_join(conjugal, by = "cle") %>%
  mutate(conj = coalesce(conj, "marie"), part1_obs = coalesce(part1_obs, part1),
         rev1 = round(revenu_imp * part1_obs), rev2 = round(revenu_imp * (1 - part1_obs)))
cat("\nStatut conjugal des couples (%) :\n"); print(round(100 * prop.table(table(df$annee, df$conj), 1), 1))
cat("Part du premier apporteur : moyenne", round(mean(df$part1_obs), 3),
    "(forfait du script 38 :", round(mean(df$part1), 3), ")\n")

# ── §2 Simulations ─────────────────────────────────────────────────────────
simuler <- function(entree, f_out) {
  deja <- if (file.exists(f_out)) read_csv(f_out, show_col_types = FALSE) else NULL
  manque <- if (is.null(deja)) entree else anti_join(entree, deja, by = c("cle", "legis", "decalage"))
  if (nrow(manque)) {
    cat("Simulation OpenFisca :", nrow(manque), "situations\n")
    f_in <- "Output/gain_affine_entree.csv"; f_tmp <- "Output/gain_affine_lot.csv"
    write_csv(manque, f_in)
    code <- system2(PYTHON, c("-X", "utf8", "R/50_gain_enfant_openfisca.py", f_in, f_tmp, PROCESSUS))
    if (code != 0) stop("Simulation OpenFisca en échec (code ", code, ")")
    deja <- bind_rows(deja, read_csv(f_tmp, show_col_types = FALSE))
    write_csv(deja, f_out); file.remove(f_tmp, f_in)
  }
  deja %>% semi_join(entree, by = c("cle", "legis", "decalage"))
}

# Contrôle : avec les hypothèses du script 38 (mariés, partage forfaitaire),
# la nouvelle simulation doit redonner ses gains.
set.seed(2026)
test <- df %>% slice_sample(n = 300) %>%
  transmute(cle = paste0(cle, "_test38"), legis = annee_num, decalage = 0L,
            rev1 = round(revenu_imp) * part1, rev2 = round(revenu_imp) - rev1, conj = "marie", ages)
verif <- simuler(test, "Output/gain_enfant_affine_test.csv") %>%
  mutate(cle = sub("_test38$", "", cle)) %>%
  inner_join(deja %>% filter(!grepl("_bareme", cle)) %>% select(cle, legis, gain38 = gain),
             by = c("cle", "legis"))
cat("\nContrôle sur", nrow(verif), "couples : écart maximal avec le script 38 =",
    round(max(abs(verif$gain - verif$gain38)), 2), "€\n")
stopifnot(max(abs(verif$gain - verif$gain38)) < 1)

ligne <- function(d, suffixe, b, k) d %>%
  transmute(cle = paste0(cle, suffixe), legis = b %||% annee_num, decalage = as.integer(k),
            rev1 = if (is.null(b)) rev1 else round(deflater(rev1, annee_num, IPC, base = b)),
            rev2 = if (is.null(b)) rev2 else round(deflater(rev2, annee_num, IPC, base = b)),
            conj, ages)
entree <- bind_rows(
  map_dfr(0:2, ~ ligne(df, "_v1", NULL, .x)),
  map_dfr(0:2, ~ ligne(df, paste0("_v1_b", BAREME_REF), BAREME_REF, .x)),
  map_dfr(BAREMES_REFORME, ~ ligne(df, paste0("_v1_b", .x), .x, 0)))
sim <- simuler(entree, "Output/gain_enfant_affine.csv") %>%
  mutate(gain_2025 = deflater(gain, legis, IPC, base = 2025),
         base = sub("_v1.*$", "", cle), variante = sub("^.*_v1", "v1", cle))

large <- sim %>% select(base, variante, decalage, gain_2025) %>%
  pivot_wider(names_from = c(variante, decalage), values_from = gain_2025)
ref <- paste0("v1_b", BAREME_REF)
df <- df %>% left_join(large, by = c("cle" = "base")) %>%
  mutate(g1_1k = v1_0 / 1000, g1_ref_1k = .data[[paste0(ref, "_0")]] / 1000,
         g3_1k = (v1_0 + v1_1 + v1_2) / 3000,
         g3_ref_1k = (.data[[paste0(ref, "_0")]] + .data[[paste0(ref, "_1")]] + .data[[paste0(ref, "_2")]]) / 3000,
         expo_1k = (v1_b2019_0 - v1_b2013_0) / 1000,
         expo1415_1k = (v1_b2016_0 - v1_b2013_0) / 1000, expo18_1k = (v1_b2019_0 - v1_b2017_0) / 1000,
         rang3 = factor(case_when(nb_enf_avant == 0 ~ "1er enfant", nb_enf_avant == 1 ~ "2e enfant",
                                  TRUE ~ "3e enfant ou plus")))
stopifnot(!anyNA(df$g1_1k), !anyNA(df$g3_1k), !anyNA(df$expo_1k))

desc <- df %>% group_by(annee) %>%
  summarise(gain_38 = 1000 * weighted.mean(gain_1k, poids), gain_affine = 1000 * weighted.mean(g1_1k, poids),
            gain_3ans = 1000 * weighted.mean(g3_1k, poids),
            correlation_38_affine = cov.wt(cbind(gain_1k, g1_1k), poids, cor = TRUE)$cor[1, 2],
            exposition_2014_2018 = 1000 * weighted.mean(expo_1k, poids),
            part_perdants_pct = 100 * weighted.mean(expo_1k < -0.1, poids),
            part_non_maries_pct = 100 * weighted.mean(conj == "celibataire", poids), .groups = "drop")
cat("\nGains par vague (€ de 2025 par an) et exposition aux réformes :\n")
print(as.data.frame(desc %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §3 Modèles de gain : mesure de référence, affinée, sur trois ans ; par rang
F_CTRL <- ~ surface_10 + cout_m2_reel + nv_10k + I(nv_10k^2) + statut3 + age_c + I(age_c^2) +
  demenage + csp + urbain + zeat + factor(annee)
F_PAR  <- ~ . + nb_enfants + taille_avant + benjamin_3
MESURES <- list("Reference (script 38)"            = c("gain_1k", "gain_ref_1k"),
                "Statut conjugal et partage reels" = c("g1_1k", "g1_ref_1k"),
                "Gain moyen des trois premieres annees" = c("g3_1k", "g3_ref_1k"))
ECHANTILLONS <- list("Ensemble" = function(d) d, "1er enfant" = function(d) filter(d, rang3 == "1er enfant"),
                     "2e enfant" = function(d) filter(d, rang3 == "2e enfant"),
                     "3e enfant ou plus" = function(d) filter(d, rang3 == "3e enfant ou plus"),
                     "Rang 2 et plus" = function(d) filter(d, rang3 != "1er enfant"))
PERIODES <- list("2014-2025" = c("2014", "2018", "2022", "2023", "2024", "2025"),
                 "2006-2025" = names(VAGUES))
modele_gain <- function(d, vars, ech) {
  f <- update(F_CTRL, as.formula(paste("naiss01 ~ . +", paste(vars, collapse = " + "))))
  if (ech != "1er enfant") f <- update(f, F_PAR)
  m <- svyglm(elaguer(f, droplevels(d)), design = des(d), family = quasibinomial(link = "probit"))
  a <- as_tibble(avg_slopes(m, variables = vars[1], wts = m$prior.weights))
  taux <- weighted.mean(d$naiss01, d$poids); g <- weighted.mean(d[[vars[1]]], d$poids)
  tibble(ame_pts = 100 * a$estimate, se = 100 * a$std.error, p = a$p.value,
         mde_pts = 2.8 * 100 * a$std.error, n = nrow(m$model), naissances = sum(m$y),
         taux_pct = 100 * taux, gain_moyen = 1000 * g,
         elasticite = a$estimate / taux * g)
}
gains_modeles <- imap_dfr(PERIODES, function(ans, per) imap_dfr(MESURES, function(vars, mes)
  imap_dfr(ECHANTILLONS, function(fe, ech)
    modele_gain(fe(filter(df, annee %in% ans)), vars, ech) %>%
      mutate(periode = per, mesure = mes, echantillon = ech, .before = 1))))
cat("\nEffet de 1 000 € de gain annuel sur la probabilité de naissance (points) :\n")
print(as.data.frame(gains_modeles %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §4 Étude d'événement : exposition aux réformes 2014-2018 (8 vagues) ────
#  expo = gain sous le barème 2019 - gain sous le barème 2013 (k€ de 2025),
#  négatif pour les couples qui perdent. Coefficient de expo par période,
#  relativement à 2014 : 2006 et 2010 = placebo (aucune de ces réformes).
df <- df %>% mutate(periode = factor(case_when(annee %in% c("2022", "2023", "2024", "2025") ~ "2022-2025",
                                               TRUE ~ annee),
                                     levels = c("2014", "2006", "2010", "2018", "2022-2025")))
evenement <- function(d, ech, robuste = FALSE) {
  f <- update(F_CTRL, naiss01 ~ . + expo_1k * periode + g1_ref_1k)
  if (ech != "1er enfant") f <- update(f, F_PAR)
  if (robuste) f <- update(f, . ~ . + nv_10k:periode)
  m <- svyglm(elaguer(f, droplevels(d)), design = des(d), family = gaussian())
  co <- as.data.frame(summary(m)$coefficients)
  co %>% rownames_to_column("terme") %>% filter(grepl("^expo_1k", terme)) %>%
    transmute(terme = if_else(terme == "expo_1k", "expo_1k (niveau, 2014)", terme),
              coef_pts = 100 * Estimate, se = 100 * `Std. Error`, p = `Pr(>|t|)`,
              n = nrow(m$model), naissances = sum(m$y))
}
etude_evenement <- bind_rows(
  imap_dfr(ECHANTILLONS[c("Ensemble", "1er enfant", "Rang 2 et plus")],
           ~ evenement(.x(df), .y) %>% mutate(echantillon = .y, specification = "Reference", .before = 1)),
  imap_dfr(ECHANTILLONS[c("Ensemble", "Rang 2 et plus")],
           ~ evenement(.x(df), .y, robuste = TRUE) %>%
             mutate(echantillon = .y, specification = "Revenu x periode", .before = 1)))
cat("\nÉtude d'événement : effet de 1 000 € d'exposition, par période, relativement à 2014 (points) :\n")
print(as.data.frame(etude_evenement %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §5 Part de la baisse de l'ICF 2014-2025, mesure affinée ────────────────
#  Comme au §3 du script 38 : les couples de 2025 reçoivent le gain du barème
#  2014 (gain de référence inchangé) ; intervalle par l'approximation linéaire.
d25 <- df %>% filter(annee == "2025")
part_baisse <- imap_dfr(MESURES, function(vars, mes) {
  d <- filter(df, annee %in% PERIODES[["2014-2025"]])
  f <- update(update(F_CTRL, as.formula(paste("naiss01 ~ . +", paste(vars, collapse = " + ")))), F_PAR)
  m <- svyglm(elaguer(f, droplevels(d)), design = des(d), family = quasibinomial(link = "probit"))
  a <- as_tibble(avg_slopes(m, variables = vars[1], wts = m$prior.weights))
  o <- d25 %>% filter(if_all(all_of(setdiff(all.vars(f), c("naiss01", "annee"))), ~ !is.na(.x)))
  c1 <- o %>% mutate(!!vars[1] := .data[[vars[2]]])
  p0 <- predire(m, o); rel <- predire(m, c1) / p0 - 1
  baisse <- (ICF_2025 - ICF_2014) / ICF_2014
  dg <- weighted.mean(c1[[vars[1]]] - o[[vars[1]]], o$poids)
  tibble(mesure = mes, ecart_gain_euros = 1000 * dg, ecart_relatif_pct = 100 * rel,
         part_de_la_baisse_pct = 100 * rel / -baisse,
         part_ic_bas = a$conf.low * dg / p0 / -baisse * 100, part_ic_haut = a$conf.high * dg / p0 / -baisse * 100)
})
cat("\nPart de la baisse de l'ICF 2014-2025 imputable au barème :\n")
print(as.data.frame(part_baisse %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §6 Effets par rang : test d'égalité et part de la baisse ───────────────
#  Le recul du barème a surtout porté sur le premier enfant (PAJE), rang où
#  l'effet estimé est nul : on refait le contrefactuel rang par rang (1er,
#  2e, 3e ou plus) et l'on agrège en pondérant par les naissances prédites
#  en 2025. Intervalle : approximation linéaire, rangs supposés indépendants.
d1425 <- filter(df, annee %in% PERIODES[["2014-2025"]]) %>% mutate(premier = as.integer(rang3 == "1er enfant"))
egalite <- imap_dfr(MESURES[1:2], function(vars, mes) {
  f <- update(update(F_CTRL, as.formula(paste("naiss01 ~ . +", vars[1], "* premier +", vars[2], "* premier"))), F_PAR)
  m <- svyglm(elaguer(f, droplevels(d1425)), design = des(d1425), family = quasibinomial(link = "probit"))
  co <- summary(m)$coefficients
  tibble(mesure = mes, terme = paste0(vars[1], ":premier"),
         coef_indice = co[paste0(vars[1], ":premier"), 1], p = co[paste0(vars[1], ":premier"), 4])
})
cat("\nÉgalité de l'effet entre premier enfant et rangs suivants (interaction, indice probit) :\n")
print(as.data.frame(egalite %>% mutate(across(where(is.double), ~ round(.x, 4)))), row.names = FALSE)

par_rang <- imap_dfr(MESURES[1:2], function(vars, mes) {
  r <- imap_dfr(ECHANTILLONS[c("1er enfant", "2e enfant", "3e enfant ou plus")], function(fe, ech) {
    d <- fe(filter(df, annee %in% PERIODES[["2014-2025"]]))
    f <- update(F_CTRL, as.formula(paste("naiss01 ~ . +", paste(vars, collapse = " + "))))
    if (ech != "1er enfant") f <- update(f, F_PAR)
    m <- svyglm(elaguer(f, droplevels(d)), design = des(d), family = quasibinomial(link = "probit"))
    a <- as_tibble(avg_slopes(m, variables = vars[1], wts = m$prior.weights))
    o <- fe(d25) %>% filter(if_all(all_of(setdiff(all.vars(f), c("naiss01", "annee"))), ~ !is.na(.x)))
    c1 <- o %>% mutate(!!vars[1] := .data[[vars[2]]])
    p0 <- predire(m, o); dg <- weighted.mean(c1[[vars[1]]] - o[[vars[1]]], o$poids)
    tibble(rang = ech, naissances_predites = sum(o$poids * as.numeric(predict(m, newdata = o, type = "response"))),
           ecart_gain_euros = 1000 * dg, ame_pts = 100 * a$estimate,
           rel = predire(m, c1) / p0 - 1, se_rel = a$std.error * dg / p0)
  })
  baisse <- (ICF_2025 - ICF_2014) / ICF_2014
  w <- r$naissances_predites / sum(r$naissances_predites)
  tot <- tibble(rang = "Ensemble (somme pondérée)", naissances_predites = sum(r$naissances_predites),
                ecart_gain_euros = sum(w * r$ecart_gain_euros), ame_pts = NA_real_,
                rel = sum(w * r$rel), se_rel = sqrt(sum((w * r$se_rel)^2)))
  bind_rows(r %>% mutate(poids_naissances = w), tot %>% mutate(poids_naissances = 1)) %>%
    mutate(mesure = mes, .before = 1,
           part_de_la_baisse_pct = 100 * rel / -baisse,
           part_ic_bas = 100 * (rel - 1.96 * se_rel) / -baisse, part_ic_haut = 100 * (rel + 1.96 * se_rel) / -baisse)
})
cat("\nPart de la baisse de l'ICF 2014-2025, effets par rang :\n")
print(as.data.frame(par_rang %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §7 Classes moyennes : l'effet dans les quartiles 2 et 3 ────────────────
#  Les quartiles 2 et 3 ont perdu le plus (PAJE). Quartiles de niveau de vie
#  des couples (avant la naissance, hors prestations), calculés dans chaque
#  vague comme au §5 du script 38 ; Q1 et Q4 pour comparaison.
df <- df %>% group_by(annee) %>%
  mutate(quartile = cut(niveau_vie_reel, c(-Inf, wquantile(niveau_vie_reel, poids, c(.25, .5, .75)), Inf),
                        labels = c("Q1", "Q2", "Q3", "Q4"))) %>%
  ungroup() %>% mutate(classes_moy = as.integer(quartile %in% c("Q2", "Q3")))
GROUPES_Q <- list("Q2 et Q3" = c("Q2", "Q3"), "Q1 et Q4" = c("Q1", "Q4"))
ECH_Q <- ECHANTILLONS[c("Ensemble", "1er enfant", "Rang 2 et plus")]
quartiles_modeles <- imap_dfr(PERIODES, function(ans, per) imap_dfr(MESURES[1:2], function(vars, mes)
  imap_dfr(GROUPES_Q, function(qs, gq) imap_dfr(ECH_Q, function(fe, ech)
    modele_gain(fe(filter(df, annee %in% ans, quartile %in% qs)), vars, ech) %>%
      mutate(periode = per, mesure = mes, quartiles = gq, echantillon = ech, .before = 1)))))
recul_q <- df %>% filter(annee == "2025") %>% group_by(quartiles = if_else(classes_moy == 1, "Q2 et Q3", "Q1 et Q4")) %>%
  summarise(recul_gain_euros = 1000 * weighted.mean(g1_ref_1k - g1_1k, poids), .groups = "drop")
cat("\nClasses moyennes : effet de 1 000 € de gain annuel (points) :\n")
print(as.data.frame(quartiles_modeles %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)
cat("\nRecul du gain entre les barèmes 2014 et 2025, couples de 2025 (€ de 2025) :\n"); print(as.data.frame(recul_q))

# Écart d'effet entre Q2-Q3 et Q1-Q4 (interaction, 2014-2025)
d1425 <- filter(df, annee %in% PERIODES[["2014-2025"]])
ecart_q <- imap_dfr(MESURES[1:2], function(vars, mes) {
  f <- update(update(F_CTRL, as.formula(paste("naiss01 ~ . +", vars[1], "* classes_moy +", vars[2], "* classes_moy"))), F_PAR)
  m <- svyglm(elaguer(f, droplevels(d1425)), design = des(d1425), family = quasibinomial(link = "probit"))
  co <- summary(m)$coefficients
  tibble(mesure = mes, terme = paste0(vars[1], ":classes_moy"),
         coef_indice = co[paste0(vars[1], ":classes_moy"), 1], p = co[paste0(vars[1], ":classes_moy"), 4])
})
cat("\nÉcart d'effet entre Q2-Q3 et Q1-Q4 (interaction, indice probit) :\n")
print(as.data.frame(ecart_q %>% mutate(across(where(is.double), ~ round(.x, 4)))), row.names = FALSE)

# Part de la baisse de l'ICF si l'effet n'existait que dans Q2-Q3 : recul
# relatif de la natalité des couples Q2-Q3 de 2025 (modèle Q2-Q3), pondéré
# par leur part des naissances de 2025.
part_q <- imap_dfr(MESURES[1:2], function(vars, mes) {
  d <- filter(df, annee %in% PERIODES[["2014-2025"]], classes_moy == 1)
  f <- update(update(F_CTRL, as.formula(paste("naiss01 ~ . +", paste(vars, collapse = " + ")))), F_PAR)
  m <- svyglm(elaguer(f, droplevels(d)), design = des(d), family = quasibinomial(link = "probit"))
  a <- as_tibble(avg_slopes(m, variables = vars[1], wts = m$prior.weights))
  o <- df %>% filter(annee == "2025", quartile %in% c("Q2", "Q3")) %>%
    filter(if_all(all_of(setdiff(all.vars(f), c("naiss01", "annee"))), ~ !is.na(.x)))
  c1 <- o %>% mutate(!!vars[1] := .data[[vars[2]]])
  p0 <- predire(m, o); dg <- weighted.mean(c1[[vars[1]]] - o[[vars[1]]], o$poids)
  rel <- predire(m, c1) / p0 - 1; se_rel <- a$std.error * dg / p0
  n25 <- df %>% filter(annee == "2025")
  w <- sum(n25$poids * n25$naiss01 * n25$classes_moy) / sum(n25$poids * n25$naiss01)
  baisse <- (ICF_2025 - ICF_2014) / ICF_2014
  tibble(mesure = mes, part_naissances_q23 = w, ecart_gain_euros = 1000 * dg, rel_q23_pct = 100 * rel,
         part_de_la_baisse_pct = 100 * w * rel / -baisse,
         part_ic_bas = 100 * w * (rel - 1.96 * se_rel) / -baisse, part_ic_haut = 100 * w * (rel + 1.96 * se_rel) / -baisse)
})
cat("\nPart de la baisse de l'ICF si l'effet n'existait que dans Q2-Q3 :\n")
print(as.data.frame(part_q %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

ecrire(bind_rows(desc %>% mutate(bloc = "Gains par vague", .before = 1),
                 quartiles_modeles %>% mutate(bloc = "Classes moyennes Q2-Q3", .before = 1),
                 ecart_q %>% mutate(bloc = "Ecart Q2-Q3 / Q1-Q4", .before = 1),
                 part_q %>% mutate(bloc = "Part de la baisse si effet limite a Q2-Q3", .before = 1),
                 egalite %>% mutate(bloc = "Egalite premier enfant / rangs suivants", .before = 1),
                 par_rang %>% mutate(bloc = "Part de la baisse par rang", .before = 1),
                 gains_modeles %>% mutate(bloc = "Modeles de gain", .before = 1),
                 etude_evenement %>% mutate(bloc = "Etude d'evenement", .before = 1),
                 part_baisse %>% mutate(bloc = "Part de la baisse", .before = 1)),
       "Output/politique_familiale_precision.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  P04 · Le retour à l'emploi des mères (SRCV)
#  Script d'origine : R/25_retour_emploi_meres.R
#  Période SRCV : sans objet
#  Rôle : Synthèse : emploi des mères de jeunes enfants selon le diplôme.
#  Écrit dans Output/ : retour_emploi_modele.csv
# ════════════════════════════════════════════════════════════════════════════
section("P04", "Le retour à l'emploi des mères (SRCV)", {
# ============================================================================
#  SRCV — 25. LE RETOUR À L'EMPLOI DES MÈRES APRÈS UNE NAISSANCE
# ----------------------------------------------------------------------------
#  Champ : femmes de 18-45 ans, personne de référence ou conjointe (LIENPREF
#  00/01), vivant avec au moins un enfant (LIENPREF 02) de 0 à 2 ans. Fichiers
#  individus FPR (2022-2025), seuls à porter PL032 (statut économique actuel
#  auto-défini) et NBM_* (calendrier d'activité de l'année N-1).
#
#  ⚠️ CE QUE SRCV NE PERMET PAS DE MESURER : il n'existe AUCUNE variable de
#  MODE DE GARDE (crèche, assistante maternelle, grands-parents...) dans les
#  fichiers de diffusion SRCV — vérifié en balayant toutes les colonnes des
#  fichiers individus 2022-2025. On ne peut donc PAS chiffrer un taux de
#  recours à la crèche par quintile. La variable la plus proche est PL032,
#  le statut d'activité actuel auto-déclaré, dont une modalité (6) est
#  explicitement "tâches domestiques / garde d'enfants ou d'autres personnes
#  à charge" : elle isole les mères qui se déclarent elles-mêmes comme la
#  solution de garde de leur enfant, sans dire ce que font les autres.
#
#  ⚠️ COUPE, PAS PANEL : bien que les fichiers FPR soient chaînés d'une vague
#  à l'autre, une transition "avant/après" au niveau de l'INDIVIDU nécessite
#  d'apparier RB030 entre vagues consécutives, ce qui n'est pas fait ici. Le
#  design retenu est plus simple et plus robuste : une COUPE regroupant les 4
#  vagues, où l'âge du plus jeune enfant (0, 1 ou 2 ans) tient lieu d'axe
#  temporel — la comparaison est ENTRE mères à des étapes différentes, pas le
#  SUIVI d'une même mère.
#
#  À LANCER DEPUIS LA RACINE DU PROJET :
#     source("R/25_retour_emploi_meres.R")
#
#  Sorties : retour_emploi_descriptif.csv, retour_emploi_modele.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)

if (!dir.exists("Output")) dir.create("Output")
VAGUES_FPR <- names(VAGUES)[map_lgl(VAGUES, ~ isTRUE(.x$has_nbm))]

# ── Diplôme : harmonisation sur le 1er chiffre du code DIPDET (2 chiffres) ──
#  Même convention que DIPDETPR/DIP14PR ailleurs dans le projet : le premier
#  chiffre distingue Supérieur (1-2) / Bac+2 (3) / Bac (4) / Infra-bac (5-7).
DIPLOME_LIB <- c("1" = "Superieur_long", "2" = "Superieur_long",
                 "3" = "Bac_2", "4" = "Bac", "5" = "CAP_BEP",
                 "6" = "Infra_CAP", "7" = "Infra_CAP")
NIVEAUX_DIPLOME <- c("Superieur_long", "Bac_2", "Bac", "CAP_BEP", "Infra_CAP", "Non renseigne")
recode_diplome_ind <- function(x) {
  x <- trimws(as.character(x))
  premier <- substr(x, 1, 1)
  lib <- unname(DIPLOME_LIB[premier])
  factor(if_else(is.na(lib), "Non renseigne", lib), levels = NIVEAUX_DIPLOME)
}

# ── Statut d'activité actuel (PL032), regroupé en 4 postes ─────────────────
PL032_LIB <- c("1" = "En_emploi", "2" = "Chomage",
               "6" = "Foyer_garde_enfant")
recode_pl032 <- function(x) {
  x <- trimws(as.character(x))
  lib <- unname(PL032_LIB[x])
  factor(if_else(is.na(lib), "Autre", lib),
         levels = c("En_emploi", "Chomage", "Foyer_garde_enfant", "Autre"))
}

# ── Chargement d'une vague : mères avec enfant 0-2 ans + logement du ménage ─
charger_meres <- function(annee) {
  cfg <- VAGUES[[annee]]
  ind <- lire_srcv(cfg$ind)
  verifier_colonnes(ind, c("RB030","RB040","LIENPREF","SEXE","AGE","PL032",
                           "DIPDET","RB050","NBM_MAT","NBM_FOY"),
                    paste0("(individus ", annee, ")"))

  base <- ind %>% transmute(
    hid = trimws(as.character(RB040)), pid = trimws(as.character(RB030)),
    lien = trimws(as.character(LIENPREF)), sexe = num(SEXE), age = num(AGE),
    activite = recode_pl032(PL032), diplome = recode_diplome_ind(DIPDET),
    nbm_mat = num(NBM_MAT), nbm_foy = num(NBM_FOY), poids = num(RB050))

  enfants <- base %>% filter(lien == "02") %>% group_by(hid) %>%
    summarise(age_min_enf = min(age, na.rm = TRUE), nb_enf_menage = n(), .groups = "drop")

  meres <- base %>% filter(lien %in% c("00", "01"), sexe == 2, age >= 18, age <= 45) %>%
    inner_join(enfants, by = "hid") %>%
    filter(age_min_enf <= 2, !is.na(poids), poids > 0) %>%
    mutate(annee = annee,
           age_enfant_f = factor(age_min_enf, levels = c(0, 1, 2),
                                 labels = c("0 an", "1 an", "2 ans")),
           # Etat l'annee precedente : conge mat/pat vs deja au foyer vs deja actif
           etat_avant = case_when(
             coalesce(nbm_mat, 0) >= 6 ~ "Conge mat/pat (6 m. ou plus, N-1)",
             coalesce(nbm_foy, 0) >= 6 ~ "Deja au foyer (6 m. ou plus, N-1)",
             TRUE ~ "Autre / actif des N-1"))

  men <- charger_menages(annee, cfg) %>%
    select(id, statut3, urbain, zeat, niveau_vie, surface)
  meres %>% left_join(men, by = c("hid" = "id"))
}

meres <- map_dfr(VAGUES_FPR, charger_meres) %>%
  mutate(en_emploi = as.integer(activite == "En_emploi"),
         niveau_vie_10k = niveau_vie / 10000,
         diplome = factor(as.character(diplome), levels = c("Bac", "Superieur_long",
                                                             "Bac_2", "CAP_BEP",
                                                             "Infra_CAP", "Non renseigne")),
         statut3 = factor(as.character(statut3), levels = c("Locataire",
                          "Proprietaire_accedant", "Proprietaire_non_accedant")),
         urbain = factor(as.character(urbain)), zeat = factor(as.character(zeat)))

cat("Champ : meres 18-45 ans avec enfant de 0-2 ans, 4 vagues FPR poolees :",
    nrow(meres), "observations,", round(sum(meres$poids)), "meres representees\n")

# ============================================================================
#  §1 — DESCRIPTIF : statut d'activité selon l'âge du plus jeune enfant
# ============================================================================
cat("\n\n########## §1 — DESCRIPTIF ##########\n")

desc_age <- meres %>% group_by(age_enfant_f) %>%
  summarise(n = n(),
            en_emploi_pct       = round(100 * weighted.mean(activite == "En_emploi", poids), 1),
            chomage_pct         = round(100 * weighted.mean(activite == "Chomage", poids), 1),
            foyer_garde_pct     = round(100 * weighted.mean(activite == "Foyer_garde_enfant", poids), 1),
            autre_pct           = round(100 * weighted.mean(activite == "Autre", poids), 1),
            .groups = "drop")
cat("Statut d'activite actuel, par age du plus jeune enfant (%) :\n")
print(as.data.frame(desc_age), row.names = FALSE)

desc_dip <- meres %>% filter(diplome != "Non renseigne") %>% group_by(diplome) %>%
  summarise(n = n(),
            en_emploi_pct   = round(100 * weighted.mean(activite == "En_emploi", poids), 1),
            chomage_pct     = round(100 * weighted.mean(activite == "Chomage", poids), 1),
            foyer_garde_pct = round(100 * weighted.mean(activite == "Foyer_garde_enfant", poids), 1),
            .groups = "drop") %>%
  arrange(desc(en_emploi_pct))
cat("\nStatut d'activite actuel, par diplome (%) :\n")
print(as.data.frame(desc_dip), row.names = FALSE)

desc_rang <- meres %>% mutate(rang = pmin(nb_enf_menage, 3)) %>% group_by(rang) %>%
  summarise(n = n(),
            en_emploi_pct = round(100 * weighted.mean(activite == "En_emploi", poids), 1),
            .groups = "drop")
cat("\nStatut d'activite actuel, par nombre d'enfants dans le menage :\n")
print(as.data.frame(desc_rang), row.names = FALSE)

desc_statut <- meres %>% filter(!is.na(statut3)) %>% group_by(statut3) %>%
  summarise(n = n(),
            en_emploi_pct   = round(100 * weighted.mean(activite == "En_emploi", poids), 1),
            chomage_pct     = round(100 * weighted.mean(activite == "Chomage", poids), 1),
            foyer_garde_pct = round(100 * weighted.mean(activite == "Foyer_garde_enfant", poids), 1),
            .groups = "drop")
cat("\nStatut d'activite actuel, par statut d'occupation du logement :\n")
print(as.data.frame(desc_statut), row.names = FALSE)

cat("\nEtat l'annee precedente (calendrier NBM_*) x statut actuel :\n")
print(as.data.frame(meres %>% group_by(etat_avant) %>%
  summarise(n = n(),
            en_emploi_pct = round(100 * weighted.mean(activite == "En_emploi", poids), 1),
            .groups = "drop")), row.names = FALSE)

write_csv(bind_rows(
  desc_age %>% transmute(dimension = "Age du plus jeune enfant",
                         categorie = as.character(age_enfant_f), n,
                         en_emploi_pct, foyer_garde_pct),
  desc_dip %>% transmute(dimension = "Diplome", categorie = as.character(diplome), n,
                         en_emploi_pct, foyer_garde_pct),
  desc_statut %>% transmute(dimension = "Statut logement", categorie = as.character(statut3),
                            n, en_emploi_pct, foyer_garde_pct)),
  "Output/retour_emploi_descriptif.csv")

# ============================================================================
#  §2 — MODÈLE : probabilité d'être en emploi, toutes choses égales
# ============================================================================
cat("\n\n########## §2 — MODELE ##########\n")

#  Le niveau de vie du ménage N'EST PAS mis en contrôle : HY020 inclut le
#  salaire de la mère elle-même, donc "contrôler le niveau de vie" reviendrait
#  en partie à contrôler l'outcome par lui-même (bad control / collisionneur).
d_m <- meres %>% filter(diplome != "Non renseigne", !is.na(statut3),
                        !is.na(urbain), !is.na(zeat)) %>% droplevels()
cat("Champ du modele :", nrow(d_m), "observations,", sum(d_m$en_emploi), "en emploi\n")

F_EMPLOI <- en_emploi ~ age_enfant_f + diplome + nb_enf_menage + age + statut3 +
  urbain + zeat + factor(annee)
design <- svydesign(ids = ~pid, weights = ~poids, data = d_m)
m_emploi <- svyglm(F_EMPLOI, design = design, family = quasibinomial(link = "probit"))

ame_emploi <- avg_slopes(m_emploi, variables = c("age_enfant_f", "diplome", "statut3"),
                         wts = m_emploi$prior.weights) %>%
  as_tibble() %>%
  mutate(across(c(estimate, std.error, conf.low, conf.high), ~ 100 * .x))

cat("\nEffets marginaux moyens sur la probabilite d'etre en emploi (points de %) :\n")
print(as.data.frame(ame_emploi %>% select(term, contrast, estimate, std.error,
                                          conf.low, conf.high, p.value) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

write_csv(ame_emploi, "Output/retour_emploi_modele.csv")

cat("\n\n=== 25 termine. ===\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  P05 · ERFS : extraction des couples féconds, 2005-2023
#  Script d'origine : R/56_erfs_extraction.R
#  Période SRCV : sans objet
#  Rôle : Data/ERFS/_extrait/couples_ERFS.rds, base de toutes les sections ERFS.
# ════════════════════════════════════════════════════════════════════════════
section("P05", "ERFS : extraction des couples féconds, 2005-2023", {
# ============================================================================
#  ERFS — 56. Extraction des couples féconds de l'ERFS, 2005 à 2023
# ----------------------------------------------------------------------------
#  Enquête Revenus fiscaux et sociaux, fichiers de production et de recherche
#  (Progedo-Adisp) : enquête Emploi du 4e trimestre appariée aux déclarations
#  de revenus et aux prestations sociales. Deux formats :
#   - 2005-2020 : tables irf (individus de l'enquête Emploi), mrf (ménages de
#     l'enquête Emploi), indiv (revenus individuels), menage (revenus et
#     prestations du ménage) ;
#   - 2021-2023 : tables indiv et menage, variables de l'enquête Emploi incluses.
#
#  Champ : ménages du champ de diffusion (champ_calcul = 1) dont la personne de
#  référence et son conjoint sont de sexe différent, la femme ayant de 15 à 49
#  ans au 31 décembre.
#  Naissance : un enfant de la personne de référence ou de son conjoint né dans
#  les douze mois qui précèdent la semaine de référence (NAIA, NAIM, DATDEB) ; à
#  défaut de mois de naissance, âge 0 au 31 décembre.
#  Composition AVANT la naissance : nouveau-nés retirés ; âges au 31 décembre
#  des autres enfants de moins de 21 ans (âge limite des prestations).
#  Revenus de l'année N, par conjoint, au plus près du revenu imposable :
#  salaires, chômage, pensions et revenus d'indépendant, plus la CSG non
#  déductible et la CRDS que l'ERFS en a retranchées.
#  Statut conjugal : marié ; pacsé (repéré à partir de 2013 seulement, avant
#  quoi les pacsés sont comptés comme non mariés) ; ni l'un ni l'autre.
#  Situation de chaque conjoint la semaine de référence (scripts 61 et 62) :
#  emploi stable (CDI, fonctionnaire, non-salarié) ou temporaire (CDD,
#  saisonnier, intérim, apprentissage, stage ; CONTRA jusqu'en 2020, SALTYP
#  ensuite), chômage, inactivité ; temps partiel, et temps partiel pour
#  s'occuper des enfants (RAISTP = 4 jusqu'en 2012 ; 5, « raisons personnelles
#  ou familiales », de 2013 à 2020 ; 3 ensuite) ; absence pour congé parental
#  (RABS = 5 jusqu'en 2020, 4 ensuite ; jusqu'en 2007, le code 5 compte aussi
#  les autres congés non rémunérés) ou de maternité ou paternité (RABS = 3).
#  Pour apparier un millésime au suivant (panel rotatif de l'enquête Emploi) :
#  rang d'interrogation (RGA), région, années et mois de naissance des deux
#  conjoints ; mois de référence de l'enquête, du dernier nouveau-né et du
#  benjamin, comptés en mois (année x 12 + mois).
#
#  Sortie (dans Data/, non versionné) : Data/ERFS/_extrait/couples_ERFS.rds
# ============================================================================

suppressPackageStartupMessages(library(data.table))

DIR_EXTRAIT <- file.path(DIR_ERFS, "_extrait")
dir.create(DIR_EXTRAIT, showWarnings = FALSE)

# Fichier CSV d'une table, repéré par motif dans le dossier du millésime
fichier <- function(an, motif) {
  f <- list.files(file.path(DIR_ERFS, ERFS_LIL[[an]]), pattern = motif, recursive = TRUE,
                  full.names = TRUE, ignore.case = TRUE)
  f <- f[grepl("\\.csv$", f, ignore.case = TRUE)]
  if (!length(f)) return(NULL)
  f[1]
}
# Lecture en texte des seules colonnes voulues (noms mis en capitales,
# colonnes absentes créées vides) ; l'identifiant ménage devient IDENT.
# Les tables irf de 2008 à 2011 contiennent quelques champs texte coupés par
# un saut de ligne nu (LF, les lignes finissant par CRLF) ou contenant un
# point-virgule : les sauts nus sont remplacés par une espace, et les rares
# lignes qui n'ont toujours pas le bon nombre de champs sont écartées.
lire <- function(f, cols) {
  h <- names(fread(f, nrows = 0))
  ident <- h[grepl("^ident[0-9]{2}$", h, ignore.case = TRUE)]
  sel <- h[toupper(h) %in% toupper(cols) | h %in% ident]
  brut <- readBin(f, "raw", file.size(f))
  nul <- brut == as.raw(0)
  if (any(nul)) { cat("   ", basename(f), ":", sum(nul), "octet(s) nul(s) remplacé(s)\n"); brut[nul] <- as.raw(32) }
  brut <- rawToChar(brut)
  source_lue <- f
  if (grepl("\r\n", substr(brut, 1, 1e5), fixed = TRUE)) {
    brut <- gsub("(?<!\r)\n", " ", brut, perl = TRUE, useBytes = TRUE)
    lignes <- strsplit(brut, "\r\n", fixed = TRUE, useBytes = TRUE)[[1]]
    sep <- if (grepl(";", lignes[1], fixed = TRUE)) ";" else ","
    n <- nchar(lignes, type = "bytes") -
      nchar(gsub(sep, "", lignes, fixed = TRUE, useBytes = TRUE), type = "bytes")
    ok <- n == n[1]
    if (any(!ok)) cat("   ", basename(f), ":", sum(!ok), "ligne(s) mal formée(s) écartée(s)\n")
    source_lue <- paste(lignes[ok & nzchar(lignes)], collapse = "\n")
  }
  if (any(nul) && identical(source_lue, f)) source_lue <- brut
  rm(brut)
  x <- if (identical(source_lue, f)) fread(f, select = sel, colClasses = "character", showProgress = FALSE,
                                           na.strings = c("", "NA"))
       else fread(text = source_lue, select = sel, colClasses = "character", showProgress = FALSE,
                  na.strings = c("", "NA"))
  setnames(x, toupper(names(x)))
  if (length(ident)) setnames(x, toupper(ident), "IDENT")
  for (v in setdiff(toupper(cols), names(x))) set(x, j = v, value = NA_character_)
  x
}
nombre <- function(x) { x <- suppressWarnings(as.numeric(x)); fifelse(is.na(x), 0, x) }

COLS_IND <- c("NOI", "NOINDIV", "LPR", "LPRM", "LPRL", "SEXE", "AG", "NAIA", "NAIM", "DATDEB", "NOICON",
              "NOIMER", "NOIPAR1", "NOIPAR2", "MATRI", "PACS", "ETAMATRI_Y_COMP", "DDIPL", "DIP7", "ACTEU", "SO",
              "RGA", "CONTRA", "SALTYP", "TPPRED", "RAISTP", "RABS")
REVENUS <- c("SALAIRES_I", "CHOMAGE_I", "RETRAITES_I", "PENS_INVALIDITE_I", "RAG_I", "RIC_I", "RNC_I",
             "CSG_ND_CRDS_SAL_I", "CSG_ND_CRDS_CHO_I", "CSG_ND_CRDS_RET_I", "CSG_ND_CRDS_INV_I",
             "CSG_ND_CRDS_RAG_I", "CSG_ND_CRDS_RIC_I", "CSG_ND_CRDS_RNC_I")
ACTIVITE <- c("SALAIRES_I", "RAG_I", "RIC_I", "RNC_I", "CSG_ND_CRDS_SAL_I", "CSG_ND_CRDS_RAG_I",
              "CSG_ND_CRDS_RIC_I", "CSG_ND_CRDS_RNC_I")
PRESTATIONS <- c("PREST_FAM_PETITE_ENFANCE", "PREST_FAM_AUTRES", "PREST_LOGEMENT", "PREST_PRECARITE_RMI",
                 "PREST_PRECARITE_RSA", "PREST_PRECARITE_HAND", "PREST_PRECARITE_VIEIL",
                 "PREST_AIDE_SOLIDARITE", "M_RSA_ACTM", "PPA", "GJ", "CEJ")
COLS_MEN <- c("WPRM", "CHAMP_CALCUL", "NB_UCI", "REVDISPM", "IRPP", "CS8CORPR", "CS8CORCJ", "LOGT", "REG",
              "TUR5", "TUU2010R", "TUU2020", "LOYER", PRESTATIONS)   # LOYER : 2014-2016 et 2018-2020

diplome4 <- function(ddipl, dip7) {
  d <- coalesce(ddipl, dip7); ancien <- !is.na(ddipl)
  factor(fcase(ancien & d %in% c("1", "3"), "Superieur", !ancien & d %in% c("1", "2", "3"), "Superieur",
               d == "4", "Bac", d == "5", "CAP-BEP", d %in% c("6", "7"), "Infra CAP",
               default = "Non renseigne"),
         levels = c("Bac", "Infra CAP", "CAP-BEP", "Superieur", "Non renseigne"))
}
activite <- function(x) factor(fcase(x == "1", "Emploi", x == "2", "Chomage", x == "3", "Inactif",
                                     default = "Non renseigne"),
                               levels = c("Emploi", "Chomage", "Inactif", "Non renseigne"))
emploi4 <- function(acteu, contra, saltyp, a) {
  temp <- if (a <= 2020) contra %in% c("2", "3", "4", "5") else saltyp %in% c("3", "4", "5", "6", "7")
  factor(fcase(acteu == "1" & temp, "Emploi temporaire", acteu == "1", "Emploi stable",
               acteu == "2", "Chomage", acteu == "3", "Inactivite", default = "Non renseigne"),
         levels = c("Emploi stable", "Emploi temporaire", "Chomage", "Inactivite", "Non renseigne"))
}
tp_famille <- function(raistp, a) raistp %in% (if (a <= 2012) "4" else if (a <= 2020) "5" else "3")
conge_parental <- function(rabs, a) rabs %in% (if (a <= 2020) "5" else "4")
# Statut d'occupation : statut consolidé LOGT quand il existe (2014-2016,
# 2018-2023), sinon SO de l'enquête Emploi (complet avant 2013, première
# interrogation seulement ensuite).
statut <- function(logt, so) {
  s <- coalesce(logt, so)
  factor(fcase(s == "1", "Accedant", s == "2", "Proprietaire", s == "3", "Locataire HLM",
               s %in% c("4", "5"), "Locataire prive", s %in% c("6", "7"), "Loge gratuitement",
               default = "Non renseigne"),
         levels = c("Locataire prive", "Accedant", "Proprietaire", "Locataire HLM",
                    "Loge gratuitement", "Non renseigne"))
}
# Taille d'unité urbaine en 5 postes : TUR5 (jusqu'en 2012) et TUU2010R
# (2013-2020) ont les mêmes codes ; TUU2020 (2021-2023) est regroupé.
taille_uu <- function(tur5, tuu2010r, tuu2020) {
  t <- coalesce(tur5, tuu2010r)
  t <- fifelse(is.na(t), fcase(tuu2020 == "0", "1", tuu2020 %in% c("1", "2", "3"), "2",
                               tuu2020 %in% c("4", "5", "6"), "3", tuu2020 == "7", "4",
                               tuu2020 == "8", "5"), t)
  factor(fcase(t == "1", "Rural", t == "2", "Moins de 20 000", t == "3", "20 000 a 200 000",
               t == "4", "200 000 et plus", t == "5", "Agglomeration parisienne", default = "Non renseigne"),
         levels = c("Rural", "Moins de 20 000", "20 000 a 200 000", "200 000 et plus",
                    "Agglomeration parisienne", "Non renseigne"))
}
# Régions : anciennes régions (codes 11 à 94) regroupées en régions de 2016
REGION_2016 <- c("11" = "Ile-de-France", "21" = "Grand Est", "41" = "Grand Est", "42" = "Grand Est",
                 "22" = "Hauts-de-France", "31" = "Hauts-de-France", "23" = "Normandie", "25" = "Normandie",
                 "24" = "Centre-Val de Loire", "26" = "Bourgogne-Franche-Comte", "43" = "Bourgogne-Franche-Comte",
                 "52" = "Pays de la Loire", "53" = "Bretagne", "54" = "Nouvelle-Aquitaine",
                 "72" = "Nouvelle-Aquitaine", "74" = "Nouvelle-Aquitaine", "73" = "Occitanie", "91" = "Occitanie",
                 "82" = "Auvergne-Rhone-Alpes", "83" = "Auvergne-Rhone-Alpes",
                 "93" = "Provence-Alpes-Cote d'Azur", "94" = "Corse",
                 "27" = "Bourgogne-Franche-Comte", "28" = "Normandie", "32" = "Hauts-de-France",
                 "44" = "Grand Est", "75" = "Nouvelle-Aquitaine", "76" = "Occitanie",
                 "84" = "Auvergne-Rhone-Alpes")

extraire <- function(an) {
  t0 <- Sys.time(); a <- as.integer(an); yy <- substr(an, 3, 4)
  ancien <- a <= 2020
  f_ind <- fichier(an, paste0("^fpr_indiv_", an, ".*\\.csv$"))
  f_men <- fichier(an, paste0("^fpr_menage_", an, ".*\\.csv$"))
  if (ancien) {
    eec <- lire(fichier(an, paste0("^fpr_irf", yy, "e", yy, "t4\\.csv$")), COLS_IND)
    fis <- lire(f_ind, c("NOINDIV", REVENUS))
    eec <- merge(eec, fis[, !"IDENT"], by = "NOINDIV", all.x = TRUE)
    geo <- c("SO", "REG", "TUR5", "TUU2010R")
    mrf <- lire(fichier(an, paste0("^fpr_mrf", yy, "e", yy, "t4\\.csv$")), geo)
    men <- lire(f_men, c(COLS_MEN, "SO"))
    men <- merge(men, mrf, by = "IDENT", all.x = TRUE, suffixes = c("", ".mrf"))
    for (v in geo) set(men, j = v, value = fcoalesce(men[[paste0(v, ".mrf")]], men[[v]]))
    men[, paste0(geo, ".mrf") := NULL]
  } else {
    eec <- lire(f_ind, c(COLS_IND, REVENUS))
    men <- lire(f_men, COLS_MEN)
    men <- merge(men, eec[LPRL == "1", .(IDENT, SO)], by = "IDENT", all.x = TRUE)  # SO individuel en 2023
  }
  men[, `:=`(poids = nombre(WPRM), champ = CHAMP_CALCUL == "1")]

  # Lien à la personne de référence : LPR (jusqu'en 2012), LPRM ensuite ; à partir de
  # 2021, le ménage de l'ERFS est le logement (un identifiant par logement, qui peut
  # abriter plusieurs ménages de l'enquête Emploi) : lien à la personne de
  # référence du logement, LPRL.
  eec[, lien := coalesce(LPRL, LPRM, LPR)]
  eec[, `:=`(age = as.integer(AG), naia = as.integer(NAIA), naim = suppressWarnings(as.integer(NAIM)),
             an_ref = as.integer(substr(DATDEB, 1, 4)), mois_ref = as.integer(substr(DATDEB, 5, 6)))]
  eec[naim > 12 | naim < 1, naim := NA_integer_]
  eec[, `:=`(am = naia * 12L + naim, datref = an_ref * 12L + mois_ref)]
  eec[, mois_depuis := (an_ref * 12L + mois_ref) - (naia * 12L + naim)]
  eec[, nouveau_ne := lien == "3" & fifelse(is.na(mois_depuis), age == 0, mois_depuis >= -1 & mois_depuis <= 11)]
  eec[, `:=`(noi = as.integer(NOI), par1 = as.integer(coalesce(NOIMER, NOIPAR1)), par2 = as.integer(NOIPAR2))]

  # Couples : personne de référence et conjoint de sexe différent
  pc <- eec[lien %in% c("1", "2")]
  pc <- pc[, if (.N == 2 && sum(SEXE == "2") == 1) .SD, by = IDENT]
  revenu_imp <- function(d, vars) Reduce(`+`, lapply(intersect(vars, names(d)), function(v) pmax(nombre(d[[v]]), 0)))
  pc[, `:=`(rev_imp = revenu_imp(.SD, REVENUS), rev_act = revenu_imp(.SD, ACTIVITE))]
  pc[, conj := fcase(MATRI == "2" | ETAMATRI_Y_COMP == "1", "marie",
                     PACS == "1" | ETAMATRI_Y_COMP == "2", "pacse",
                     is.na(MATRI) & (is.na(ETAMATRI_Y_COMP) | ETAMATRI_Y_COMP == "99"), "inconnu",
                     default = "celibataire")]
  f <- pc[SEXE == "2", .(IDENT, noi_femme = noi, lien_femme = lien, age_femme = age, conj_f = conj,
                         dipl_femme = diplome4(DDIPL, DIP7), act_femme = activite(ACTEU),
                         rev_femme = rev_imp, act_rev_femme = rev_act,
                         naia_femme = naia, naim_femme = naim, rga = RGA, datref,
                         emploi_femme = emploi4(ACTEU, CONTRA, SALTYP, a), tp_femme = TPPRED %in% "2",
                         tp_fam_femme = tp_famille(RAISTP, a), cpar_femme = conge_parental(RABS, a),
                         cmat_femme = RABS %in% "3")]
  h <- pc[SEXE == "1", .(IDENT, age_homme = age, conj_h = conj,
                         dipl_homme = diplome4(DDIPL, DIP7), act_homme = activite(ACTEU),
                         rev_homme = rev_imp, act_rev_homme = rev_act,
                         naia_homme = naia, naim_homme = naim,
                         emploi_homme = emploi4(ACTEU, CONTRA, SALTYP, a), tp_homme = TPPRED %in% "2",
                         tp_fam_homme = tp_famille(RAISTP, a), cpar_homme = conge_parental(RABS, a),
                         cmat_homme = RABS %in% "3")]
  cp <- merge(f, h, by = "IDENT")[age_femme >= 15 & age_femme <= 49]
  cp[, conj := fcase(conj_f == "marie" | conj_h == "marie", "marie",
                     conj_f == "pacse" | conj_h == "pacse", "pacse",
                     conj_f == "inconnu" & conj_h == "inconnu", "inconnu", default = "celibataire")]

  # Enfants de la personne de référence ou de son conjoint
  enf <- eec[lien == "3" & IDENT %in% cp$IDENT & !is.na(age) & age <= 20]
  enf <- merge(enf, cp[, .(IDENT, noi_femme)], by = "IDENT")
  nn <- enf[nouveau_ne == TRUE, .(n_naiss = .N, naiss_mere = any((is.na(par1) & is.na(par2)) |
                                                                 par1 %in% noi_femme | par2 %in% noi_femme),
                                  naiss_am = suppressWarnings(max(as.numeric(am), na.rm = TRUE))),
            by = IDENT]
  av <- enf[nouveau_ne == FALSE][order(IDENT, age),
            .(nb_enf_avant = .N, benjamin = min(age), ages = paste(age, collapse = ";"),
              benj_am = suppressWarnings(max(as.numeric(am), na.rm = TRUE))), by = IDENT]
  nn[!is.finite(naiss_am), naiss_am := NA_real_]
  av[!is.finite(benj_am), benj_am := NA_real_]
  cp <- merge(cp, nn, by = "IDENT", all.x = TRUE)
  cp <- merge(cp, av, by = "IDENT", all.x = TRUE)
  cp[, `:=`(n_naiss = fcoalesce(n_naiss, 0L), nb_enf_avant = fcoalesce(nb_enf_avant, 0L),
            ages = fcoalesce(ages, ""))]
  cp[, naiss01 := as.integer(n_naiss > 0)]

  # Ménage : poids, prestations, niveau de vie hors prestations avant la naissance
  cp <- merge(cp, men, by = "IDENT")[champ == TRUE & poids > 0]
  prest <- intersect(PRESTATIONS, names(cp))
  cp[, prestations := Reduce(`+`, lapply(prest, function(v) nombre(cp[[v]])))]
  cp[, `:=`(prest_pe = nombre(PREST_FAM_PETITE_ENFANCE), prest_autres = nombre(PREST_FAM_AUTRES),
            revdisp = nombre(REVDISPM), irpp = nombre(IRPP),
            # Montants observés, pour contrôler la simulation du script 64 ; loyer mensuel
            prest_logement = nombre(PREST_LOGEMENT),
            prest_rsa = nombre(PREST_PRECARITE_RMI) + nombre(PREST_PRECARITE_RSA) + nombre(M_RSA_ACTM),
            prest_ppa = nombre(PPA), loyer = suppressWarnings(as.numeric(sub(",", ".", LOYER, fixed = TRUE))),
            uc_avant = nombre(NB_UCI) - 0.3 * n_naiss)]
  cp[, nv_hp := (revdisp - prestations) / pmax(uc_avant, 1)]
  cp[, `:=`(cs_femme = fifelse(lien_femme == "1", CS8CORPR, CS8CORCJ),
            cs_homme = fifelse(lien_femme == "1", CS8CORCJ, CS8CORPR),
            statut = statut(LOGT, SO), tuu = taille_uu(TUR5, TUU2010R, TUU2020),
            region = factor(fcoalesce(unname(REGION_2016[REG]), "Non renseigne")))]
  out <- cp[, .(annee = a, ident = IDENT, poids, age_femme, age_homme, naiss01, n_naiss, naiss_mere,
                nb_enf_avant, benjamin, ages, conj, rev_femme, rev_homme, act_rev_femme, act_rev_homme,
                dipl_femme, dipl_homme, act_femme, act_homme, cs_femme, cs_homme, statut, tuu, region,
                prest_pe, prest_autres, prestations, revdisp, irpp, uc_avant, nv_hp,
                prest_logement, prest_rsa, prest_ppa, loyer,
                emploi_femme, emploi_homme, tp_femme, tp_homme, tp_fam_femme, tp_fam_homme,
                cpar_femme, cpar_homme, cmat_femme, cmat_homme,
                rga, reg_code = REG, naia_femme, naim_femme, naia_homme, naim_homme,
                datref, naiss_am, benj_am)]
  cat(an, ":", nrow(out), "couples,", sum(out$naiss01), "naissances (",
      round(100 * weighted.mean(out$naiss01, out$poids), 2), "% pondéré ), lu en",
      round(difftime(Sys.time(), t0, units = "secs")), "s\n")
  out
}

couples <- rbindlist(lapply(names(ERFS_LIL), extraire))
stopifnot(!anyDuplicated(couples[, .(annee, ident)]))
saveRDS(couples, file.path(DIR_EXTRAIT, "couples_ERFS.rds"))

# Contrôles
cat("\nNaissances dont la mère n'est pas la femme du couple :",
    sum(couples$naiss01 == 1 & !couples$naiss_mere, na.rm = TRUE), "\n")
print(couples[, .(couples = .N, naissances = sum(naiss01), taux_pct = round(100 * weighted.mean(naiss01, poids), 2),
                  maries_pct = round(100 * weighted.mean(conj == "marie", poids), 1),
                  pacses_pct = round(100 * weighted.mean(conj == "pacse", poids), 1),
                  conj_inconnu_pct = round(100 * weighted.mean(conj == "inconnu", poids), 1),
                  mere_autre = sum(naiss01 == 1 & !naiss_mere, na.rm = TRUE),
                  jumeaux = sum(n_naiss > 1),
                  statut_nr_pct = round(100 * weighted.mean(statut == "Non renseigne", poids), 1),
                  tuu_nr_pct = round(100 * weighted.mean(tuu == "Non renseigne", poids), 1),
                  region_nr_pct = round(100 * weighted.mean(region == "Non renseigne", poids), 1),
                  rang1_pct = round(100 * weighted.mean(nb_enf_avant == 0, poids), 1)), by = annee])
})

# ════════════════════════════════════════════════════════════════════════════
#  P06 · ERFS : politique familiale et naissances
#  Script d'origine : R/57_erfs_politique_familiale.R (et R/57_erfs_preparation.R)
#  Période SRCV : sans objet
#  Rôle : Note ERFS, bilan 3.7, diaporama, synthèse ; part de la baisse reprise par la décomposition
#         du fichier 3. OpenFisca (R/57_gain_enfant_erfs.py, ~80 min) seulement si le cache manque.
# ════════════════════════════════════════════════════════════════════════════
section("P06", "ERFS : politique familiale et naissances", {
# ============================================================================
#  ERFS — 57. Politique familiale et naissances dans l'ERFS, 2005-2023
# ----------------------------------------------------------------------------
#  Reprend la démarche des scripts 38 et 50 (SRCV) sur l'ERFS (extraction :
#  script 56) : 16 000 naissances au lieu de 1 519 dans SRCV en 2014-2025, et
#  une série annuelle qui commence huit ans avant les réformes.
#
#  1. Gain d'un enfant supplémentaire simulé par OpenFisca (local, script
#     57_gain_enfant_erfs.py) : allocations familiales, complément familial,
#     allocation de base et prime de naissance de la PAJE, impôt sur le revenu
#     (quotient familial). Revenus imposables de chaque conjoint, statut
#     conjugal observé (inconnu en 2021-2023 pour 16 % des couples : déclaration
#     commune supposée), âges des enfants déjà nés. Gains calculés sous le
#     barème de l'année (`gain`), sous le barème FIXE de 2014 en euros
#     constants (`gain_ref`), et sous les barèmes 2013, 2016, 2017 et 2019.
#  2. Contrôle de la simulation : prestations familiales et impôt simulés
#     contre les montants que l'ERFS tient des sources fiscales et sociales.
#  3. Modèles de gain : naissance ~ gain + gain_ref + contrôles + effets fixes
#     (FE, R/57_erfs_preparation.R), dont année x décile de niveau de vie x
#     nombre d'enfants x âge de la femme. À barème fixe, la
#     dépendance du gain au revenu et à la famille passe par `gain_ref` ;
#     l'effet de `gain` n'est identifié que par les changements de barème
#     (instruments simulés, Currie et Gruber, 1996). Gain en euros, ou en % du
#     revenu du ménage hors prestations (gain relatif). Modèle linéaire de
#     probabilité pondéré ; erreur-type : la plus grande de la robuste et de
#     la groupée par décile x nombre d'enfants ; probit en contrôle.
#     Comparaison avec les effets d'année communs (ancienne référence) et les
#     spécifications intermédiaires : bloc « Effets temporels ».
#  4. Étude d'événement : exposition de chaque couple aux réformes 2013-2018
#     (abaissement du plafond du quotient familial, PAJE 2014, modulation des
#     allocations familiales en 2015, PAJE 2018) = gain sous le barème 2019
#     moins gain sous le barème 2013, à son revenu. Croisée avec l'année,
#     référence 2012 : les années 2005-2011 servent de placebo.
#  5. Part de la baisse de la fécondité 2014-2023 imputable au barème.
#  6. Classes moyennes : quartiles 2 et 3 de niveau de vie.
#
#  ⚠️ L'ERFS donne les revenus de l'année de l'enquête, celle de la naissance :
#     un congé parental les fait baisser. Cela touche `gain` et `gain_ref` de la
#     même façon ; l'écart entre les deux, qui identifie l'effet, ne tient
#     qu'au barème. Services (crèche), complément de mode de garde et
#     PreParE exclus, comme dans SRCV.
#  Sorties : Output/gain_enfant_erfs.csv (simulations, réutilisées d'un
#            passage à l'autre), Output/erfs_politique_familiale.csv
# ============================================================================

bloc_57_preparation()   # §0 Données et §1 simulation OpenFisca

# ── §2 La simulation face aux montants observés ────────────────────────────
#  Situation observée : avec le nouveau-né s'il y a eu naissance. Prestations
#  observées plus larges que la simulation : allocation de rentrée scolaire,
#  AEEH, ASF dans « autres » ; PreParE dans « petite enfance ». Impôt simulé
#  sur les seuls revenus d'activité et de remplacement.
controle <- df %>%
  mutate(af_cf_sim = af_sans + cf_sans + naiss01 * (af + cf),
         paje_sim  = paje_base_sans + paje_naissance_sans + naiss01 * (paje_base + paje_naissance),
         ir_sim    = -(ir_sans + naiss01 * ir)) %>%
  group_by(annee) %>%
  summarise(af_cf_simule = pond(af_cf_sim, poids), autres_pf_observe = pond(prest_autres_reel, poids),
            correlation_af_cf = cov.wt(cbind(af_cf_sim, prest_autres_reel), poids, cor = TRUE)$cor[1, 2],
            paje_simulee = pond(paje_sim, poids), petite_enfance_observe = pond(prest_pe_reel, poids),
            ir_simule = pond(ir_sim, poids), irpp_observe = pond(irpp_reel, poids),
            correlation_ir = cov.wt(cbind(ir_sim, irpp_reel), poids, cor = TRUE)$cor[1, 2], .groups = "drop")
cat("\nSimulation et montants observés (€ de 2023 par couple et par an) :\n")
print(as.data.frame(controle %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §3 Le gain d'un enfant par année ───────────────────────────────────────
gains_annee <- df %>% group_by(annee) %>%
  summarise(couples = n(), naissances = sum(naiss01), taux_pct = 100 * pond(naiss01, poids),
            gain = pond(gain, poids), af = pond(af, poids), cf = pond(cf, poids),
            paje_base = pond(paje_base, poids), prime = pond(paje_naissance, poids),
            quotient_familial = pond(ir, poids), gain_bareme_2014 = 1000 * pond(gain_ref_1k, poids),
            exposition_reformes = 1000 * pond(expo_1k, poids),
            part_perdants_pct = 100 * pond(expo_1k < -0.1, poids), .groups = "drop")
gains_rang <- df %>% group_by(annee, rang3) %>%
  summarise(gain = pond(gain, poids), gain_bareme_2014 = 1000 * pond(gain_ref_1k, poids), .groups = "drop")
cat("\nGain d'un enfant supplémentaire (€ de 2023 par an) :\n")
print(as.data.frame(gains_annee %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §4 Modèles de gain ─────────────────────────────────────────────────────
CTRL <- "nv_10k + I(nv_10k^2)"   # FE : R/57_erfs_preparation.R
PERIODES <- list("2005-2023" = 2005:2023, "2014-2023" = 2014:2023, "2005-2019" = 2005:2019)
ECHANTILLONS <- list("Ensemble" = function(d) d, "1er enfant" = function(d) filter(d, rang3 == "1er enfant"),
                     "2e enfant" = function(d) filter(d, rang3 == "2e enfant"),
                     "3e enfant ou plus" = function(d) filter(d, rang3 == "3e enfant ou plus"),
                     "Rang 2 et plus" = function(d) filter(d, rang3 != "1er enfant"))
#  Gain relatif : effet d'un gain égal à 1 % du revenu (gain_moyen en % du revenu)
MESURES <- list("Gain et gain a bareme fixe" = c("gain_1k", "gain_ref_1k"),
                "Gain relatif (% du revenu)" = c("gain_rel", "gain_rel_ref"),
                "Gain seul (effet de structure)" = "gain_1k")
formule <- function(vars, fe = FE, extra = "")
  as.formula(paste("naiss01 ~", paste(vars, collapse = " + "), "+", CTRL, extra, "|", fe))
#  Erreur-type retenue : la plus grande de la robuste et de la groupée (décile x enfants)
se_prudente <- function(m, v) max(se(m)[[v]], se(m, vcov = ~groupe)[[v]])
modele_gain <- function(d, vars, fe = FE) {
  m <- feols(formule(vars, fe), data = d, weights = ~poids, vcov = "hetero")
  b <- unname(coef(m)[vars[1]]); s <- se_prudente(m, vars[1])
  taux <- pond(d$naiss01, d$poids)
  g <- pond(d[[vars[1]]], d$poids) * if (grepl("_1k$", vars[1])) 1000 else 1
  tibble(effet_pts = 100 * b, se = 100 * s, se_robuste = 100 * se(m)[[vars[1]]], p = 2 * pnorm(-abs(b / s)),
         mde_pts = 2.8 * 100 * s, n = nobs(m), naissances = sum(d$naiss01), taux_pct = 100 * taux,
         gain_moyen = g, elasticite = b / taux * g / if (grepl("_1k$", vars[1])) 1000 else 1)
}
gains_modeles <- imap_dfr(PERIODES, function(ans, per) imap_dfr(MESURES, function(vars, mes)
  imap_dfr(ECHANTILLONS, function(fe, ech)
    modele_gain(fe(filter(df, annee %in% ans)), vars) %>%
      mutate(periode = per, mesure = mes, echantillon = ech, .before = 1))))
cat("\nEffet de 1 000 € de gain annuel sur la probabilité de naissance (points) :\n")
print(as.data.frame(gains_modeles %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# Probit en contrôle (ensemble) : effet marginal moyen = densité moyenne × coefficient
probit <- imap_dfr(PERIODES[1:2], function(ans, per) {
  d <- filter(df, annee %in% ans)
  m <- feglm(formule(c("gain_1k", "gain_ref_1k")), data = d, weights = ~poids, vcov = "hetero",
             family = binomial(link = "probit"))
  dens <- pond(dnorm(m$linear.predictors), d$poids[obs(m)])
  tibble(periode = per, ame_pts = 100 * dens * coef(m)[["gain_1k"]], se = 100 * dens * se(m)[["gain_1k"]],
         p = pvalue(m)[["gain_1k"]], n = nobs(m))
})
cat("\nProbit, effet marginal moyen (points pour 1 000 €) :\n"); print(as.data.frame(probit), row.names = FALSE)

# ── §5 Étude d'événement : exposition aux réformes 2013-2018 ───────────────
#  expo = gain sous le barème 2019 - gain sous le barème 2013 (k€ de 2023),
#  négative pour les couples qui perdent. Coefficient de expo année par
#  année, relativement à 2012 ; gain_ref en contrôle. Variante : effets
#  d'année communs (ancienne référence). Erreurs-types robustes : avec 50
#  grappes, la matrice groupée n'est pas définie positive et ses tests joints
#  (7 à 11 coefficients) rejettent à tort, y compris après les réformes.
evenement <- function(d, expo, fe = FE, ref = "gain_ref_1k") {
  m <- feols(as.formula(paste0("naiss01 ~ i(annee, ", expo, ", ref = 2012) + ", expo, " + ", ref, " + ",
                               CTRL, " | ", fe)), data = d, weights = ~poids, vcov = "hetero")
  ct <- as.data.frame(coeftable(m))
  # Tests joints : années placebo (2005-2011) et années des réformes et après (2013-2023)
  joint <- function(ans) wald(m, keep = paste0("^annee::(", paste(ans, collapse = "|"), "):"), print = FALSE)$p
  ct %>% rownames_to_column("terme") %>% filter(grepl("^annee::", terme)) %>%
    transmute(annee = as.integer(sub("^annee::([0-9]{4}):.*$", "\\1", terme)),
              coef_pts = 100 * Estimate, se = 100 * `Std. Error`, p = `Pr(>|t|)`, n = nobs(m)) %>%
    bind_rows(tibble(annee = 2012L, coef_pts = 0, se = 0, p = NA_real_, n = nobs(m))) %>% arrange(annee) %>%
    mutate(p_joint_2005_2011 = joint(2005:2011), p_joint_2013_2023 = joint(2013:2023))
}
SPECS_EV <- list("Reference" = FE, "Effets d'annee communs" = FE_COMMUNS)
EXPOS <- c("Reformes 2013-2018" = "expo_1k", "Reformes 2014-2015" = "expo1415_1k", "Reforme 2018" = "expo18_1k")
etude_evenement <- bind_rows(
  imap_dfr(SPECS_EV, function(fe, spec) imap_dfr(ECHANTILLONS[c("Ensemble", "1er enfant", "Rang 2 et plus")],
    ~ evenement(.x(df), "expo_1k", fe) %>% mutate(exposition = "Reformes 2013-2018", specification = spec,
                                                 echantillon = .y, .before = 1))),
  imap_dfr(EXPOS[-1], ~ evenement(df, .x) %>% mutate(exposition = .y, specification = "Reference",
                                                    echantillon = "Ensemble", .before = 1)))
cat("\nÉtude d'événement : effet de 1 000 € d'exposition, par année, relativement à 2012 (points) :\n")
print(as.data.frame(etude_evenement %>% filter(exposition == "Reformes 2013-2018") %>%
                      mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# Différence de différences : avant (2005-2012) / après (2014-2017, 2018-2023)
did <- function(d, fe = FE) {
  d <- d %>% filter(annee != 2013) %>%
    mutate(apres_14_17 = as.integer(annee %in% 2014:2017), apres_18_23 = as.integer(annee >= 2018))
  m <- feols(as.formula(paste("naiss01 ~ expo_1k:apres_14_17 + expo_1k:apres_18_23 + expo_1k + gain_ref_1k +",
                              CTRL, "|", fe)), data = d, weights = ~poids, vcov = "hetero")
  map_dfr(c("expo_1k:apres_14_17", "expo_1k:apres_18_23"), function(t) {
    b <- coef(m)[[t]]; s <- se_prudente(m, t)
    tibble(terme = t, coef_pts = 100 * b, se = 100 * s, p = 2 * pnorm(-abs(b / s)), n = nobs(m))
  })
}
#  Placebo à un coefficient (fiable avec 50 grappes) : sur 2005-2012 seulement,
#  exposition x 2005-2008, référence 2009-2012 ; erreur-type prudente.
placebo <- function(d, expo, fe = FE, ref = "gain_ref_1k") {
  x <- filter(d, annee <= 2012) %>% mutate(p0508 = as.integer(annee <= 2008))
  m <- feols(as.formula(paste0("naiss01 ~ ", expo, ":p0508 + ", expo, " + ", ref, " + ", CTRL, " | ", fe)),
             data = x, weights = ~poids, vcov = "hetero")
  t <- paste0(expo, ":p0508"); b <- coef(m)[[t]]; s <- se_prudente(m, t)
  tibble(placebo_pts = 100 * b, placebo_se = 100 * s, placebo_p = 2 * pnorm(-abs(b / s)))
}
diff_diff <- imap_dfr(SPECS_EV, function(fe, spec) imap_dfr(ECHANTILLONS[c("Ensemble", "1er enfant", "Rang 2 et plus")],
  ~ did(.x(df), fe) %>% mutate(specification = spec, echantillon = .y, .before = 1)))
cat("\nDifférence de différences (exposition × période, référence 2005-2012, points pour 1 000 €) :\n")
print(as.data.frame(diff_diff %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §6 Part de la baisse de la fécondité 2014-2023 ─────────────────────────
#  Les couples de 2023 reçoivent le gain du barème 2014 (gain_ref inchangé) :
#  hausse relative de leur natalité = effet × écart de gain moyen / taux.
#  Rapportée au recul de l'ICF (2,00 -> 1,68) et à celui du taux de naissance
#  des couples de l'ERFS. Effet commun ou par rang, estimé sur 2014-2023 (la
#  période des réformes et de la baisse) ou sur 2005-2023 (plus précis) : la
#  part en dépend nettement, d'où les deux. Gain en euros et gain relatif (le
#  recul est alors mesuré en % du revenu : `ecart_mesure`).
d23 <- filter(df, annee == 2023); d14 <- filter(df, annee == 2014)
baisse_icf <- ICF_2023 / ICF_2014 - 1
baisse_couples <- pond(d23$naiss01, d23$poids) / pond(d14$naiss01, d14$poids) - 1
part <- function(d_est, d_cf, vars = MESURES[[1]], fe = FE) {
  m <- feols(formule(vars, fe), data = d_est, weights = ~poids, vcov = "hetero")
  b <- coef(m)[[vars[1]]]; s <- se_prudente(m, vars[1])
  dg <- pond(d_cf[[vars[2]]] - d_cf[[vars[1]]], d_cf$poids); p0 <- pond(d_cf$naiss01, d_cf$poids)
  tibble(ecart_gain_euros = 1000 * pond(d_cf$gain_ref_1k - d_cf$gain_1k, d_cf$poids), ecart_mesure = dg,
         effet_pts = 100 * b, se_pts = 100 * s, hausse_relative_pct = 100 * b * dg / p0,
         se_rel = 100 * s * dg / p0, naissances_2023 = sum(d_cf$poids * d_cf$naiss01))
}
part_periode <- function(ans, vars) {
  d_est <- filter(df, annee %in% ans)
  par_rang <- imap_dfr(ECHANTILLONS[c("1er enfant", "2e enfant", "3e enfant ou plus")],
                       ~ part(.x(d_est), .x(d23), vars) %>% mutate(rang = .y, .before = 1))
  w <- par_rang$naissances_2023 / sum(par_rang$naissances_2023)
  bind_rows(
    part(d_est, d23, vars) %>% mutate(rang = "Ensemble, effet commun", .before = 1),
    par_rang,
    tibble(rang = "Ensemble, effets par rang", ecart_gain_euros = sum(w * par_rang$ecart_gain_euros),
           effet_pts = NA_real_, hausse_relative_pct = sum(w * par_rang$hausse_relative_pct),
           se_rel = sqrt(sum((w * par_rang$se_rel)^2)), naissances_2023 = sum(par_rang$naissances_2023)))
}
part_baisse <- imap_dfr(MESURES[1:2], function(vars, mes) imap_dfr(PERIODES[c("2014-2023", "2005-2023")],
                        ~ part_periode(.x, vars) %>% mutate(mesure = mes, estimation = .y, .before = 1))) %>%
  mutate(part_baisse_icf_pct = hausse_relative_pct / -baisse_icf,
         ic_bas = (hausse_relative_pct - 1.96 * se_rel) / -baisse_icf,
         ic_haut = (hausse_relative_pct + 1.96 * se_rel) / -baisse_icf,
         part_baisse_couples_pct = hausse_relative_pct / -baisse_couples)
cat("\nPart de la baisse 2014-2023 imputable au barème (ICF", ICF_2014, "->", ICF_2023,
    "; taux des couples ERFS", round(100 * baisse_couples, 1), "%) :\n")
print(as.data.frame(part_baisse %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §6 bis Effets temporels : pourquoi la référence a changé ───────────────
#  Des effets d'année communs aux effets d'année par groupe : effet du gain,
#  part de la baisse (effet commun, ensemble) et deux placebos, en euros et
#  en relatif : années 2005-2011 conjointement nulles dans l'étude
#  d'événement (erreurs robustes), et exposition x 2005-2008 sur 2005-2012.
SPECS_T <- c("Effets d'annee communs" = FE_COMMUNS,
             "+ annee x decile x nombre d'enfants" = paste(FE_COMMUNS, "+ annee^d_nv^nb_enf"),
             "+ annee x age de la femme" = paste(FE_COMMUNS, "+ annee^d_nv^nb_enf + annee^age_cl"),
             "+ annee x age x nombre d'enfants" = paste(FE_COMMUNS, "+ annee^d_nv^nb_enf + annee^age_cl^nb_enf"),
             "Annee x decile x nombre d'enfants x age (reference)" = FE,
             "+ annee x chacun des controles" = paste(FE, "+ annee^dipl_femme + annee^dipl_homme + annee^act_homme",
                                                      "+ annee^conj + annee^statut + annee^tuu + annee^region",
                                                      "+ annee^benjamin_cl + annee^age_h_cl"))
EXPO_MESURE <- c("Gain et gain a bareme fixe" = "expo_1k", "Gain relatif (% du revenu)" = "expo_rel")
effets_temporels <- imap_dfr(SPECS_T, function(fe, spec) imap_dfr(MESURES[1:2], function(vars, mes) {
  p_joint <- evenement(df, EXPO_MESURE[[mes]], fe, ref = vars[2])$p_joint_2005_2011[1]
  pl <- placebo(df, EXPO_MESURE[[mes]], fe, ref = vars[2])
  imap_dfr(PERIODES[1:2], function(ans, per)
    part(filter(df, annee %in% ans), d23, vars, fe) %>%
      transmute(periode = per, effet_pts, se = se_pts, p = 2 * pnorm(-abs(effet_pts / se_pts)),
                part_baisse_icf_pct = hausse_relative_pct / -baisse_icf,
                ic_bas = (hausse_relative_pct - 1.96 * se_rel) / -baisse_icf,
                ic_haut = (hausse_relative_pct + 1.96 * se_rel) / -baisse_icf)) %>%
    mutate(specification = spec, mesure = mes, p_placebo_2005_2011 = p_joint, pl, .before = 1)
}))
cat("\nEffets temporels : effet du gain, part de la baisse et placebo :\n")
print(as.data.frame(effets_temporels %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §7 Classes moyennes : quartiles 2 et 3 ─────────────────────────────────
GROUPES_Q <- list("Q2 et Q3" = c("Q2", "Q3"), "Q1 et Q4" = c("Q1", "Q4"), "Q1" = "Q1", "Q2" = "Q2",
                  "Q3" = "Q3", "Q4" = "Q4")
quartiles_modeles <- imap_dfr(PERIODES[1:2], function(ans, per) imap_dfr(GROUPES_Q, function(qs, gq)
  imap_dfr(ECHANTILLONS[c("Ensemble", "1er enfant", "Rang 2 et plus")], function(fe, ech)
    modele_gain(fe(filter(df, annee %in% ans, q_nv %in% qs)), c("gain_1k", "gain_ref_1k")) %>%
      mutate(periode = per, quartiles = gq, echantillon = ech, .before = 1))))
ecart_q <- imap_dfr(PERIODES[1:2], function(ans, per) {
  d <- filter(df, annee %in% ans) %>% mutate(classes_moy = as.integer(q_nv %in% c("Q2", "Q3")))
  m <- feols(formule(c("gain_1k * classes_moy", "gain_ref_1k * classes_moy")), data = d,
             weights = ~poids, vcov = "hetero")
  b <- coef(m)[["gain_1k:classes_moy"]]; s <- se_prudente(m, "gain_1k:classes_moy")
  tibble(periode = per, terme = "gain_1k:classes_moy", coef_pts = 100 * b, se = 100 * s, p = 2 * pnorm(-abs(b / s)))
})
recul_q <- d23 %>% group_by(q_nv) %>%
  summarise(recul_gain_euros = 1000 * pond(gain_ref_1k - gain_1k, poids),
            recul_gain_pct_revenu = pond(gain_rel_ref - gain_rel, poids), .groups = "drop")
#  Report des naissances : recul du taux de naissance (2012-2014 -> 2021-2023) et
#  recul du gain dû au barème (couples de 2023), par âge de la femme
recul_age <- df %>% filter(annee %in% c(2012:2014, 2021:2023)) %>%
  mutate(per = if_else(annee <= 2014, "taux_2012_2014", "taux_2021_2023")) %>%
  group_by(age_cl, per) %>% summarise(taux = 100 * pond(naiss01, poids), .groups = "drop") %>%
  pivot_wider(names_from = per, values_from = taux) %>%
  mutate(evolution_taux_pct = 100 * (taux_2021_2023 / taux_2012_2014 - 1)) %>%
  left_join(d23 %>% group_by(age_cl) %>%
              summarise(recul_gain_euros = 1000 * pond(gain_ref_1k - gain_1k, poids),
                        revenu_menage_keur = pond(rev_men, poids) / 1000,
                        recul_gain_pct_revenu = pond(gain_rel_ref - gain_rel, poids), .groups = "drop"),
            by = "age_cl") %>%
  mutate(age_cl = as.character(age_cl))
cat("\nPar âge de la femme : évolution du taux de naissance et recul du gain dû au barème :\n")
print(as.data.frame(recul_age %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)
cat("\nPar quartile de niveau de vie : effet de 1 000 € (points) :\n")
print(as.data.frame(quartiles_modeles %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)
cat("\nÉcart d'effet Q2-Q3 / Q1-Q4 :\n"); print(as.data.frame(ecart_q), row.names = FALSE)
cat("\nRecul du gain entre les barèmes 2014 et 2023, couples de 2023 (€ de 2023) :\n"); print(as.data.frame(recul_q))

ecrire(bind_rows(controle %>% mutate(bloc = "Simulation et montants observes", .before = 1),
                 gains_annee %>% mutate(bloc = "Gain par annee", .before = 1),
                 gains_rang %>% mutate(bloc = "Gain par annee et rang", .before = 1),
                 gains_modeles %>% mutate(bloc = "Modeles de gain", .before = 1),
                 probit %>% mutate(bloc = "Probit", .before = 1),
                 etude_evenement %>% mutate(bloc = "Etude d'evenement", .before = 1),
                 diff_diff %>% mutate(bloc = "Difference de differences", .before = 1),
                 part_baisse %>% mutate(bloc = "Part de la baisse 2014-2023", .before = 1),
                 effets_temporels %>% mutate(bloc = "Effets temporels", .before = 1),
                 recul_age %>% mutate(bloc = "Recul par age de la femme", .before = 1),
                 quartiles_modeles %>% mutate(bloc = "Quartiles de niveau de vie", .before = 1),
                 ecart_q %>% mutate(bloc = "Ecart Q2-Q3 / Q1-Q4", .before = 1),
                 recul_q %>% mutate(bloc = "Recul du gain par quartile, 2023", .before = 1)),
       "Output/erfs_politique_familiale.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  P07 · ERFS : graphique de l'étude d'événement
#  Script d'origine : R/58_graphique_erfs_evenement.R
#  Période SRCV : sans objet
#  Rôle : Note ERFS et diaporama.
#  Écrit dans Output/ : graph_erfs_evenement.png
# ════════════════════════════════════════════════════════════════════════════
section("P07", "ERFS : graphique de l'étude d'événement", {
# ============================================================================
#  ERFS — 58. Graphique de l'étude d'événement du script 57
# ----------------------------------------------------------------------------
#  Effet, année par année, de 1 000 € d'exposition aux réformes 2013-2018 sur
#  la probabilité de naissance, relativement à 2012, avec son intervalle de
#  confiance à 95 %. Un panneau par échantillon ; années des réformes grisées.
#  Entrée : Output/erfs_politique_familiale.csv (bloc « Etude d'evenement »)
#  Sortie : Output/graph_erfs_evenement.png
# ============================================================================

ECHANTILLONS <- c("Ensemble", "1er enfant", "Rang 2 et plus")
ev <- read_csv("Output/erfs_politique_familiale.csv", show_col_types = FALSE) %>%
  filter(bloc == "Etude d'evenement", exposition == "Reformes 2013-2018", specification == "Reference",
         echantillon %in% ECHANTILLONS) %>%
  mutate(echantillon = factor(echantillon, levels = ECHANTILLONS),
         bas = coef_pts - 1.96 * se, haut = coef_pts + 1.96 * se)

g <- ggplot(ev, aes(annee, coef_pts)) +
  annotate("rect", xmin = 2012.5, xmax = 2018.5, ymin = -Inf, ymax = Inf, fill = "#efeeec") +
  geom_hline(yintercept = 0, colour = "#52514e", linewidth = 0.4) +
  geom_linerange(aes(ymin = bas, ymax = haut), colour = "#2a78d6", linewidth = 0.6) +
  geom_point(colour = "#2a78d6", size = 2.2) +
  facet_wrap(~ echantillon, nrow = 1) +
  scale_x_continuous(breaks = seq(2005, 2023, 3)) +
  labs(x = NULL, y = "Effet de 1 000 € d'exposition\n(points de probabilité, réf. 2012)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.spacing = unit(1.4, "lines"),
        panel.grid.major.y = element_line(colour = "#e6e5e2", linewidth = 0.3),
        strip.text = element_text(colour = "#0b0b0b", size = 11, face = "bold"),
        axis.text = element_text(colour = "#52514e"), axis.title.y = element_text(colour = "#52514e", size = 10))
ggsave("Output/graph_erfs_evenement.png", g, width = 9, height = 3.4, dpi = 250, bg = "white")
cat("Graphique écrit : Output/graph_erfs_evenement.png\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  P08 · ERFS : autour des plafonds de la PAJE
#  Script d'origine : R/59_erfs_plafonds_paje.R
#  Période SRCV : sans objet
#  Rôle : Note ERFS, bilan 3.7, diaporama. Paramètres OpenFisca (R/59_plafonds_paje.py) si absents.
#  Écrit dans Output/ : graph_erfs_plafonds_paje.png, graph_erfs_plafonds_paje_classes.png, erfs_plafonds_paje.csv
# ════════════════════════════════════════════════════════════════════════════
section("P08", "ERFS : autour des plafonds de la PAJE", {
# ============================================================================
#  ERFS — 59. Autour des plafonds de la PAJE : réformes de 2014 et de 2018
# ----------------------------------------------------------------------------
#  Elmallakh (2023, Demography 60(5) ; document de travail GLO 984, 2021)
#  compare, dans SRCV 2014-2015, les couples juste au-dessus et juste en
#  dessous des plafonds de l'allocation de base de la PAJE fixés en avril 2014
#  (régression sur discontinuité) : -2 points de probabilité de naissance
#  au-dessus du plafond « zéro », rien au plafond « moitié ». L'ERFS permet de
#  refaire l'exercice et de le soumettre à des contrôles qu'une coupe de deux
#  ans n'autorise pas :
#  1. Réplication : mêmes seuils, mêmes années (2014-2015, puis 2014-2017),
#     même spécification (fonction de contrôle linéaire de part et d'autre du
#     seuil, effets fixes d'année, erreurs-types robustes, sans pondération),
#     couples ayant déjà au moins un enfant.
#  2. Par période : les mêmes seuils avant 2014 et après 2018, quand la
#     falaise de prestations était ailleurs, plus haute ou absente (la réforme
#     de 2018 a abaissé les plafonds), et les nouveaux seuils de 2018.
#  3. Différence de discontinuités : la naissance régressée sur le droit à la
#     PAJE d'un enfant à naître (allocation de base sur 36 mois et prime de
#     naissance, k€ de 2023), avec un saut propre à chaque seuil, constant dans
#     le temps, et une courbe du revenu propre à chaque période. Seuls les
#     déplacements des falaises en 2014 et en 2018 identifient l'effet.
#  Le plafond « zéro » de 2014 reprend l'ancien plafond pour un couple à un
#  revenu et un enfant, et l'abaisse de 2 à 10 % au-delà : la falaise
#  qu'étudie Elmallakh existait, plus haute, avant la réforme.
#  ⚠️ Les plafonds portent sur les revenus de N-2 ; l'ERFS ne donne que ceux
#     de l'année N, que le congé d'une naissance fait baisser (premier étage
#     flou, §2). Ressources = 90 % des revenus imposables (abattement de
#     10 %), 72 % jusqu'en 2007 (abattement de 20 % sur les revenus de 2005 et
#     avant). Biactifs : chaque conjoint a au moins 12 BMAF de revenus
#     d'activité. Enfants à charge : moins de 20 ans, plus l'enfant à naître.
#  ⚠️ Premier étage : l'ERFS ne donne que l'agrégat des prestations petite
#     enfance ; avant avril 2014, le CLCA des familles privées d'allocation
#     de base était majoré du montant de celle-ci (1,43 BMAF au lieu de 0,97).
#  Entrées : couples_ERFS.rds (script 56), Output/gain_enfant_erfs.csv (57),
#            paramètres d'OpenFisca (59_plafonds_paje.py, local)
#  Sorties : Output/plafonds_paje.csv, Output/erfs_plafonds_paje.csv,
#            Output/graph_erfs_plafonds_paje.png (sauts année par année),
#            Output/graph_erfs_plafonds_paje_classes.png (natalité par classe)
# ============================================================================

suppressPackageStartupMessages(library(fixest))
IPC <- charger_ipc()

PYTHON  <- "C:/Users/kgenn/of/Scripts/python.exe"
EUROS   <- 2023
PERIODES <- list("2005-2013" = 2005:2013, "2015-2017" = 2015:2017, "2019-2023" = 2019:2023)
SEUILS  <- c("Ancien plafond" = "S_av", "Zero 2014" = "S14_pa", "Moitie 2014" = "S14_pl",
             "Zero 2018" = "S18_pa", "Moitie 2018" = "S18_pl")
ELMALLAKH_PTS <- -2.0    # saut au plafond « zéro », SRCV 2014-2015 (tableau 4)

# ── §0 Paramètres et données ───────────────────────────────────────────────
f_par <- "Output/plafonds_paje.csv"
if (!file.exists(f_par)) stopifnot(system2(PYTHON, c("-X", "utf8", "R/59_plafonds_paje.py", f_par)) == 0)
par <- read_csv(f_par, show_col_types = FALSE) %>% arrange(annee) %>%
  mutate(across(-annee, ~ if_else(is.na(.x) | .x == 0, NA_real_, .x)))

#  Plafonds d'un régime hors de ses années d'existence : revalorisés comme le
#  plafond en vigueur (ancien régime jusqu'en 2017, régime 2014 jusqu'en 2020,
#  régime 2018 ensuite). L'indice saute en 2007 avec la fin de l'abattement de
#  20 %, comme les plafonds eux-mêmes.
indice <- par$avant_p0
for (i in which(par$annee %in% 2018:2020)) indice[i] <- indice[i - 1] * par$r2014_taux_partiel_p0[i] / par$r2014_taux_partiel_p0[i - 1]
for (i in which(par$annee >= 2021))       indice[i] <- indice[i - 1] * par$r2018_taux_partiel_p0[i] / par$r2018_taux_partiel_p0[i - 1]
prolonger <- function(x, indexer = TRUE) {
  ok <- which(!is.na(x))
  j  <- vapply(seq_along(x), function(i) ok[which.min(abs(ok - i))], integer(1))
  if (indexer) x[j] * indice / indice[j] else x[j]
}
PLAFONDS <- grep("^(avant|r201[48]_taux_(plein|partiel))_(p0|biact)$", names(par), value = TRUE)
par <- par %>% mutate(across(all_of(PLAFONDS), prolonger),
                      across(c(avant_maj12, avant_maj3, r2014_maj, r2018_maj12, r2018_maj3), ~ prolonger(.x, FALSE)))

#  Plafonds pour n enfants à charge, comme dans paje_base d'OpenFisca : ancien
#  régime, taux plein (pl) et taux partiel (pa) des régimes 2014 et 2018.
maj <- function(n, a12, a3) a12 * pmin(n, 2) + a3 * pmax(n - 2, 0)
plafonds <- function(d, n) mutate(d,
  S_av   = avant_p0 * (1 + maj(n, avant_maj12, avant_maj3)) + biactif * avant_biact,
  S14_pl = r2014_taux_plein_p0 * (1 + r2014_maj * n) + biactif * r2014_taux_plein_biact,
  S14_pa = r2014_taux_partiel_p0 * (1 + r2014_maj * n) + biactif * r2014_taux_partiel_biact,
  S18_pl = r2018_taux_plein_p0 * (1 + maj(n, r2018_maj12, r2018_maj3)) + biactif * r2018_taux_plein_biact,
  S18_pa = r2018_taux_partiel_p0 * (1 + maj(n, r2018_maj12, r2018_maj3)) + biactif * r2018_taux_partiel_biact)
df <- as_tibble(readRDS(file.path(DIR_ERFS, "_extrait", "couples_ERFS.rds"))) %>%
  mutate(cle     = paste(annee, ident, sep = "_"),
         n_pf    = map_int(strsplit(coalesce(ages, ""), ";"), ~ sum(as.integer(.x) < 20, na.rm = TRUE)) + 1L,
         k_abat  = if_else(annee <= 2007, 0.72, 0.9),
         res     = k_abat * (rev_femme + rev_homme),
         regime  = case_when(annee <= 2013 ~ "avant", annee <= 2017 ~ "r2014", TRUE ~ "r2018"),
         avec_enfant = nb_enf_avant >= 1,
         age_f   = factor(age_femme), rang = factor(pmin(nb_enf_avant, 3))) %>%
  left_join(par, by = "annee") %>%
  mutate(biactif = as.integer(k_abat * coalesce(act_rev_femme, 0) >= seuil_biactif &
                                k_abat * coalesce(act_rev_homme, 0) >= seuil_biactif),
         ab     = case_when(regime == "avant" ~ avant_ab_mois, regime == "r2014" ~ r2014_ab_mois, TRUE ~ r2018_ab_mois))
df <- plafonds(df, df$n_pf)
stopifnot(!anyNA(select(df, starts_with("S_"), starts_with("S1"), ab, prime, res)))

#  Droit à la PAJE d'un enfant à naître sous le régime de l'année, pour des
#  ressources r : allocation de base sur 36 mois (moitié au taux partiel) et
#  prime de naissance, en k€ de 2023.
droit <- function(d, r) {
  v <- with(d, case_when(
    regime == "avant" ~ (r <= S_av) * (36 * ab + prime),
    regime == "r2014" ~ (r <= S14_pl) * 18 * ab + (r <= S14_pa) * (18 * ab + prime),
    TRUE              ~ (r <= S18_pl) * 18 * ab + (r <= S18_pa) * (18 * ab + prime)))
  deflater(v, d$annee, IPC, base = EUROS) / 1000
}
df <- df %>% mutate(droit_k = droit(df, res))
for (s in SEUILS) df[[paste0("fal_", s)]] <- droit(df, df[[s]] - 1) - droit(df, df[[s]] + 1)
cat("Champ :", nrow(df), "couples |", sum(df$naiss01), "naissances\n")
cat("\nPlafonds rapportés à l'ancien plafond, 2016 (moyenne par nombre d'enfants à charge et biactivité) :\n")
print(as.data.frame(df %>% filter(annee == 2016) %>% group_by(n_pf = pmin(n_pf, 4), biactif) %>%
  summarise(ancien_plafond = round(mean(S_av)), across(c(S14_pa, S14_pl, S18_pa, S18_pl), ~ round(mean(.x / S_av), 3)),
            couples = n(), .groups = "drop")), row.names = FALSE)

# ── §1 Contrôle : bandes calculées contre la simulation OpenFisca (script 57)
#  Barème de l'année, couples sans enfant de moins de 3 ans (l'allocation de
#  base du nouveau-né n'y double pas celle d'un aîné) ; enfant simulé né le
#  1er janvier, donc régime 2014 en 2015-2017 et régime 2018 ensuite.
sim <- read_csv("Output/gain_enfant_erfs.csv", show_col_types = FALSE, col_select = c(cle, paje_base)) %>%
  filter(!grepl("_b[0-9]{4}$", cle))
controle <- df %>% filter(annee %in% c(2015:2017, 2019:2023), is.na(benjamin) | benjamin >= 3) %>%
  inner_join(sim, by = "cle") %>%
  mutate(pl = if_else(regime == "r2014", S14_pl, S18_pl), pa = if_else(regime == "r2014", S14_pa, S18_pa),
         calculee = case_when(res <= pl ~ "Taux plein", res <= pa ~ "Taux partiel", TRUE ~ "Rien"),
         simulee  = case_when(paje_base / ab > 7 ~ "Taux plein", paje_base / ab > 2 ~ "Taux partiel", TRUE ~ "Rien")) %>%
  count(regime, calculee, simulee) %>%
  group_by(regime) %>% mutate(part_pct = 100 * n / sum(n)) %>% ungroup()
cat("\nBande calculée contre bande simulée (", round(100 * sum(controle$n[controle$calculee == controle$simulee]) /
    sum(controle$n), 1), "% d'accord) :\n")
print(as.data.frame(controle), row.names = FALSE)

# ── §2 Premier étage : prestations petite enfance observées ────────────────
#  Couples dont le benjamin a 1 ou 2 ans, sans naissance dans l'année, et
#  plafonds pour les enfants présents : saut des prestations observées
#  (allocation de base, complément de mode de garde, PreParE, k€ de 2023 par
#  an) à chaque seuil, contre le saut attendu de la seule allocation de base si
#  le revenu de N était celui de N-2. Le premier étage de la différence de
#  discontinuités vient au §5.
rd <- function(d, seuil, h = Inf, y = "naiss01", fe = "annee", ponderer = FALSE, ctrl = "") {
  d <- d %>% mutate(x = (res - .data[[seuil]]) / 1000, T = as.integer(x > 0), w = if (ponderer) poids else 1) %>%
    filter(abs(x) <= h)
  m <- feols(as.formula(paste(y, "~ T + x + T:x", ctrl, "|", fe)), data = d, vcov = "hetero", weights = ~w)
  tibble(saut = coef(m)[["T"]], se = se(m)[["T"]], p = pvalue(m)[["T"]], n = nobs(m),
         naissances = sum(d$naiss01), taux_pct = 100 * mean(d$naiss01),
         falaise_k = mean(d[[paste0("fal_", seuil)]]))
}
pe <- df %>% filter(benjamin %in% 1:2, naiss01 == 0) %>%
  mutate(pe_k = deflater(prest_pe, annee, IPC, base = EUROS) / 1000,
         ab_an_k = deflater(12 * ab, annee, IPC, base = EUROS) / 1000)
pe <- plafonds(pe, pe$n_pf - 1L) %>%
  mutate(ab_droit_k = ab_an_k * case_when(regime == "avant" ~ as.numeric(res <= S_av),
                                          regime == "r2014" ~ 0.5 * (res <= S14_pl) + 0.5 * (res <= S14_pa),
                                          TRUE              ~ 0.5 * (res <= S18_pl) + 0.5 * (res <= S18_pa)))
premier_etage <- bind_rows(
  rd(filter(pe, annee %in% 2009:2013), "S_av", 5, "pe_k") %>%
    mutate(seuil = "Ancien plafond", periode = "2009-2013", attendu = -mean(pe$ab_an_k[pe$annee %in% 2009:2013])),
  rd(filter(pe, annee %in% 2016:2017), "S14_pl", 5, "pe_k") %>%
    mutate(seuil = "Moitie 2014", periode = "2016-2017", attendu = -mean(pe$ab_an_k[pe$annee %in% 2016:2017]) / 2),
  rd(filter(pe, annee %in% 2016:2017), "S14_pa", 5, "pe_k") %>%
    mutate(seuil = "Zero 2014", periode = "2016-2017", attendu = -mean(pe$ab_an_k[pe$annee %in% 2016:2017]) / 2),
  rd(filter(pe, annee %in% 2021:2023), "S18_pa", 5, "pe_k") %>%
    mutate(seuil = "Zero 2018", periode = "2021-2023", attendu = -mean(pe$ab_an_k[pe$annee %in% 2021:2023]) / 2)) %>%
  transmute(seuil, periode, saut_keur = saut, se, p, attendu_keur = attendu, part_attendue_pct = 100 * saut / attendu, n)
cat("\nPremier étage, prestations petite enfance observées (k€ de 2023 par an, fenêtre ±5 k€) :\n")
print(as.data.frame(premier_etage %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §3 Réplication d'Elmallakh ─────────────────────────────────────────────
#  « Moitié » : couples sous le plafond zéro, saut au plafond du taux plein ;
#  « zéro » : tous les couples, saut au plafond du taux partiel.
ECH_REPLI <- list("Couples avec enfant(s)" = function(d) filter(d, avec_enfant),
                  "Recevant des prestations familiales" = function(d) filter(d, avec_enfant, prest_pe + prest_autres > 0),
                  "Tous les couples" = function(d) d)
FENETRES <- c("Tout l'echantillon" = Inf, "+/-10 k€" = 10, "+/-7,5 k€" = 7.5, "+/-5 k€" = 5, "+/-2,5 k€" = 2.5)
replication <- imap_dfr(list("2014-2015" = 2014:2015, "2014-2017" = 2014:2017), function(ans, per)
  imap_dfr(ECH_REPLI, function(f, ech) imap_dfr(FENETRES, function(h, fen) {
    d <- f(filter(df, annee %in% ans))
    bind_rows(rd(filter(d, res <= S14_pa), "S14_pl", h) %>% mutate(seuil = "Moitie 2014"),
              rd(d, "S14_pa", h) %>% mutate(seuil = "Zero 2014")) %>%
      mutate(annees = per, echantillon = ech, fenetre = fen)
  })))
replication <- bind_rows(replication,
  imap_dfr(list("Ponderee" = list(poids = TRUE, ctrl = ""),
                "Controles (age, rang, biactivite)" = list(poids = FALSE, ctrl = "+ biactif | annee + age_f + rang")),
    function(v, nom) {
      d <- filter(df, annee %in% 2014:2015, avec_enfant)
      fe <- if (v$ctrl == "") "annee" else "annee + age_f + rang"
      ctrl <- if (v$ctrl == "") "" else "+ biactif"
      bind_rows(rd(filter(d, res <= S14_pa), "S14_pl", 10, fe = fe, ponderer = v$poids, ctrl = ctrl) %>% mutate(seuil = "Moitie 2014"),
                rd(d, "S14_pa", 10, fe = fe, ponderer = v$poids, ctrl = ctrl) %>% mutate(seuil = "Zero 2014")) %>%
        mutate(annees = "2014-2015", echantillon = paste("Couples avec enfant(s),", tolower(nom)), fenetre = "+/-10 k€")
    })) %>%
  transmute(annees, echantillon, fenetre, seuil, saut_pts = 100 * saut, se = 100 * se, p, n, naissances, taux_pct, falaise_k)
cat("\nRéplication d'Elmallakh (saut de la probabilité de naissance au-dessus du seuil, points) :\n")
print(as.data.frame(replication %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §4 Les mêmes seuils, période par période ───────────────────────────────
par_periode <- imap_dfr(PERIODES, function(ans, per) imap_dfr(SEUILS, function(s, nom)
  imap_dfr(c("+/-5 k€" = 5, "+/-10 k€" = 10), function(h, fen)
    imap_dfr(list("Couples avec enfant(s)" = TRUE, "Tous les couples" = FALSE), function(avec, ech) {
      d <- filter(df, annee %in% ans, avec_enfant | !avec)
      rd(d, s, h) %>% mutate(periode = per, seuil = nom, fenetre = fen, echantillon = ech)
    })))) %>%
  transmute(echantillon, fenetre, seuil, periode, saut_pts = 100 * saut, se = 100 * se, p, n, naissances, taux_pct, falaise_k)
cat("\nSaut à chaque seuil par période, et falaise de prestations à ce seuil (k€ de 2023) :\n")
print(as.data.frame(par_periode %>% filter(echantillon == "Couples avec enfant(s)") %>%
                      mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

#  Année par année, spécification d'Elmallakh (±10 k€) aux plafonds zéro de
#  2014 et de 2018 : si la PAJE joue, le saut se creuse quand la falaise
#  apparaît (2014-2017 pour le premier, 2019-2023 pour le second) ; sinon,
#  l'écart-type des sauts d'une année à l'autre doit être celui du bruit
#  d'échantillonnage (l'erreur-type moyenne).
annuel <- map_dfr(2005:2023, function(a) imap_dfr(SEUILS[c("Zero 2014", "Zero 2018")], function(s, nom)
  rd(filter(df, annee == a, avec_enfant), s, 10) %>% mutate(annee = a, seuil = nom))) %>%
  transmute(seuil, annee, saut_pts = 100 * saut, se = 100 * se, p, n, naissances, taux_pct, falaise_k)
cat("\nSaut année par année (points, ±10 k€) ; écart-type des sauts et erreur-type moyenne :\n")
print(as.data.frame(annuel %>% group_by(seuil) %>%
  summarise(ecart_type_sauts = sd(saut_pts), erreur_type_moyenne = sqrt(mean(se^2)),
            sauts_sous_moins_2 = sum(saut_pts <= ELMALLAKH_PTS), annees = n(), .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)
print(as.data.frame(annuel %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §5 Différence de discontinuités : effet de 1 000 € de droit à la PAJE ──
#  naiss ~ droit + sauts propres aux cinq seuils (constants dans le temps)
#  + polynôme de degré 3 du revenu rapporté à l'ancien plafond, propre à
#  chaque période | année + nombre d'enfants × biactivité. Fenêtre : 50 à
#  150 % de l'ancien plafond. Un seul couple-année par ligne : erreurs-types
#  robustes.
#  Premier étage dans le même cadre : prestations petite enfance observées
#  (couples dont le benjamin a 1 ou 2 ans) sur l'allocation de base annuelle
#  à laquelle leurs ressources de N donnent droit. Sa pente mesure la part
#  du droit calculé qui se retrouve dans les prestations versées ; l'effet sur
#  les naissances, divisé par cette pente, est l'effet corrigé de l'erreur sur
#  les ressources (revenus de N au lieu de N-2). Années 2016-2017 et 2020-2023
#  pour que le benjamin soit né sous le régime de l'année.
prep_dd <- function(d) d %>% filter(annee %in% unlist(PERIODES)) %>%
  mutate(periode = names(PERIODES)[findInterval(annee, c(2005, 2015, 2019))],
         r = res / S_av, r2 = r^2, r3 = r^3,
         au_av = as.integer(res > S_av), au_14pa = as.integer(res > S14_pa), au_14pl = as.integer(res > S14_pl),
         au_18pa = as.integer(res > S18_pa), au_18pl = as.integer(res > S18_pl),
         petit = !is.na(benjamin) & benjamin < 3)
diff_disc <- function(d, fenetre = c(0.5, 1.5), poly = "r + r2 + r3", ponderer = FALSE, fe_extra = "",
                      y = "naiss01", x = "droit_k") {
  d <- filter(d, r >= fenetre[1], r <= fenetre[2]) %>% mutate(w = if (ponderer) poids else 1)
  m <- feols(as.formula(paste0(y, " ~ ", x, " + au_av + au_14pa + au_14pl + au_18pa + au_18pl | annee + n_pf^biactif",
                               fe_extra, " + periode[", gsub(" \\+ ", ", ", poly), "]")),
             data = d, vcov = "hetero", weights = ~w)
  tibble(effet = coef(m)[[x]], se = se(m)[[x]], p = pvalue(m)[[x]], n = nobs(m),
         naissances = sum(d$naiss01), taux_pct = 100 * mean(d$naiss01))
}
dd_base <- prep_dd(df)
pe_dd <- prep_dd(filter(pe, annee %in% c(2005:2013, 2016:2017, 2020:2023)))
pente_pe <- bind_rows(
  diff_disc(pe_dd, y = "pe_k", x = "ab_droit_k") %>% mutate(variante = "Toutes periodes"),
  diff_disc(filter(pe_dd, periode != "2019-2023"), y = "pe_k", x = "ab_droit_k") %>% mutate(variante = "Reforme 2014"),
  diff_disc(filter(pe_dd, periode != "2005-2013"), y = "pe_k", x = "ab_droit_k") %>% mutate(variante = "Reforme 2018"),
  feols(pe_k ~ ab_droit_k | annee + n_pf^biactif, data = pe_dd, vcov = "hetero") %>%
    { tibble(effet = coef(.)[[1]], se = se(.)[[1]], p = pvalue(.)[[1]], n = nobs(.)) } %>%
    mutate(variante = "Sans controle du revenu (variation totale)")) %>%
  select(variante, pente = effet, se, p, n)
cat("\nPremier étage de la différence de discontinuités (€ versés par € de droit calculé) :\n")
print(as.data.frame(pente_pe %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

#  Pente qu'implique Elmallakh : -2 points pour la falaise du plafond zéro en 2014-2015
falaise_E <- mean(filter(df, annee %in% 2014:2015, avec_enfant, abs(res - S14_pa) <= 10000)$fal_S14_pa)
pente_E <- -ELMALLAKH_PTS / falaise_E
VARIANTES <- list(
  "Reference"                                  = list(d = function(d) filter(d, avec_enfant)),
  "Ponderee"                                   = list(d = function(d) filter(d, avec_enfant), poids = TRUE),
  "Fenetre 70-130 %"                           = list(d = function(d) filter(d, avec_enfant), fenetre = c(0.7, 1.3)),
  "Polynome de degre 2"                        = list(d = function(d) filter(d, avec_enfant), poly = "r + r2"),
  "Controles (age, rang)"                      = list(d = function(d) filter(d, avec_enfant), fe_extra = " + age_f + rang"),
  "Sans enfant de moins de 3 ans"              = list(d = function(d) filter(d, avec_enfant, !petit)),
  "Tous les couples (dont 1er enfant)"         = list(d = function(d) d),
  "Periodes 2005-2013 et 2015-2017 (reforme 2014)" = list(d = function(d) filter(d, avec_enfant, periode != "2019-2023")),
  "Periodes 2015-2017 et 2019-2023 (reforme 2018)" = list(d = function(d) filter(d, avec_enfant, periode != "2005-2013")))
dose <- imap_dfr(VARIANTES, function(v, nom)
  diff_disc(v$d(dd_base), v$fenetre %||% c(0.5, 1.5), v$poly %||% "r + r2 + r3", v$poids %||% FALSE, v$fe_extra %||% "") %>%
    mutate(variante = nom, .before = 1)) %>%
  transmute(variante, effet_pts_keur = 100 * effet, se = 100 * se, p, mde = 2.8 * se, n, naissances, taux_pct,
            pente_elmallakh = pente_E, p_egal_elmallakh = 2 * pnorm(-abs(effet_pts_keur - pente_E) / se),
            # Part du droit calculé qui doit atteindre les ménages pour que la
            # pente d'Elmallakh soit rejetée à 5 % (borne haute / pente)
            transmission_min_pct = 100 * (effet_pts_keur + 1.96 * se) / pente_E)
cat("\nDifférence de discontinuités : effet de 1 000 € de droit à la PAJE (points) ; Elmallakh implique",
    round(pente_E, 2), "point par k€ (falaise de", round(falaise_E, 2), "k€) :\n")
print(as.data.frame(dose %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §6 Graphiques ──────────────────────────────────────────────────────────
#  (a) Saut année par année aux plafonds zéro de 2014 et 2018, intervalle à
#      95 %, avec le saut d'Elmallakh en pointillé ; années où la falaise
#      existe grisées.
theme_59 <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.spacing = unit(1.4, "lines"),
        panel.grid.major = element_line(colour = "#e6e5e2", linewidth = 0.3), panel.grid.major.x = element_blank(),
        strip.text = element_text(colour = "#0b0b0b", size = 10.5, face = "bold"),
        axis.text = element_text(colour = "#52514e"), axis.title = element_text(colour = "#52514e", size = 10))
LIB_SEUILS <- c("Zero 2014" = "Plafond zéro de 2014", "Zero 2018" = "Plafond zéro de 2018")
zones <- tibble(seuil = c("Zero 2014", "Zero 2018"), debut = c(2013.5, 2017.5), fin = c(2017.5, 2023.5))
g1 <- ggplot(annuel, aes(annee, saut_pts)) +
  geom_rect(data = zones, aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#efeeec") +
  geom_hline(yintercept = 0, colour = "#52514e", linewidth = 0.4) +
  geom_hline(yintercept = ELMALLAKH_PTS, colour = "#d6582a", linewidth = 0.5, linetype = "22") +
  geom_linerange(aes(ymin = saut_pts - 1.96 * se, ymax = saut_pts + 1.96 * se), colour = "#2a78d6", linewidth = 0.6) +
  geom_point(colour = "#2a78d6", size = 2.2) +
  facet_wrap(~ seuil, nrow = 1, labeller = labeller(seuil = LIB_SEUILS)) +
  scale_x_continuous(breaks = seq(2005, 2023, 3)) +
  labs(x = NULL, y = "Saut de la natalité au-dessus du plafond\n(points, couples avec enfant(s))") +
  theme_59
ggsave("Output/graph_erfs_plafonds_paje.png", g1, width = 9, height = 3.6, dpi = 250, bg = "white")

#  (b) Taux de natalité par classe de 2 k€ autour des mêmes plafonds, par période
pts <- imap_dfr(PERIODES, function(ans, per) imap_dfr(SEUILS[c("Zero 2014", "Zero 2018")], function(s, nom) {
  d <- filter(df, annee %in% ans, avec_enfant) %>% mutate(x = (res - .data[[s]]) / 1000) %>% filter(abs(x) <= 10)
  d %>% mutate(classe = floor(x / 2) * 2 + 1) %>% group_by(classe) %>%
    summarise(taux = 100 * mean(naiss01), n = n(), .groups = "drop") %>%
    mutate(periode = per, seuil = nom, falaise = mean(d[[paste0("fal_", s)]]))
}))
ajust <- pts %>% mutate(cote = classe > 0) %>% group_by(periode, seuil, cote) %>%
  group_modify(~ { m <- lm(taux ~ classe, data = .x, weights = n)
                   tibble(classe = if (.y$cote) c(0, 10) else c(-10, 0), taux = predict(m, tibble(classe = classe))) }) %>%
  ungroup()
etiq <- pts %>% distinct(periode, seuil, falaise) %>%
  mutate(lib = paste0("Falaise : ", formatC(round(1000 * falaise, -1), format = "d", big.mark = " "), " €"))
g <- ggplot(pts, aes(classe, taux)) +
  geom_vline(xintercept = 0, colour = "#c8c6c1", linewidth = 0.5) +
  geom_line(data = ajust, aes(group = cote), colour = "#2a78d6", linewidth = 0.7) +
  geom_point(colour = "#2a78d6", size = 1.9) +
  geom_text(data = etiq, aes(x = -9.6, y = Inf, label = lib), hjust = 0, vjust = 1.6, size = 3, colour = "#52514e") +
  facet_grid(seuil ~ periode, labeller = labeller(seuil = LIB_SEUILS)) +
  scale_x_continuous(breaks = seq(-10, 10, 5)) +
  labs(x = "Ressources moins le plafond (k€)", y = "Naissances pour 100 couples avec enfant(s)") +
  theme_59 + theme(panel.grid.major.x = element_line(colour = "#e6e5e2", linewidth = 0.3))
ggsave("Output/graph_erfs_plafonds_paje_classes.png", g, width = 9, height = 5.4, dpi = 250, bg = "white")
cat("\nGraphiques écrits : Output/graph_erfs_plafonds_paje.png, Output/graph_erfs_plafonds_paje_classes.png\n")

# ── Sortie ─────────────────────────────────────────────────────────────────
bind_rows(controle %>% mutate(bloc = "Controle de la simulation"),
          premier_etage %>% mutate(bloc = "Premier etage"),
          pente_pe %>% mutate(bloc = "Premier etage, difference de discontinuites"),
          replication %>% mutate(bloc = "Replication Elmallakh"),
          par_periode %>% mutate(bloc = "Par periode"),
          annuel %>% mutate(bloc = "Saut annee par annee"),
          dose %>% mutate(bloc = "Difference de discontinuites")) %>%
  relocate(bloc) %>%
  write_csv("Output/erfs_plafonds_paje.csv")
cat("Résultats écrits : Output/erfs_plafonds_paje.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  P09 · ERFS : prestations ou quotient familial
#  Script d'origine : R/60_erfs_qf_prestations.R
#  Période SRCV : sans objet
#  Rôle : Note ERFS, bilan 3.7, diaporama, synthèse. OpenFisca (R/60_gain_vie_enfant.py) si le cache manque.
#  Écrit dans Output/ : erfs_qf_prestations.csv
# ════════════════════════════════════════════════════════════════════════════
section("P09", "ERFS : prestations ou quotient familial", {
bloc_60_qf_prestations()   # le script 60 (bloc partagé avec P12)
})

# ════════════════════════════════════════════════════════════════════════════
#  P10 · ERFS : emploi des conjoints et naissance de l'année suivante
#  Script d'origine : R/61_erfs_emploi_couple.R (et R/61_erfs_panel.R)
#  Période SRCV : sans objet
#  Rôle : Note ERFS, bilan 3.7, diaporama (emploi des femmes), synthèse.
#  Écrit dans Output/ : erfs_emploi_couple.csv
# ════════════════════════════════════════════════════════════════════════════
section("P10", "ERFS : emploi des conjoints et naissance de l'année suivante", {
# ============================================================================
#  ERFS — 61. Emploi des conjoints et naissance de l'année suivante
# ----------------------------------------------------------------------------
#  Les inégalités entre femmes et hommes sur le marché du travail pèsent-elles
#  sur les naissances ? On rapporte la situation de chaque conjoint à une date
#  (enquête Emploi du 4e trimestre de l'année N, revenus fiscaux de N) à la
#  naissance qui suit, observée un an plus tard. L'enquête Emploi interroge
#  chaque logement six trimestres de suite : les ménages en 1re ou 2e
#  interrogation au 4e trimestre de N le sont encore au 4e trimestre de N+1,
#  en 5e ou 6e. Les identifiants changent d'un millésime à l'autre : les
#  couples sont appariés sur la région et les années et mois de naissance des
#  deux conjoints, et le rang d'interrogation doit avancer de quatre.
#  Naissance : enfant né après la semaine de référence de N (au plus tard dans
#  les douze mois qui précèdent celle de N+1) ; variante : né au moins neuf
#  mois après, donc conçu après l'enquête de N.
#  Situation en N : emploi stable (CDI, fonctionnaire, non-salarié), emploi
#  temporaire, chômage ou inactivité, pour chaque conjoint ; temps partiel de
#  la femme ; part de la femme dans les revenus d'activité du couple en N.
#  Modèles linéaires pondérés, contrôles du script 57 (niveau de vie, âges,
#  rang, âge du benjamin, diplômes, statut conjugal et d'occupation, taille
#  d'unité urbaine, région, année) ; erreurs-types robustes. Ce sont des
#  associations : un couple qui projette un enfant peut adapter l'emploi de la
#  femme avant la grossesse.
#  Tendances 2005-2023 (tous les couples) : emploi des femmes, part de leurs
#  revenus d'activité, temps partiel pour les enfants, congé parental.
#  Sorties : Output/erfs_emploi_couple.csv
# ============================================================================

bloc_57_preparation()   # df : couples de l'ERFS, contrôles, gains

CTRL   <- "nv_10k + I(nv_10k^2)"     # comme au script 57
FE     <- "annee + age_f + age_h_cl + nb_enf + benjamin_cl + dipl_femme + dipl_homme + conj + statut + tuu + region"
EMPLOI <- c("Emploi stable", "Emploi temporaire", "Chomage", "Inactivite", "Non renseigne")
PARTS  <- c("40 a 60 %", "Aucun revenu d'activite", "Moins de 25 %", "25 a 40 %", "Plus de 60 %")

# ── §0 Tendances 2005-2023, tous les couples ───────────────────────────────
part_femme <- function(f, h) if_else(f + h > 0, f / (f + h), NA_real_)
tendances <- df %>%
  mutate(part = part_femme(act_rev_femme, act_rev_homme), petit = !is.na(benjamin) & benjamin < 3) %>%
  group_by(annee) %>%
  summarise(part_femme_revenus_pct = 100 * pond(part, poids),
            femmes_emploi_stable_pct = 100 * pond(emploi_femme == "Emploi stable", poids),
            femmes_emploi_temporaire_pct = 100 * pond(emploi_femme == "Emploi temporaire", poids),
            femmes_chomage_pct = 100 * pond(emploi_femme == "Chomage", poids),
            femmes_inactives_pct = 100 * pond(emploi_femme == "Inactivite", poids),
            hommes_chomage_pct = 100 * pond(emploi_homme == "Chomage", poids),
            femmes_tp_enfants_pct = 100 * pond(tp_fam_femme, poids),
            meres_conge_parental_pct = 100 * pond(cpar_femme[petit], poids[petit]),
            peres_conge_parental_pct = 100 * pond(cpar_homme[petit], poids[petit]), .groups = "drop")
cat("\nTendances (couples dont la femme a 15 à 49 ans ; congé parental : benjamin de moins de 3 ans) :\n")
print(as.data.frame(tendances %>% mutate(across(-annee, ~ round(.x, 1)))), row.names = FALSE)

# ── §1 Appariement de N à N+1 (R/61_erfs_panel.R) ──────────────────────────
bloc_61_panel()         # appariement, panel

pan <- panel %>%
  mutate(part = part_femme(act_rev_femme, act_rev_homme),
         part_cl = factor(case_when(is.na(part) ~ "Aucun revenu d'activite", part < 0.25 ~ "Moins de 25 %",
                                    part < 0.40 ~ "25 a 40 %", part <= 0.60 ~ "40 a 60 %", TRUE ~ "Plus de 60 %"),
                          levels = PARTS),
         emploi_femme = factor(emploi_femme, levels = EMPLOI), emploi_homme = factor(emploi_homme, levels = EMPLOI),
         rang = factor(case_when(nb_enf_b == 0 ~ "1er enfant", nb_enf_b == 1 ~ "2e enfant", TRUE ~ "3e enfant ou plus")),
         # Composition à la naissance suivante (enfants présents en N+1, hors nouveau-né)
         nb_enf = factor(pmin(nb_enf_b, 4)),
         benjamin_cl = factor(case_when(is.na(benjamin_b) ~ "Aucun", benjamin_b < 3 ~ "0-2 ans",
                                        benjamin_b < 6 ~ "3-5 ans", TRUE ~ "6 ans ou plus")))
cat("\nPanel :", nrow(pan), "couples suivis d'une année sur l'autre |", sum(pan$naiss), "naissances après l'enquête de N |",
    sum(pan$naiss_concue), "conçues après\n")

# ── §2 Taux de naissance selon la situation en N ───────────────────────────
taux <- bind_rows(
  pan %>% group_by(variable = "Emploi de la femme", modalite = as.character(emploi_femme)) %>%
    summarise(couples = n(), naissances = sum(naiss), taux_pct = 100 * pond(naiss, poids), .groups = "drop"),
  pan %>% group_by(variable = "Emploi de l'homme", modalite = as.character(emploi_homme)) %>%
    summarise(couples = n(), naissances = sum(naiss), taux_pct = 100 * pond(naiss, poids), .groups = "drop"),
  pan %>% group_by(variable = "Part de la femme dans les revenus d'activite", modalite = as.character(part_cl)) %>%
    summarise(couples = n(), naissances = sum(naiss), taux_pct = 100 * pond(naiss, poids), .groups = "drop"))
cat("\nTaux de naissance dans l'année qui suit, selon la situation en N :\n")
print(as.data.frame(taux %>% mutate(taux_pct = round(taux_pct, 2))), row.names = FALSE)

# ── §3 Modèles ─────────────────────────────────────────────────────────────
ECHANTILLONS <- list("Ensemble" = function(d) d,
                     "1er enfant" = function(d) filter(d, rang == "1er enfant"),
                     "2e enfant" = function(d) filter(d, rang == "2e enfant"),
                     "3e enfant ou plus" = function(d) filter(d, rang == "3e enfant ou plus"))
modele <- function(d, y) {
  m <- feols(as.formula(paste(y, "~ emploi_femme + emploi_homme + part_cl + tp_femme +", CTRL, "|", FE)),
             data = d, weights = ~poids, vcov = "hetero")
  ct <- as.data.frame(coeftable(m)); ct$terme <- rownames(ct)
  ct %>% filter(grepl("^(emploi_|part_cl|tp_femme)", terme)) %>%
    transmute(terme, coef_pts = 100 * Estimate, se = 100 * `Std. Error`, p = `Pr(>|t|)`) %>%
    mutate(n = nobs(m), naissances = sum(d[[y]]), taux_pct = 100 * pond(d[[y]], d$poids))
}
modeles <- imap_dfr(c("Naissance apres l'enquete de N" = "naiss", "Naissance concue apres l'enquete de N" = "naiss_concue"),
  function(y, issue) imap_dfr(ECHANTILLONS, function(f, ech)
    modele(f(pan), y) %>% mutate(issue = issue, echantillon = ech, .before = 1)))
cat("\nEffet sur la probabilité de naissance (points ; références : emploi stable, femme 40 à 60 % des revenus) :\n")
print(as.data.frame(modeles %>% filter(!grepl("Non renseigne", terme)) %>%
                      mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
bind_rows(tendances %>% mutate(bloc = "Tendances"),
          appariement %>% select(-donnees) %>% mutate(bloc = "Appariement"),
          taux %>% mutate(bloc = "Taux de naissance"),
          modeles %>% mutate(bloc = "Modeles")) %>%
  relocate(bloc) %>%
  write_csv("Output/erfs_emploi_couple.csv")
cat("Résultats écrits : Output/erfs_emploi_couple.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  P11 · ERFS : la réforme du congé parental de 2015
#  Script d'origine : R/62_erfs_prepare_2015.R
#  Période SRCV : sans objet
#  Rôle : Note ERFS, bilan 3.7, diaporama, synthèse.
#  Écrit dans Output/ : graph_erfs_prepare_2015.png, erfs_prepare_2015.csv
# ════════════════════════════════════════════════════════════════════════════
section("P11", "ERFS : la réforme du congé parental de 2015", {
# ============================================================================
#  ERFS — 62. La réforme du congé parental de 2015 (PreParE)
# ----------------------------------------------------------------------------
#  Pour les enfants nés depuis le 1er janvier 2015, la prestation partagée
#  d'éducation de l'enfant (PreParE) remplace le complément de libre choix
#  d'activité (CLCA). À partir de deux enfants, chaque parent peut être
#  indemnisé 24 mois au plus, dans la limite des 3 ans de l'enfant : une mère
#  seule à prendre le congé perd la troisième année, sauf si le père en prend
#  une. Pour un premier enfant, 6 mois par parent au lieu de 6 mois en tout :
#  rien ne change pour la mère.
#  Double différence : familles de deux enfants ou plus (le benjamin compris)
#  contre familles d'un enfant, benjamin né depuis 2015 contre avant.
#  1. Premier étage : quand le benjamin a 12-23, 24-35 ou 36-47 mois, la mère
#     est-elle en congé parental, en retrait (congé parental ou inactive), à
#     temps partiel pour ses enfants ? Le père prend-il le congé ? Couples sans
#     naissance dans l'année.
#  2. Naissance suivante : probabilité d'une naissance dans l'année, selon
#     l'âge du benjamin né avant elle.
#  Effets fixes communs aux deux groupes (année d'enquête, âge du benjamin en
#  mois), groupe, âge de la femme, diplômes ; des effets propres à chaque
#  groupe rendraient la cohorte du benjamin quasi colinéaire à l'année et à
#  l'âge. Gain d'un enfant de plus et gain au barème de 2014 (script 57) en
#  contrôle, pour la modulation des allocations familiales de 2015, qui touche
#  aussi les familles de deux enfants ou plus ; à 36-47 mois, où le congé était
#  fini dans les deux régimes, l'effet sur la mère sert de placebo. ERFS
#  2008-2023 : le congé parental est repéré de façon homogène depuis 2008.
#  Étude d'événement par année d'enquête, référence 2016 : un benjamin de
#  24-35 mois est né après la réforme à partir de l'enquête de 2017.
#  Sorties : Output/erfs_prepare_2015.csv, Output/graph_erfs_prepare_2015.png
# ============================================================================

bloc_57_preparation()   # df : couples de l'ERFS, contrôles, gains

REFORME <- 2015 * 12 + 1             # janvier 2015, en mois (année x 12 + mois)
TRANCHES <- c("12-23 mois" = 12, "24-35 mois" = 24, "36-47 mois" = 36)
FE <- "annee + age_b + deux + age_f + dipl_femme + dipl_homme"

d <- df %>%
  filter(annee >= 2008, nb_enf_avant >= 1, !is.na(benj_am), !is.na(datref)) %>%
  mutate(age_b = datref - benj_am, cohorte = (benj_am - 1) %/% 12,
         post = benj_am >= REFORME, deux = nb_enf_avant >= 2,
         post_n = as.integer(post), traite = as.integer(post & deux),
         tranche = cut(age_b, c(12, 24, 36, 48), right = FALSE, labels = names(TRANCHES)),
         retrait = cpar_femme | emploi_femme == "Inactivite") %>%
  filter(!is.na(tranche), cohorte >= 2005, cohorte <= 2021)
cat("Couples dont le benjamin a 12 à 47 mois :", nrow(d), "| naissances :", sum(d$naiss01), "\n")

# ── §1 Descriptif : part des mères en congé parental, par cohorte du benjamin
descr <- d %>% filter(naiss01 == 0) %>%
  group_by(groupe = if_else(deux, "Deux enfants ou plus", "Un enfant"), tranche,
           periode = if_else(post, "Benjamin ne depuis 2015", "Benjamin ne avant 2015")) %>%
  summarise(couples = n(), meres_conge_parental_pct = 100 * pond(cpar_femme, poids),
            meres_retrait_pct = 100 * pond(retrait, poids), meres_tp_enfants_pct = 100 * pond(tp_fam_femme, poids),
            peres_conge_parental_pct = 100 * pond(cpar_homme, poids), .groups = "drop")
cat("\nSituation de la mère et du père, couples sans naissance dans l'année :\n")
print(as.data.frame(descr %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §2 Double différence ───────────────────────────────────────────────────
dd <- function(dt, y) {
  m <- feols(as.formula(paste(y, "~ post_n + traite + gain_1k + gain_ref_1k |", FE)),
             data = dt, weights = ~poids, vcov = "hetero")
  tibble(effet_pts = 100 * coef(m)[["traite"]], se = 100 * se(m)[["traite"]], p = pvalue(m)[["traite"]], n = nobs(m),
         moyenne_pct = 100 * pond(dt[[y]][dt$deux & !dt$post], dt$poids[dt$deux & !dt$post]))
}
ISSUES_MERE <- c("Mere en conge parental" = "cpar_femme", "Mere en retrait (conge parental ou inactive)" = "retrait",
                 "Mere a temps partiel pour ses enfants" = "tp_fam_femme", "Pere en conge parental" = "cpar_homme")
premier_etage <- imap_dfr(ISSUES_MERE, function(y, nom) imap_dfr(TRANCHES, function(t0, tr)
  dd(filter(d, naiss01 == 0, tranche == tr), y) %>% mutate(issue = nom, tranche = tr, .before = 1)))
naissances <- bind_rows(
  imap_dfr(TRANCHES, function(t0, tr) dd(filter(d, tranche == tr), "naiss01") %>% mutate(tranche = tr)),
  dd(d, "naiss01") %>% mutate(tranche = "12-47 mois")) %>%
  mutate(issue = "Naissance dans l'annee", .before = 1)
cat("\nDouble différence (deux enfants ou plus × benjamin né depuis 2015), points :\n")
print(as.data.frame(bind_rows(premier_etage, naissances) %>% mutate(across(where(is.double), ~ round(.x, 3)))),
      row.names = FALSE)

# ── §3 Étude d'événement par année d'enquête ───────────────────────────────
evenement <- function(dt, y) {
  m <- feols(as.formula(paste(y, "~ i(annee, deux, ref = 2016) + gain_1k + gain_ref_1k |", FE)),
             data = dt, weights = ~poids, vcov = "hetero")
  ct <- as.data.frame(coeftable(m)); ct$terme <- rownames(ct)
  ct <- ct %>% filter(grepl("^annee::", terme)) %>%
    transmute(terme, annee = as.integer(sub("annee::([0-9]+):.*", "\\1", terme)),
              coef_pts = 100 * Estimate, se = 100 * `Std. Error`)
  test <- function(ans) {
    v <- ct$terme[ct$annee %in% ans]
    wald(m, keep = paste0("^(", paste(gsub("([:.])", "\\\\\\1", v), collapse = "|"), ")$"), print = FALSE)$p
  }
  ct %>% select(-terme) %>% mutate(p_joint_avant = test(2008:2014), p_joint_apres = test(2017:2023))
}
evenements <- bind_rows(
  evenement(filter(d, naiss01 == 0, tranche == "24-35 mois"), "retrait") %>%
    mutate(issue = "Mere en retrait, benjamin de 24-35 mois"),
  evenement(d, "naiss01") %>% mutate(issue = "Naissance dans l'annee, benjamin de 12-47 mois"))
cat("\nÉtude d'événement (deux enfants ou plus contre un enfant, par année d'enquête ; référence 2016) :\n")
print(as.data.frame(evenements %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §4 Graphique ───────────────────────────────────────────────────────────
g <- ggplot(evenements, aes(annee, coef_pts)) +
  annotate("rect", xmin = 2016.5, xmax = 2023.5, ymin = -Inf, ymax = Inf, fill = "#efeeec") +
  geom_hline(yintercept = 0, colour = "#52514e", linewidth = 0.4) +
  geom_linerange(aes(ymin = coef_pts - 1.96 * se, ymax = coef_pts + 1.96 * se), colour = "#2a78d6", linewidth = 0.6) +
  geom_point(colour = "#2a78d6", size = 2.2) +
  facet_wrap(~ issue, nrow = 1, scales = "free_y", labeller = labeller(issue = c(
    "Mere en retrait, benjamin de 24-35 mois" = "Mère en retrait, benjamin de 24-35 mois",
    "Naissance dans l'annee, benjamin de 12-47 mois" = "Naissance dans l'année, benjamin de 12-47 mois"))) +
  scale_x_continuous(breaks = seq(2008, 2023, 3)) +
  labs(x = "Année d'enquête", y = "Écart des familles de deux enfants ou plus\n(points, référence 2016)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.spacing = unit(1.4, "lines"),
        panel.grid.major.y = element_line(colour = "#e6e5e2", linewidth = 0.3),
        strip.text = element_text(colour = "#0b0b0b", size = 10.5, face = "bold"),
        axis.text = element_text(colour = "#52514e"), axis.title = element_text(colour = "#52514e", size = 10))
ggsave("Output/graph_erfs_prepare_2015.png", g, width = 9, height = 3.6, dpi = 250, bg = "white")
cat("\nGraphique écrit : Output/graph_erfs_prepare_2015.png\n")

# ── Sortie ─────────────────────────────────────────────────────────────────
bind_rows(descr %>% mutate(bloc = "Descriptif"),
          premier_etage %>% mutate(bloc = "Premier etage"),
          naissances %>% mutate(bloc = "Naissances"),
          evenements %>% mutate(bloc = "Etude d'evenement")) %>%
  relocate(bloc) %>%
  write_csv("Output/erfs_prepare_2015.csv")
cat("Résultats écrits : Output/erfs_prepare_2015.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  P12 · ERFS : trois vérifications de l'effet du barème
#  Script d'origine : R/63_erfs_bareme_verifications.R
#  Période SRCV : sans objet
#  Rôle : Note ERFS, bilan 3.7, diaporama, synthèse. Réexécute le script 60, comme l'original.
#  Écrit dans Output/ : erfs_bareme_verifications.csv
# ════════════════════════════════════════════════════════════════════════════
section("P12", "ERFS : trois vérifications de l'effet du barème", {
# ============================================================================
#  ERFS — 63. Effet du barème sur les naissances : trois vérifications
# ----------------------------------------------------------------------------
#  Les scripts 57 et 60 concluent que le barème (prestations d'entretien, PAJE,
#  quotient familial) n'a pas d'effet mesurable sur les naissances. Trois
#  points fragiles de cette conclusion sont repris ici.
#
#  1. Inférence. Les erreurs-types des scripts 57 et 60 sont robustes mais non
#     groupées, alors que le barème varie par année, revenu et taille de la
#     famille, et qu'un tiers des couples est interrogé deux années de suite.
#     Les modèles principaux sont réestimés avec des erreurs-types groupées par
#     cellule (année x décile de niveau de vie x nombre d'enfants), par groupe
#     suivi dans le temps (décile x nombre d'enfants, 50 grappes) et par couple
#     (couples appariés d'une année sur l'autre, script 61). Les bornes de la
#     part de la baisse sont recalculées avec la plus prudente.
#  2. Revenu d'avant la naissance. L'ERFS donne les revenus de l'année de la
#     naissance, qu'un congé parental fait baisser. Pour les couples suivis de
#     N à N+1, le gain est resimulé avec les revenus de N (portés en euros de
#     N+1), le statut conjugal de N, le barème de N+1 et les enfants présents
#     avant la naissance. Sur le même échantillon, on compare l'effet estimé
#     avec les revenus de N+1 (la démarche du script 57) et avec ceux de N.
#     Variante : naissances conçues après l'enquête de N.
#  3. Rang de naissance. Où la natalité des couples a-t-elle reculé entre
#     2012-2014 et 2021-2023 : premier, deuxième enfant, suivants ? Recul du
#     taux à chaque rang (brut et à âge de la femme donné), contribution de
#     chaque rang, recul du gain dû au barème à chaque rang, et ce que l'effet
#     estimé par rang en fait attendre.
#
#  ⚠️ Rang = nombre d'enfants de moins de 21 ans présents dans le ménage plus
#     un : ce n'est pas le rang biologique. Seuls les couples sont dans le
#     champ : le recul de la vie en couple n'est pas dans ces décompositions.
#     L'enquête Emploi a été refondue en 2021.
#  Entrées : R/60_erfs_qf_prestations.R (couples, déciles, valeurs sur
#            l'enfance), R/61_erfs_panel.R, R/57_gain_enfant_erfs.py (local)
#  Sorties : Output/gain_enfant_erfs_avant.csv (simulations, cache),
#            Output/erfs_bareme_verifications.csv
# ============================================================================

bloc_60_qf_prestations()   # df (déciles d_nv), d, d23, CTRL, FE, SPECS
bloc_61_panel()            # panel : couples suivis de N à N+1

RANGS <- list("Ensemble" = function(x) x, "1er enfant" = function(x) filter(x, rang3 == "1er enfant"),
              "2e enfant" = function(x) filter(x, rang3 == "2e enfant"),
              "3e enfant ou plus" = function(x) filter(x, rang3 == "3e enfant ou plus"))
baisse_icf <- ICF_2023 / ICF_2014 - 1

# ── §1 Inférence ───────────────────────────────────────────────────────────
#  Couple : les deux observations d'un couple apparié partagent la même
#  grappe ; les couples non appariés (clé incomplète ou ambiguë) restent seuls.
lien <- select(panel, cle, cle_b)
grappes <- function(x) x %>%
  mutate(cellule = paste(annee, d_nv, nb_enf), groupe = paste(d_nv, nb_enf),
         couple = coalesce(lien$cle[match(cle, lien$cle_b)], cle))
df <- grappes(df); d <- grappes(d)
INFERENCES <- list(robuste = "hetero", cellule = ~cellule, groupe = ~groupe, couple = ~couple)

#  Un modèle, plusieurs matrices de variance : coefficient et erreurs-types en points.
ecarts_types <- function(f, data, termes, inferences = INFERENCES) {
  m <- feols(f, data = data, weights = ~poids, vcov = "hetero")
  out <- tibble(terme = termes, coef_pts = 100 * unname(coef(m)[termes]), n = nobs(m))
  for (nom in names(inferences))
    out[[paste0("se_", nom)]] <- 100 * unname(se(m, vcov = inferences[[nom]])[termes])
  out %>% mutate(se_max = do.call(pmax, across(starts_with("se_"))))
}
f_gain <- as.formula(paste("naiss01 ~ gain_1k + gain_ref_1k +", CTRL, "|", FE))
f_vie  <- function(vars, fe) as.formula(paste0("naiss01 ~ ", paste(c(vars, paste0(vars, "_ref")), collapse = " + "),
                                               " + ", CTRL, " | ", fe))
inf_gain <- imap_dfr(list("2005-2023" = 2005:2023, "2014-2023" = 2014:2023), function(ans, per)
  imap_dfr(RANGS, function(f, ech) {
    x <- f(filter(df, annee %in% ans))
    ecarts_types(f_gain, x, "gain_1k") %>%
      mutate(modele = "Gain de la premiere annee", periode = per, echantillon = ech,
             naissances = sum(x$naiss01), .before = 1)
  }))
inf_vie <- imap_dfr(SPECS[c("Reference", "Effets d'annee communs")], function(fe, spec)
  bind_rows(ecarts_types(f_vie(c("pf_vie", "qf_vie"), fe), d, c("pf_vie", "qf_vie")),
            ecarts_types(f_vie("vie", fe), d, "vie")) %>%
    mutate(modele = paste("Valeur sur l'enfance,", spec), periode = "2005-2023", echantillon = "Ensemble",
           naissances = sum(d$naiss01), .before = 1))
inference <- bind_rows(inf_gain, inf_vie) %>%
  mutate(rapport_max_robuste = se_max / se_robuste, p_robuste = 2 * pnorm(-abs(coef_pts / se_robuste)),
         p_max = 2 * pnorm(-abs(coef_pts / se_max)))
cat("\nEffet de 1 000 € (points de probabilité de naissance) et erreurs-types selon les grappes :\n")
print(as.data.frame(inference %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)
cat("Grappes :", n_distinct(df$cellule), "cellules,", n_distinct(df$groupe), "groupes,",
    n_distinct(df$couple), "couples pour", nrow(df), "observations\n")

#  Part de la baisse de l'ICF 2014-2023 : les couples de 2023 au barème de 2014 (script 57, §6)
dg <- pond(d23$gain_ref_1k - d23$gain_1k, d23$poids); p0 <- pond(d23$naiss01, d23$poids)
#  Points pour 1 000 € -> % de la baisse : effet relatif (au taux p) x recul du gain / recul de l'ICF
en_part <- function(pts, p = p0) pts * dg / p / -baisse_icf
part_baisse <- inf_gain %>% filter(echantillon == "Ensemble") %>%
  pivot_longer(c(se_robuste, se_cellule, se_groupe, se_couple), names_to = "inference", values_to = "se",
               names_prefix = "se_") %>%
  transmute(estimation = periode, inference, part_pct = en_part(coef_pts),
            ic_bas = en_part(coef_pts - 1.96 * se), ic_haut = en_part(coef_pts + 1.96 * se))
cat("\nPart de la baisse de l'ICF 2014-2023 imputable au barème (%), selon l'inférence :\n")
print(as.data.frame(part_baisse %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §2 Revenu d'avant la naissance ─────────────────────────────────────────
#  Clés : `<cle de N+1>_avant` = barème de N+1, revenus de N en euros de N+1 ;
#  `<cle de N+1>_avant_b2014` = barème de 2014, revenus de N en euros de 2014.
ligne_avant <- function(p, a, b = NULL) {
  cible <- b %||% (a + 1L)
  p %>% filter(annee == a) %>%
    transmute(cle = paste0(cle_b, "_avant", if (is.null(b)) "" else paste0("_b", b)), legis = cible,
              rev1 = round(deflater(rev1, annee, IPC, base = cible)),
              rev2 = round(deflater(rev2, annee, IPC, base = cible)), conj = conj_sim, ages = ages_b)
}
entree_avant <- map_dfr(sort(unique(panel$annee)),
                        ~ bind_rows(ligne_avant(panel, .x), ligne_avant(panel, .x, BAREME_REF)))
gain_avant <- simuler(entree_avant, "Output/gain_enfant_erfs_avant.csv") %>%
  transmute(cle_b = sub("_avant.*$", "", cle),
            mesure = if_else(grepl("_b[0-9]{4}$", cle), "gain_av_ref_1k", "gain_av_1k"),
            gain = deflater(gain, legis, IPC, base = EUROS) / 1000) %>%
  pivot_wider(names_from = mesure, values_from = gain)

#  Variables de N+1 (suffixe _n1) : celles du script 57 pour la même naissance
VARS_N1 <- c("annee", "gain_1k", "gain_ref_1k", "nv_10k", "age_f", "age_h_cl", "nb_enf", "benjamin_cl",
             "dipl_femme", "dipl_homme", "act_homme", "conj", "statut", "tuu", "region", "d_nv", "age_cl", "rang3")
pb <- panel %>%
  left_join(df %>% select(cle_b = cle, all_of(VARS_N1)) %>% rename_with(~ paste0(.x, "_n1"), -cle_b), by = "cle_b") %>%
  left_join(gain_avant, by = "cle_b") %>%
  mutate(rang3 = rang3_n1,                                       # rang de la naissance suivie
         groupe = paste(d_nv, nb_enf_n1), groupe_n1 = paste(d_nv_n1, nb_enf_n1))
stopifnot(!anyNA(pb$gain_av_1k), !anyNA(pb$gain_av_ref_1k), !anyNA(pb$gain_1k_n1))
cat("\nPanel :", nrow(pb), "couples |", sum(pb$naiss), "naissances après l'enquête de N |", sum(pb$naiss_concue),
    "conçues après\n")

#  Ce que le revenu de l'année de la naissance change au gain mesuré
mesure_gain <- pb %>% group_by(groupe = if_else(naiss == 1, "Naissance", "Pas de naissance")) %>%
  summarise(couples = n(), gain_revenus_n1 = 1000 * pond(gain_1k_n1, poids), gain_revenus_n = 1000 * pond(gain_av_1k, poids),
            ecart_moyen = 1000 * pond(gain_1k_n1 - gain_av_1k, poids),
            ecart_absolu_moyen = 1000 * pond(abs(gain_1k_n1 - gain_av_1k), poids),
            correlation = cov.wt(cbind(gain_1k_n1, gain_av_1k), poids, cor = TRUE)$cor[1, 2],
            revenu_n1_sur_n_pct = 100 * (pond(nv_10k_n1, poids) / pond(nv_10k, poids) - 1), .groups = "drop")
cat("\nGain d'un enfant selon l'année des revenus (€ de 2023 ; niveau de vie hors prestations) :\n")
print(as.data.frame(mesure_gain %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

FE_N1 <- paste0(gsub("(\\w+)", "\\1_n1", FE))                    # tout mesuré en N+1, comme au script 57
#  Mesuré en N, sauf la composition avant la naissance suivie (nombre d'enfants, benjamin : N+1)
FE_N  <- gsub("\\bbenjamin_cl\\b", "benjamin_cl_n1", gsub("\\bnb_enf\\b", "nb_enf_n1", FE, perl = TRUE), perl = TRUE)
MODELES_PANEL <- list(
  "Revenus de N+1 (demarche du script 57)" = list(
    y = "naiss", f = paste("~ gain_1k_n1 + gain_ref_1k_n1 + nv_10k_n1 + I(nv_10k_n1^2) |", FE_N1),
    terme = "gain_1k_n1", grappe = ~groupe_n1, filtre = function(x) x),
  "Revenus de N (avant la naissance)" = list(
    y = "naiss", f = paste("~ gain_av_1k + gain_av_ref_1k +", CTRL, "|", FE_N),
    terme = "gain_av_1k", grappe = ~groupe, filtre = function(x) x),
  "Revenus de N, naissances concues apres l'enquete" = list(
    y = "naiss_concue", f = paste("~ gain_av_1k + gain_av_ref_1k +", CTRL, "|", FE_N),
    terme = "gain_av_1k", grappe = ~groupe, filtre = function(x) x),
  #  Barème connu à la conception : gain du script 57 en N, couples sans naissance en N
  "Revenus et bareme de N, sans naissance en N" = list(
    y = "naiss", f = paste("~ gain_1k + gain_ref_1k +", CTRL, "|", FE_N),
    terme = "gain_1k", grappe = ~groupe, filtre = function(x) filter(x, naiss01 == 0)))
panel_modeles <- imap_dfr(MODELES_PANEL, function(sp, nom) imap_dfr(RANGS, function(f, ech) {
  x <- f(sp$filtre(pb))
  ecarts_types(as.formula(paste(sp$y, sp$f)), x, sp$terme, list(robuste = "hetero", groupe = sp$grappe)) %>%
    mutate(modele = nom, echantillon = ech, naissances = sum(x[[sp$y]]),
           taux_pct = 100 * pond(x[[sp$y]], x$poids), .before = 1)
})) %>%
  #  Part de la baisse : effet rapporté au taux de naissance de l'échantillon (les naissances
  #  conçues après l'enquête ne sont qu'une partie des naissances de l'année)
  mutate(part_baisse_pct = if_else(echantillon == "Ensemble", en_part(coef_pts, taux_pct / 100), NA_real_),
         part_ic_bas = if_else(echantillon == "Ensemble", en_part(coef_pts - 1.96 * se_max, taux_pct / 100), NA_real_),
         part_ic_haut = if_else(echantillon == "Ensemble", en_part(coef_pts + 1.96 * se_max, taux_pct / 100), NA_real_))
cat("\nPanel : effet de 1 000 € de gain annuel sur la probabilité de naissance (points) :\n")
print(as.data.frame(panel_modeles %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §3 Rang de naissance ───────────────────────────────────────────────────
rang_annee <- df %>% group_by(annee) %>% mutate(part = poids / sum(poids)) %>%
  group_by(annee, rang3) %>%
  summarise(part_couples_pct = 100 * sum(part), naissances = sum(naiss01), taux_pct = 100 * pond(naiss01, poids),
            gain = 1000 * pond(gain_1k, poids), gain_bareme_2014 = 1000 * pond(gain_ref_1k, poids), .groups = "drop")
cat("\nTaux de naissance des couples par rang (%) :\n")
print(as.data.frame(rang_annee %>% select(annee, rang3, taux_pct) %>% mutate(taux_pct = round(taux_pct, 2)) %>%
                      pivot_wider(names_from = rang3, values_from = taux_pct)), row.names = FALSE)

#  Décomposition entre deux périodes : T = somme des parts x taux ; pour chaque
#  rang, effet du taux (à part moyenne) et effet de la part (à taux moyen).
AVANT <- 2012:2014; APRES <- 2021:2023
dr <- df %>% filter(annee %in% c(AVANT, APRES)) %>%
  mutate(periode = if_else(annee %in% AVANT, "avant", "apres"),
         age5 = cut(age_femme, c(14, 24, 29, 34, 39, 44, 49)))
parts_taux <- dr %>% group_by(periode) %>% mutate(part = poids / sum(poids)) %>%
  group_by(periode, rang3) %>%
  summarise(part = sum(part), taux = pond(naiss01, poids), naissances = sum(naiss01),
            ecart_bareme = pond(gain_1k - gain_ref_1k, poids), gain_ref = pond(gain_ref_1k, poids), .groups = "drop") %>%
  pivot_wider(names_from = periode, values_from = c(part, taux, naissances, ecart_bareme, gain_ref))
#  Taux d'après à structure par âge de la femme d'avant, dans chaque rang
ages_avant <- dr %>% filter(periode == "avant") %>% group_by(rang3, age5) %>%
  summarise(w = sum(poids), .groups = "drop_last") %>% mutate(w = w / sum(w)) %>% ungroup()
taux_std <- dr %>% filter(periode == "apres") %>% group_by(rang3, age5) %>%
  summarise(taux = pond(naiss01, poids), .groups = "drop") %>%
  inner_join(ages_avant, by = c("rang3", "age5")) %>% group_by(rang3) %>%
  summarise(taux_apres_age_donne = sum(taux * w) / sum(w), .groups = "drop")
total <- with(parts_taux, sum(part_apres * taux_apres) - sum(part_avant * taux_avant))
#  Effet du barème attendu à chaque rang : effet estimé (2005-2023) x recul du gain dû au barème
#  (toutes les naissances, revenus de l'année de la naissance) ; en regard, l'effet estimé sur le
#  panel avec les revenus d'avant la naissance.
effets_rang <- inf_gain %>% filter(periode == "2005-2023", echantillon != "Ensemble") %>%
  select(rang3 = echantillon, effet_pts = coef_pts, effet_se = se_max) %>%
  left_join(panel_modeles %>% filter(modele == "Revenus de N (avant la naissance)") %>%
              select(rang3 = echantillon, effet_revenus_avant_pts = coef_pts, effet_revenus_avant_se = se_max),
            by = "rang3")
rang_decomposition <- parts_taux %>% left_join(taux_std, by = "rang3") %>%
  mutate(rang3 = as.character(rang3)) %>% left_join(effets_rang, by = "rang3") %>%
  transmute(rang = rang3, naissances_avant, naissances_apres,
            part_couples_avant_pct = 100 * part_avant, part_couples_apres_pct = 100 * part_apres,
            taux_avant_pct = 100 * taux_avant, taux_apres_pct = 100 * taux_apres,
            taux_apres_age_donne_pct = 100 * taux_apres_age_donne,
            recul_taux_pct = 100 * (taux_apres / taux_avant - 1),
            recul_taux_age_donne_pct = 100 * (taux_apres_age_donne / taux_avant - 1),
            effet_taux_pts = 100 * (part_avant + part_apres) / 2 * (taux_apres - taux_avant),
            effet_part_pts = 100 * (taux_avant + taux_apres) / 2 * (part_apres - part_avant),
            contribution_pct = 100 * (effet_taux_pts + effet_part_pts) / (100 * total),
            contribution_taux_pct = 100 * effet_taux_pts / (100 * total),
            recul_gain_bareme_eur = -1000 * (ecart_bareme_apres - ecart_bareme_avant),
            recul_gain_bareme_pct = 100 * (ecart_bareme_apres - ecart_bareme_avant) / gain_ref_apres,
            effet_pts, effet_se,
            #  Variation du taux attendue du recul du barème, et sa part dans le recul observé du taux
            attendu_pts = effet_pts * (ecart_bareme_apres - ecart_bareme_avant),
            attendu_bas_pts = (effet_pts + 1.96 * effet_se) * (ecart_bareme_apres - ecart_bareme_avant),
            attendu_haut_pts = (effet_pts - 1.96 * effet_se) * (ecart_bareme_apres - ecart_bareme_avant),
            part_du_recul_pct = 100 * attendu_pts / (100 * (taux_apres - taux_avant)),
            effet_revenus_avant_pts, effet_revenus_avant_se)
cat("\nNatalité des couples par rang,", paste(range(AVANT), collapse = "-"), "->", paste(range(APRES), collapse = "-"),
    ": taux d'ensemble", round(100 * sum(parts_taux$part_avant * parts_taux$taux_avant), 2), "% ->",
    round(100 * sum(parts_taux$part_apres * parts_taux$taux_apres), 2), "% (", round(100 * total, 2), "point )\n")
print(as.data.frame(rang_decomposition %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
bind_rows(inference %>% mutate(bloc = "Inference"),
          part_baisse %>% mutate(bloc = "Part de la baisse selon l'inference"),
          mesure_gain %>% mutate(bloc = "Panel : mesure du gain"),
          panel_modeles %>% mutate(bloc = "Panel : modeles"),
          rang_annee %>% mutate(rang = as.character(rang3), .keep = "unused", bloc = "Rang : par annee"),
          rang_decomposition %>% mutate(bloc = "Rang : decomposition")) %>%
  relocate(bloc) %>%
  write_csv("Output/erfs_bareme_verifications.csv")
cat("\nRésultats écrits : Output/erfs_bareme_verifications.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  P13 · ERFS : gain complet (RSA, prime d'activité, aides au logement)
#  Script d'origine : R/64_erfs_gain_complet.R
#  Période SRCV : sans objet
#  Rôle : Note ERFS, bilan 3.7, diaporama. OpenFisca (R/64_gain_complet_erfs.py) si le cache manque.
#  Écrit dans Output/ : erfs_gain_complet.csv
# ════════════════════════════════════════════════════════════════════════════
section("P13", "ERFS : gain complet (RSA, prime d'activité, aides au logement)", {
# ============================================================================
#  ERFS — 64. Gain complet d'un enfant : RSA, prime d'activité, aides au logement
# ----------------------------------------------------------------------------
#  Le gain d'un enfant des scripts 57 à 63 ne compte que les prestations
#  familiales (allocations familiales, complément familial, PAJE) et l'impôt.
#  Pour les familles modestes, une naissance change aussi le RSA, la prime
#  d'activité et les aides au logement. Ce script les ajoute (OpenFisca local,
#  script 64_gain_complet_erfs.py) et refait les modèles du script 57.
#
#  1. Simulation : écart entre la situation avec et sans nouveau-né, sous le
#     barème de l'année et sous celui de 2014 (revenus et loyers en euros de
#     2014). Revenus d'activité de chaque conjoint en salaires, le reste de
#     leurs revenus imposables en allocations chômage. Statut d'occupation de
#     l'ERFS : locataires du parc privé ou HLM ; propriétaires et accédants
#     sans aide (l'APL accession n'est pas simulée). Zone d'aide au logement
#     déduite de l'unité urbaine : agglomération parisienne en zone 1, reste
#     de l'Île-de-France et unités urbaines de 200 000 habitants ou plus en
#     zone 2, le reste en zone 3. Loyer : observé en 2014-2016 et 2018-2020 ;
#     sinon médiane de 2014-2020 (euros constants) des locataires de même
#     parc, zone et taille de ménage. Le loyer dépasse en général le loyer
#     plafond : c'est le plafond qui compte.
#  2. Contrôle : aides au logement, RSA et prime d'activité simulés face aux
#     montants observés dans l'ERFS.
#  3. Le gain complet par année et par quartile, et son recul entre les
#     barèmes de 2014 et de 2023.
#  4. Modèles du script 57 avec le gain complet, comparés au gain du script
#     57 sur le même échantillon ; erreurs-types robustes et groupées par
#     décile de niveau de vie x nombre d'enfants (la plus prudente retenue).
#  5. Part de la baisse de l'ICF 2014-2023 imputable au barème complet.
#
#  ⚠️ Le RMI n'a pas ses paramètres dans OpenFisca-France avant juin 2009 :
#     champ 2010-2023. Statut d'occupation inconnu pour près de 80 % des
#     couples en 2013 et 2017 : années simulées mais hors des estimations.
#     Ressources du RSA et de la prime d'activité supposées stables dans
#     l'année ; revenus du patrimoine ignorés.
#  Entrées : R/57_erfs_preparation.R (couples, gain du script 57),
#            R/64_gain_complet_erfs.py (OpenFisca, local)
#  Sorties : Output/gain_complet_erfs.csv (simulations, cache),
#            Output/erfs_gain_complet.csv
# ============================================================================

bloc_57_preparation()   # df, simuler(), IPC, pond(), deflater()

ANNEES      <- 2010:2023
SANS_STATUT <- c(2013L, 2017L)
CTRL        <- "nv_10k + I(nv_10k^2)"   # comme au script 57 ; FE : R/57_erfs_preparation.R
COMP_57     <- c("af", "cf", "paje_base", "paje_naissance", "ir")
COMP_64     <- c(COMP_57, "rsa", "ppa", "aide_logement")
vers_annee  <- function(x, an) x * IPC$ipc[match(an, IPC$annee)] / IPC$ipc[IPC$annee == EUROS]
baisse_icf  <- ICF_2023 / ICF_2014 - 1

d <- df %>% filter(annee %in% ANNEES) %>%
  mutate(femme_1   = rev_femme >= rev_homme,
         act1      = round(if_else(femme_1, act_rev_femme, act_rev_homme)),
         act2      = round(if_else(femme_1, act_rev_homme, act_rev_femme)),
         statut_of = case_when(statut == "Locataire prive" ~ "locataire_vide", statut == "Locataire HLM" ~ "locataire_hlm",
                               statut %in% c("Accedant", "Proprietaire") ~ "proprietaire",
                               statut == "Loge gratuitement" ~ "loge_gratuitement", TRUE ~ "non_renseigne"),
         zone      = case_when(tuu == "Agglomeration parisienne" ~ "zone_1",
                               region == "Ile-de-France" | tuu == "200 000 et plus" ~ "zone_2", TRUE ~ "zone_3"),
         taille    = pmin(2L + nb_enf_avant, 5L),
         locataire = statut_of %in% c("locataire_vide", "locataire_hlm"),
         loyer_obs = if_else(locataire & !is.na(loyer) & loyer > 0, loyer, NA_real_))

# ── §1 Loyers et simulation ────────────────────────────────────────────────
loyers_cellule <- d %>% filter(!is.na(loyer_obs)) %>%
  mutate(loyer_23 = deflater(loyer_obs, annee, IPC, base = EUROS)) %>%
  group_by(statut_of, zone, taille) %>%
  summarise(loyer_cellule_23 = wquantile(loyer_23, poids, 0.5), locataires = n(), .groups = "drop")
cat("\nLoyer médian des locataires, 2014-2020 (€ de 2023 par mois) :\n")
print(as.data.frame(loyers_cellule %>% mutate(loyer_cellule_23 = round(loyer_cellule_23))), row.names = FALSE)
d <- d %>% left_join(loyers_cellule %>% select(-locataires), by = c("statut_of", "zone", "taille")) %>%
  mutate(loyer_sim = case_when(!locataire ~ 0, !is.na(loyer_obs) ~ loyer_obs,
                               TRUE ~ vers_annee(loyer_cellule_23, annee)))
stopifnot(!anyNA(d$loyer_sim))

ligne64 <- function(x, b = NULL) {
  en <- function(v) if (is.null(b)) round(v) else round(deflater(v, x$annee, IPC, base = b))
  x %>% transmute(cle = if (is.null(b)) cle else paste0(cle, "_b", b), legis = b %||% annee,
                  rev1 = en(rev1), rev2 = en(rev2), act1 = en(act1), act2 = en(act2),
                  conj = conj_sim, ages, statut = statut_of, loyer = en(loyer_sim), zone)
}
entree <- bind_rows(ligne64(d), ligne64(d, BAREME_REF))
sim64 <- simuler(entree, "Output/gain_complet_erfs.csv", script = "R/64_gain_complet_erfs.py") %>%
  mutate(across(c(all_of(COMP_64), paste0(COMP_64, "_sans"), gain), ~ deflater(.x, legis, IPC, base = EUROS)),
         base = sub("_b[0-9]{4}$", "", cle), ref = grepl("_b[0-9]{4}$", cle))
d <- d %>%
  left_join(sim64 %>% filter(!ref) %>%
              select(cle = base, all_of(COMP_64), ends_with("_sans"), gain) %>%
              rename_with(~ paste0("c_", .x), -cle), by = "cle") %>%
  left_join(sim64 %>% filter(ref) %>% select(cle = base, c_gain_ref = gain), by = "cle") %>%
  mutate(c_gain_restreint = c_af + c_cf + c_paje_base + c_paje_naissance + c_ir,
         c_minima_logement = c_rsa + c_ppa + c_aide_logement,
         gain_c_1k = c_gain / 1000, gain_c_ref_1k = c_gain_ref / 1000)
stopifnot(!anyNA(d$c_gain), !anyNA(d$c_gain_ref))

# ── §2 Contrôle face aux montants observés ─────────────────────────────────
#  Situation observée : avec le nouveau-né s'il y a eu naissance.
controle <- d %>%
  mutate(al_sim = c_aide_logement_sans + naiss01 * c_aide_logement,
         rsa_sim = c_rsa_sans + naiss01 * c_rsa, ppa_sim = c_ppa_sans + naiss01 * c_ppa,
         across(c(prest_logement, prest_rsa, prest_ppa), ~ deflater(.x, annee, IPC, base = EUROS), .names = "{.col}_23")) %>%
  group_by(annee) %>%
  summarise(al_simule = pond(al_sim, poids), al_observe = pond(prest_logement_23, poids),
            al_simule_pct = 100 * pond(al_sim > 0, poids), al_observe_pct = 100 * pond(prest_logement > 0, poids),
            correlation_al = cov.wt(cbind(al_sim, prest_logement_23), poids, cor = TRUE)$cor[1, 2],
            rsa_simule = pond(rsa_sim, poids), rsa_observe = pond(prest_rsa_23, poids),
            rsa_simule_pct = 100 * pond(rsa_sim > 0, poids), rsa_observe_pct = 100 * pond(prest_rsa > 0, poids),
            ppa_simulee = pond(ppa_sim, poids), ppa_observee = pond(prest_ppa_23, poids),
            ppa_simulee_pct = 100 * pond(ppa_sim > 0, poids), ppa_observee_pct = 100 * pond(prest_ppa > 0, poids),
            gain_57 = pond(gain, poids), gain_restreint_64 = pond(c_gain_restreint, poids),
            correlation_gain = cov.wt(cbind(gain, c_gain_restreint), poids, cor = TRUE)$cor[1, 2], .groups = "drop")
cat("\nSimulation et montants observés (€ de 2023 par couple et par an ; % de bénéficiaires) :\n")
print(as.data.frame(controle %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §3 Le gain complet ─────────────────────────────────────────────────────
resume_gain <- function(x) summarise(x, couples = n(), gain_57 = pond(gain, poids),
  gain_complet = pond(c_gain, poids), prestations_familiales = pond(c_af + c_cf + c_paje_base + c_paje_naissance, poids),
  quotient_familial = pond(c_ir, poids), rsa = pond(c_rsa, poids), prime_activite = pond(c_ppa, poids),
  aides_logement = pond(c_aide_logement, poids), part_gain_reduit_pct = 100 * pond(c_minima_logement < -50, poids),
  part_gain_accru_pct = 100 * pond(c_minima_logement > 50, poids),
  gain_complet_bareme_2014 = pond(c_gain_ref, poids), gain_57_bareme_2014 = 1000 * pond(gain_ref_1k, poids),
  .groups = "drop")
gains <- bind_rows(
  d %>% group_by(groupe_resume = as.character(annee)) %>% resume_gain(),
  d %>% filter(annee %in% c(2014, 2023)) %>% group_by(groupe_resume = paste(annee, q_nv)) %>% resume_gain(),
  d %>% filter(annee == 2023) %>% group_by(groupe_resume = paste("2023", rang3)) %>% resume_gain())
cat("\nGain d'un enfant supplémentaire, complet et du script 57 (€ de 2023 par an) :\n")
print(as.data.frame(gains %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §4 Modèles ─────────────────────────────────────────────────────────────
MESURES <- list("Gain du script 57" = c("gain_1k", "gain_ref_1k"),
                "Gain complet" = c("gain_c_1k", "gain_c_ref_1k"))
PERIODES <- list("2010-2023" = setdiff(ANNEES, SANS_STATUT), "2014-2023" = setdiff(2014:2023, SANS_STATUT))
ECHANTILLONS <- list("Ensemble" = function(x) x, "1er enfant" = function(x) filter(x, rang3 == "1er enfant"),
                     "2e enfant" = function(x) filter(x, rang3 == "2e enfant"),
                     "3e enfant ou plus" = function(x) filter(x, rang3 == "3e enfant ou plus"),
                     "Moitie modeste (Q1-Q2)" = function(x) filter(x, q_nv %in% c("Q1", "Q2")),
                     "Moitie aisee (Q3-Q4)" = function(x) filter(x, q_nv %in% c("Q3", "Q4")))
modele <- function(x, vars) {
  m <- feols(as.formula(paste("naiss01 ~", paste(vars, collapse = " + "), "+", CTRL, "|", FE)),
             data = x, weights = ~poids, vcov = "hetero")
  se_r <- se(m)[[vars[1]]]; se_g <- se(m, vcov = ~groupe)[[vars[1]]]; s <- max(se_r, se_g); b <- coef(m)[[vars[1]]]
  tibble(effet_pts = 100 * b, se_robuste = 100 * se_r, se_groupe = 100 * se_g, se = 100 * s,
         p = 2 * pnorm(-abs(b / s)), n = nobs(m), naissances = sum(x$naiss01),
         taux_pct = 100 * pond(x$naiss01, x$poids), gain_moyen = 1000 * pond(x[[vars[1]]], x$poids))
}
modeles <- imap_dfr(PERIODES, function(ans, per) imap_dfr(MESURES, function(vars, mes)
  imap_dfr(ECHANTILLONS, function(f, ech) modele(f(filter(d, annee %in% ans)), vars) %>%
             mutate(periode = per, mesure = mes, echantillon = ech, .before = 1))))
cat("\nEffet de 1 000 € de gain annuel sur la probabilité de naissance (points) :\n")
print(as.data.frame(modeles %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §5 Part de la baisse de l'ICF 2014-2023 ────────────────────────────────
d23 <- filter(d, annee == 2023)
part_baisse <- modeles %>% filter(echantillon == "Ensemble") %>%
  mutate(ecart_gain_euros = if_else(mesure == "Gain complet", pond(d23$c_gain_ref - d23$c_gain, d23$poids),
                                    1000 * pond(d23$gain_ref_1k - d23$gain_1k, d23$poids)),
         p0 = pond(d23$naiss01, d23$poids),
         part_pct = effet_pts / 100 * ecart_gain_euros / 1000 / p0 / -baisse_icf * 100,
         ic_bas = (effet_pts - 1.96 * se) / 100 * ecart_gain_euros / 1000 / p0 / -baisse_icf * 100,
         ic_haut = (effet_pts + 1.96 * se) / 100 * ecart_gain_euros / 1000 / p0 / -baisse_icf * 100) %>%
  select(periode, mesure, ecart_gain_euros, effet_pts, se, part_pct, ic_bas, ic_haut)
cat("\nPart de la baisse de l'ICF 2014-2023 imputable au barème (%) :\n")
print(as.data.frame(part_baisse %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
bind_rows(loyers_cellule %>% mutate(bloc = "Loyers des locataires"),
          controle %>% mutate(bloc = "Simulation et montants observes"),
          gains %>% mutate(bloc = "Gain complet"),
          modeles %>% mutate(bloc = "Modeles"),
          part_baisse %>% mutate(bloc = "Part de la baisse 2014-2023")) %>%
  relocate(bloc) %>%
  write_csv("Output/erfs_gain_complet.csv")
cat("\nRésultats écrits : Output/erfs_gain_complet.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  P14 · Offre d'accueil du jeune enfant et naissances (recensement)
#  Script d'origine : R/65_accueil_jeune_enfant.R
#  Période SRCV : sans objet
#  Rôle : Bilan 3.7, diaporama, synthèse ; part reprise par la décomposition du fichier 3.
#         Lit les extractions du recensement du fichier 1 (L21) et les données Cnaf.
# ════════════════════════════════════════════════════════════════════════════
section("P14", "Offre d'accueil du jeune enfant et naissances (recensement)", {
# ============================================================================
#  65. Offre d'accueil du jeune enfant et naissances : recensement 2014, 2019, 2023
# ----------------------------------------------------------------------------
#  Les scripts 57 à 64 ne mesurent que le barème monétaire. Ici, la politique
#  familiale en nature : les places d'accueil des enfants de moins de 3 ans
#  (crèches, assistantes maternelles, garde à domicile, école à 2 ans), que la
#  Cnaf publie par département et par commune. Elles sont reliées aux couples
#  du recensement (script 48 : département pour tous, commune pour les
#  communes découpées en IRIS), à trois dates.
#
#  1. Offre locale. Mesure : places pour 100 femmes de 20 à 39 ans, et non le
#     taux de couverture (places pour 100 enfants de moins de 3 ans), qui monte
#     mécaniquement quand les naissances baissent. Femmes et enfants par
#     territoire : fichiers détail du recensement.
#       RP 2019 : places 2017-2020 (série historique de la Cnaf) ;
#       RP 2023 : places 2021-2023 (série actuelle raccordée sur 2022) ;
#       RP 2014 : seul le taux global existe (ancienne série, 2013-2015) ; les
#       places en sont déduites (taux x enfants du recensement), calées par
#       département sur le rapport observé en 2017-2020 entre les deux séries.
#       ⚠️ Cette reconstruction n'est PAS fiable d'un département à l'autre :
#       ses places suivent les enfants presque un pour un (corrélation de
#       0,74), contre 0,23 dans les séries annuelles publiées (§1 bis). Elle
#       importe la baisse des naissances dans la mesure de l'offre. Le
#       millésime 2014 ne sert donc qu'au niveau national ; son modèle est
#       gardé pour mémoire (« non retenu »).
#  2. Modèles, 2019 et 2023 : naissance ~ offre + contrôles du script 53 |
#     âge x millésime + territoire. L'effet n'est identifié que par l'évolution
#     de l'offre dans un même territoire. Départements, puis communes de plus
#     de 10 000 habitants avec des effets département x millésime ; ensemble
#     et par mode d'accueil.
#  3. Sens de la causalité : les places suivent-elles les enfants (séries
#     annuelles de la Cnaf) ? La baisse passée des naissances prédit-elle
#     celle de l'offre ?
#  4. Ce que l'évolution de l'offre peut expliquer de la baisse 2019-2023.
#
#  ⚠️ Association à territoire donné, pas une expérience : on ouvre des places
#     là où l'on attend des enfants, et les places d'assistantes maternelles
#     suivent la demande. Places théoriques au 31 décembre, sans les places
#     vacantes. Deux millésimes seulement, qui partagent une année de collecte.
#  Entrées : Data/Couverture accueil enfance/ (Cnaf, data.caf.fr et ancienne
#            série reprise sur web.archive.org), Data/recensement/
#  Sorties : Data/recensement/_extrait/denominateurs_accueil.rds (cache),
#            Output/accueil_jeune_enfant.csv
# ============================================================================

suppressPackageStartupMessages({library(data.table); library(fixest)})
setFixest_nthreads(1); setFixest_notes(FALSE)   # un seul fil : voir R/57_erfs_preparation.R

DIR_CNAF <- file.path("Data", "Couverture accueil enfance")
ANS      <- c("2014", "2019", "2023")
FICHIERS <- c("2014" = "FD_INDCVI_2014.txt", "2019" = "FD_INDCVI_2019.csv", "2023" = "FD_INDCVI_2023.csv")
MODES    <- c("eaje", "prescol", "am", "gad", "total")
pondm    <- function(x, w) sum(x * w) / sum(w)
ville    <- function(code) fcase(startsWith(code, "751"), "75056", startsWith(code, "6938"), "69123",
                                 startsWith(code, "132"), "13055", default = code)

# ── §0 Femmes et enfants par territoire (fichiers détail du recensement) ───
F_DENOM <- file.path(DIR_RP, "_extrait", "denominateurs_accueil.rds")
if (!file.exists(F_DENOM)) {
  denom <- lapply(ANS, function(an) {
    t0 <- Sys.time()
    x <- fread(file.path(DIR_RP, FICHIERS[[an]]), sep = ";", colClasses = "character", showProgress = FALSE,
               select = c("AGEREV", "SEXE", "IPONDI", "DEPT", "IRIS", "METRODOM"))
    x <- x[METRODOM == "M"]
    x[, `:=`(age = as.integer(AGEREV), w = as.numeric(IPONDI))]
    x[, `:=`(f2039 = w * (SEXE == "2" & age >= 20 & age <= 39), enf = w * (age < 3),
             commune = fifelse(substr(IRIS, 1, 1) == "Z", NA_character_, ville(substr(IRIS, 1, 5))))]
    som <- function(by) x[, .(femmes_20_39 = sum(f2039), enfants_m3 = sum(enf), population = sum(w)), by = by]
    cat(an, ": dénominateurs calculés en", round(difftime(Sys.time(), t0, units = "secs")), "s\n")
    list(dep = som("DEPT")[, annee := an], com = som("commune")[!is.na(commune)][, annee := an])
  })
  saveRDS(list(dep = rbindlist(lapply(denom, `[[`, "dep")), com = rbindlist(lapply(denom, `[[`, "com"))), F_DENOM)
}
denom <- readRDS(F_DENOM)
den_dep <- as_tibble(denom$dep) %>% rename(dept = DEPT)
den_com <- as_tibble(denom$com)

# ── §1 Offre d'accueil ─────────────────────────────────────────────────────
#  Places par mode (séries de data.caf.fr). Colonnes repérées par leur rang :
#  année, code, nom, [région], EAJE PSU, hors PSU, EAJE, préscolarisation,
#  assistante maternelle, garde à domicile, accueil individuel, ensemble.
places <- function(f) {
  x <- fread(file.path(DIR_CNAF, f), sep = ";", colClasses = "character", encoding = "UTF-8")
  k <- ncol(x)
  tibble(annee = as.integer(x[[1]]), code = x[[2]],
         eaje = as.numeric(x[[k - 5]]), prescol = as.numeric(x[[k - 4]]), am = as.numeric(x[[k - 3]]),
         gad = as.numeric(x[[k - 2]]), total = as.numeric(x[[k]])) %>%
    mutate(across(all_of(MODES), ~ coalesce(.x, 0)))
}
#  Raccord de la série actuelle (2022-2023) sur la série historique (2017-2022), par territoire et par mode
raccorder <- function(hist, actuel) {
  r <- inner_join(filter(hist, annee == 2022), filter(actuel, annee == 2022), by = "code", suffix = c("_h", "_a")) %>%
    transmute(code, across(ends_with("_h"), ~ if_else(get(sub("_h$", "_a", cur_column())) > 0,
                                                     .x / get(sub("_h$", "_a", cur_column())), 1),
                           .names = "r_{sub('_h$', '', .col)}"))
  suite <- filter(actuel, annee > 2022) %>% inner_join(r, by = "code") %>%
    mutate(across(all_of(MODES), ~ .x * get(paste0("r_", cur_column())))) %>% select(-starts_with("r_"))
  bind_rows(hist, suite)
}
#  Moyenne des années de collecte de chaque millésime : RP 2019 = 2017-2020, RP 2023 = 2021-2023
par_millesime <- function(x) x %>%
  mutate(rp = case_when(annee %in% 2017:2020 ~ "2019", annee %in% 2021:2023 ~ "2023")) %>% filter(!is.na(rp)) %>%
  group_by(code, annee = rp) %>% summarise(across(all_of(MODES), mean), .groups = "drop")

pl_dep <- raccorder(places("nbpla_pe_dep_hist.csv"), places("nbpla_pe_dep.csv"))
pl_com <- bind_rows(places("nbpla_pe_com_hist.csv") %>% mutate(serie = "h"), places("nbpla_pe_com.csv") %>% mutate(serie = "a")) %>%
  mutate(code = ville(code)) %>% group_by(serie, annee, code) %>% summarise(across(all_of(MODES), sum), .groups = "drop")
pl_com <- raccorder(filter(pl_com, serie == "h") %>% select(-serie), filter(pl_com, serie == "a") %>% select(-serie))

france <- pl_dep %>% filter(!grepl("^97|^X", code)) %>% group_by(annee) %>%
  summarise(across(all_of(MODES), sum), .groups = "drop") %>% mutate(annee = as.character(annee))
cat("\nPlaces d'accueil des moins de 3 ans, France métropolitaine (série raccordée) :\n")
print(as.data.frame(france %>% mutate(across(all_of(MODES), round))), row.names = FALSE)

#  Ancienne série : taux de couverture global (places pour 100 enfants de moins de 3 ans)
lire_ancien <- function(an) {
  x <- fread(file.path(DIR_CNAF, "taux_global_2013_2021_archive", paste0("txcouvglo", an, ".csv")), sep = ";",
             colClasses = "character", encoding = "Latin-1", fill = TRUE)
  n <- toupper(names(x)); num <- function(v) suppressWarnings(as.numeric(sub(",", ".", v, fixed = TRUE)))
  col <- function(motif) x[[which(grepl(motif, n))[1]]]
  tibble(annee = an, commune = col("^NUM_?COM$"), dept = col("^NUM_?DEP$"),
         tx_com = num(col("^T.*COM")), tx_dep = num(col("^T.*DEP"))) %>%
    filter(grepl("^[0-9][0-9AB]?[0-9]*$", commune)) %>%                       # en-tête répété, lignes « XX »
    mutate(commune = ville(str_pad(commune, 5, pad = "0")), dept = str_pad(dept, 2, pad = "0"))
}
ancien <- map_dfr(2013:2021, lire_ancien)
anc_dep <- ancien %>% filter(!is.na(tx_dep)) %>% group_by(annee, dept) %>% summarise(tx = first(tx_dep), .groups = "drop")
cat("Ancienne série : codes de département absents du recensement :",
    paste(setdiff(unique(anc_dep$dept), c(unique(den_dep$dept), sprintf("97%d", 1:8))), collapse = " "), "\n")

#  Départements, trois millésimes : places de 2014 = taux x enfants, calées sur 2017-2020
enf <- den_dep %>% select(dept, annee, enfants_m3)
tx_per <- anc_dep %>% mutate(per = case_when(annee %in% 2013:2015 ~ "2014", annee %in% 2017:2020 ~ "2019")) %>%
  filter(!is.na(per)) %>% group_by(dept, annee = per) %>% summarise(tx = mean(tx), .groups = "drop") %>%
  inner_join(enf, by = c("dept", "annee")) %>% mutate(places_taux = tx * enfants_m3 / 100)
pm_dep <- par_millesime(pl_dep) %>% rename(dept = code)
calage <- tx_per %>% filter(annee == "2019") %>% inner_join(filter(pm_dep, annee == "2019"), by = "dept") %>%
  transmute(dept, calage = total / places_taux)
cat("\nRaccord des deux séries en 2017-2020 (places publiées / places déduites du taux), par département :\n")
print(round(quantile(calage$calage, c(0, .1, .25, .5, .75, .9, 1)), 3))
p14 <- tx_per %>% filter(annee == "2014") %>% inner_join(calage, by = "dept") %>%
  transmute(dept, annee, total = places_taux * calage)
offre_dep <- bind_rows(p14, pm_dep) %>% inner_join(den_dep, by = c("dept", "annee")) %>%
  mutate(across(any_of(MODES), ~ 100 * .x / femmes_20_39, .names = "s_{.col}"),
         s_autres = s_prescol + s_gad, taux_couv = 100 * total / enfants_m3)
nat <- offre_dep %>% group_by(annee) %>%
  summarise(departements = n(), places = sum(total), femmes_20_39 = sum(femmes_20_39), enfants_m3 = sum(enfants_m3),
            creches = sum(eaje), assistantes_maternelles = sum(am), .groups = "drop") %>%
  mutate(places_pour_100_femmes = 100 * places / femmes_20_39, taux_couverture = 100 * places / enfants_m3,
         creches_pour_100_femmes = 100 * creches / femmes_20_39, am_pour_100_femmes = 100 * assistantes_maternelles / femmes_20_39)
cat("\nOffre d'accueil par millésime du recensement, France métropolitaine :\n")
print(as.data.frame(nat %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)
disp <- offre_dep %>% select(dept, annee, s_total) %>% pivot_wider(names_from = annee, values_from = s_total, names_prefix = "s") %>%
  mutate(d1419 = s2019 - s2014, d1923 = s2023 - s2019)
cat("\nPlaces pour 100 femmes de 20-39 ans par département : niveau 2019 et variations (quantiles) :\n")
print(round(sapply(disp[c("s2019", "d1419", "d1923")], quantile, c(.05, .25, .5, .75, .95), na.rm = TRUE), 2))

# ── §1 bis La reconstruction de 2014 est-elle fiable ? ─────────────────────
#  Séries annuelles de la Cnaf, 2017-2021 : enfants de moins de 3 ans selon la Cnaf = places publiées /
#  taux de l'ancienne série. On compare, par département, la façon dont les places suivent les enfants
#  dans ces séries et dans la reconstruction 2014 -> 2019.
ann <- pl_dep %>% filter(annee %in% c(2017, 2021), !grepl("^97|^X", code)) %>% rename(dept = code) %>%
  inner_join(anc_dep, by = c("dept", "annee")) %>% mutate(k = 100 * total / tx) %>%
  select(dept, annee, total, eaje, am, k) %>% pivot_wider(names_from = annee, values_from = c(total, eaje, am, k)) %>%
  transmute(dept, d_places = log(total_2021 / total_2017), d_creches = log(eaje_2021 / eaje_2017),
            d_am = log(am_2021 / am_2017), d_enfants = log(k_2021 / k_2017)) %>% filter(if_all(-dept, is.finite))
rec <- tx_per %>% select(dept, annee, tx, enfants_m3) %>% pivot_wider(names_from = annee, values_from = c(tx, enfants_m3)) %>%
  transmute(dept, d_enfants = log(enfants_m3_2019 / enfants_m3_2014), d_places = log(tx_2019 / tx_2014) + d_enfants)
pente <- function(y, x, lib) {
  r <- summary(lm(y ~ x))$coefficients
  tibble(test = lib, coef = r[2, 1], se = r[2, 2], p = r[2, 4], correlation = cor(x, y), n = length(x))
}
suivi <- bind_rows(
  pente(ann$d_places, ann$d_enfants, "Series publiees 2017-2021 : places sur enfants"),
  pente(ann$d_creches, ann$d_enfants, "Series publiees 2017-2021 : creches sur enfants"),
  pente(ann$d_am, ann$d_enfants, "Series publiees 2017-2021 : assistantes maternelles sur enfants"),
  pente(rec$d_places, rec$d_enfants, "Reconstruction 2014-2019 : places sur enfants (non fiable)"))
cat("\nLes places suivent-elles les enfants ? Variations en log par département :\n")
print(as.data.frame(suivi %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

#  Communes de plus de 10 000 habitants, 2019 et 2023, par mode
offre_com <- par_millesime(pl_com) %>% rename(commune = code) %>% inner_join(den_com, by = c("commune", "annee")) %>%
  group_by(commune) %>% filter(n() == 2) %>% ungroup() %>%
  mutate(across(all_of(MODES), ~ 100 * .x / femmes_20_39, .names = "c_{.col}"), c_autres = c_prescol + c_gad)
cat("\nCommunes reliées (présentes en 2019 et 2023) :", n_distinct(offre_com$commune), "\n")

# ── §2 Couples du recensement ──────────────────────────────────────────────
SURF_LIB <- c("1" = "Moins de 30 m2", "2" = "30 a 39 m2", "3" = "40 a 59 m2", "4" = "60 a 79 m2",
              "5" = "80 a 99 m2", "6" = "100 a 119 m2", "7" = "120 m2 ou plus")
COM_NIV <- c("Commune non decoupee en IRIS", "Moins de 20 000 hab.", "20 000 a 99 999 hab.",
             "100 000 hab. ou plus", "Petite couronne", "Paris")
d <- map_dfr(ANS, ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", !is.na(pieces), surf %in% names(SURF_LIB), !is.na(diplome4)) %>%
  mutate(rang = if_else(nb_enf_avant == 0, "1er enfant", "Rang 2 et plus"),
         statut = factor(case_when(stocd == "10" ~ "Proprietaire", stocd == "22" ~ "Locataire HLM",
                                   stocd %in% c("21", "23") ~ "Locataire prive", TRUE ~ "Loge gratuitement")),
         cs6 = if_else(cs %in% as.character(1:6), cs, "Sans"), demenage = iran != "1",
         com_cl = factor(case_when(commune == "75056" ~ "Paris", dept %in% c("92", "93", "94") ~ "Petite couronne",
                                   is.na(pop_commune) ~ "Commune non decoupee en IRIS",
                                   pop_commune < 20000 ~ "Moins de 20 000 hab.", pop_commune < 100000 ~ "20 000 a 99 999 hab.",
                                   TRUE ~ "100 000 hab. ou plus"), levels = COM_NIV),
         nb_enf_cl = factor(pmin(nb_enf_avant, 3)), taille_avant = pmin(inper - naiss01, 10),
         tact_conj = coalesce(tact_conj, "Inconnu"), en_emploi = tact == "11") %>%
  select(annee, poids, naiss01, rang, age_femme, dept, commune, place, diplome4, tact, tact_conj, cs6, statut,
         demenage, com_cl, nb_enf_cl, taille_avant, en_emploi) %>%
  inner_join(select(offre_dep, dept, annee, starts_with("s_"), taux_couv), by = c("dept", "annee"))
cat("\nCouples du recensement reliés à l'offre départementale :\n"); print(count(d, annee, rang))
taux <- bind_rows(d %>% group_by(annee, rang) %>% summarise(taux_pct = 100 * pondm(naiss01, poids), .groups = "drop"),
                  d %>% group_by(annee, rang = "Ensemble") %>% summarise(taux_pct = 100 * pondm(naiss01, poids), .groups = "drop"))
print(as.data.frame(taux %>% pivot_wider(names_from = annee, values_from = taux_pct)))

# ── §3 Modèles ─────────────────────────────────────────────────────────────
CTRL <- "place + diplome4 + tact + tact_conj + cs6 + statut + demenage + com_cl + nb_enf_cl + taille_avant"
RANGS <- list("Ensemble" = function(x) x, "1er enfant" = function(x) filter(x, rang == "1er enfant"),
              "Rang 2 et plus" = function(x) filter(x, rang != "1er enfant"))
estimer <- function(x, vars, fe, grappe, extra = "") {
  m <- feols(as.formula(paste("naiss01 ~", paste(vars, collapse = " + "), extra, "+", CTRL, "|", fe)), data = x,
             weights = ~poids, cluster = grappe)
  ct <- as.data.frame(coeftable(m)); ct$terme <- rownames(ct)
  ct %>% filter(grepl(paste0("^(", paste(vars, collapse = "|"), ")"), terme)) %>%
    transmute(terme, effet_pts = 100 * Estimate, se = 100 * `Std. Error`, p = `Pr(>|t|)`, n = nobs(m),
              naissances = sum(x$naiss01), taux_pct = 100 * pondm(x$naiss01, x$poids))
}
#  A. Départements : places pour 100 femmes, puis taux de couverture (biais mécanique). Référence : 2019 et
#     2023 ; les trois millésimes, avec le niveau reconstruit de 2014, sont gardés pour mémoire (non retenus).
MESURES_DEP <- list("Places pour 100 femmes de 20-39 ans" = "s_total", "Taux de couverture (pour 100 enfants)" = "taux_couv")
PERIODES <- list("2019, 2023" = c("2019", "2023"), "2014, 2019, 2023 (non retenu)" = ANS)
dep_modeles <- imap_dfr(PERIODES, function(ans, per) imap_dfr(MESURES_DEP, function(v, mes) imap_dfr(RANGS, function(f, ech)
  estimer(f(filter(d, annee %in% ans)), v, "age_femme^annee + dept", ~dept) %>%
    mutate(niveau = "Departement", periode = per, mesure = mes, echantillon = ech, .before = 1))))
#  B. Départements, 2019 et 2023, par mode d'accueil ; et selon l'emploi de la femme
d2 <- filter(d, annee != "2014")
dep_modes <- imap_dfr(RANGS, function(f, ech)
  estimer(f(d2), c("s_eaje", "s_am", "s_autres"), "age_femme^annee + dept", ~dept) %>%
    mutate(niveau = "Departement", periode = "2019, 2023", mesure = "Par mode d'accueil", echantillon = ech, .before = 1))
dep_emploi <- imap_dfr(RANGS, function(f, ech)
  estimer(f(d2), c("s_total", "s_total:en_emploi"), "age_femme^annee + dept", ~dept) %>%
    mutate(niveau = "Departement", periode = "2019, 2023", mesure = "Selon l'emploi de la femme", echantillon = ech, .before = 1))
#  C. Communes de plus de 10 000 habitants, 2019 et 2023 : effets commune et département x millésime
dc <- d2 %>% select(-starts_with("s_"), -taux_couv) %>%
  inner_join(select(offre_com, commune, annee, starts_with("c_")), by = c("commune", "annee"))
cat("\nCouples des communes de plus de 10 000 habitants reliées :", nrow(dc), "|", n_distinct(dc$commune), "communes\n")
com_modeles <- bind_rows(
  imap_dfr(RANGS, function(f, ech) estimer(f(dc), "c_total", "age_femme^annee + commune + dept^annee", ~commune) %>%
             mutate(mesure = "Places pour 100 femmes de 20-39 ans", echantillon = ech, .before = 1)),
  imap_dfr(RANGS, function(f, ech) estimer(f(dc), c("c_eaje", "c_am", "c_autres"), "age_femme^annee + commune + dept^annee", ~commune) %>%
             mutate(mesure = "Par mode d'accueil", echantillon = ech, .before = 1))) %>%
  mutate(niveau = "Commune", periode = "2019, 2023", .before = 1)
modeles <- bind_rows(dep_modeles, dep_modes, dep_emploi, com_modeles)
cat("\nEffet d'une place de plus pour 100 femmes de 20-39 ans sur la probabilité de naissance (points) :\n")
print(as.data.frame(modeles %>% mutate(across(where(is.double), ~ round(.x, 4)))), row.names = FALSE)

# ── §4 Sens de la causalité, par département ───────────────────────────────
#  Taux de naissance à caractéristiques données (résidu du modèle sans l'offre), puis variations.
m0 <- feols(as.formula(paste("naiss01 ~", CTRL, "| age_femme^annee")), data = d, weights = ~poids)
agr <- d %>% mutate(res = 100 * resid(m0)) %>% group_by(dept, annee) %>%
  summarise(b = pondm(res, poids), w = sum(poids), s = first(s_total), .groups = "drop") %>%
  pivot_wider(names_from = annee, values_from = c(b, w, s)) %>%
  mutate(db1 = b_2019 - b_2014, db2 = b_2023 - b_2019, ds1 = s_2019 - s_2014, ds2 = s_2023 - s_2019)
dd <- function(f, lib) {
  m <- feols(f, data = agr, weights = ~w_2019, vcov = "hetero"); ct <- coeftable(m)
  tibble(test = lib, coef = ct[2, 1], se = ct[2, 2], p = ct[2, 4], n = nobs(m))
}
causalite <- bind_rows(
  suivi,
  dd(db2 ~ ds2, "Naissances 2019-2023 sur offre 2019-2023 (meme periode)"),
  dd(ds2 ~ db1, "Offre 2019-2023 sur naissances 2014-2019 (les naissances precedent)"))
cat("\nSens de la causalité, par département (points de taux de naissance ; places pour 100 femmes) :\n")
print(as.data.frame(causalite %>% mutate(across(where(is.double), ~ round(.x, 4)))), row.names = FALSE)

# ── §5 Ce que l'évolution de l'offre peut expliquer de la baisse 2019-2023 ──
#  Effet d'une place x variation nationale de l'offre, rapporté à la baisse du taux de naissance des couples.
ds_nat <- diff(nat$places_pour_100_femmes[nat$annee %in% c("2019", "2023")])
s_com <- offre_com %>% group_by(annee) %>% summarise(s = 100 * sum(total) / sum(femmes_20_39), .groups = "drop")
ds_com <- s_com$s[s_com$annee == "2023"] - s_com$s[s_com$annee == "2019"]
part_offre <- modeles %>%
  filter(periode == "2019, 2023", terme %in% c("s_total", "c_total"), mesure == "Places pour 100 femmes de 20-39 ans") %>%
  left_join(taux %>% pivot_wider(names_from = annee, values_from = taux_pct, names_prefix = "taux_") %>%
              rename(echantillon = rang), by = "echantillon") %>%
  mutate(variation_offre = if_else(niveau == "Commune", ds_com, ds_nat), baisse_pts = taux_2023 - taux_2019,
         part_pct = 100 * effet_pts * variation_offre / baisse_pts,
         part_bas = 100 * (effet_pts - 1.96 * se) * variation_offre / baisse_pts,
         part_haut = 100 * (effet_pts + 1.96 * se) * variation_offre / baisse_pts) %>%
  select(niveau, echantillon, effet_pts, se, variation_offre, taux_2019, taux_2023, baisse_pts, part_pct, part_bas, part_haut)
cat("\nPart de la baisse 2019-2023 du taux de naissance des couples associée à l'évolution de l'offre (%) :\n")
print(as.data.frame(part_offre %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── Sortie ─────────────────────────────────────────────────────────────────
ecrire(bind_rows(france %>% mutate(bloc = "Places par annee, France metropolitaine", .before = 1),
                 nat %>% mutate(bloc = "Offre par millesime", .before = 1),
                 taux %>% mutate(bloc = "Taux de naissance des couples", .before = 1),
                 modeles %>% mutate(bloc = "Modeles", .before = 1),
                 causalite %>% mutate(bloc = "Sens de la causalite", .before = 1),
                 part_offre %>% mutate(bloc = "Part de la baisse 2019-2023", .before = 1)),
       "Output/accueil_jeune_enfant.csv")
})

bilan_final()
