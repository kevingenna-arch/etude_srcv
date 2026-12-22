# ============================================================================
#  ÉTUDE 1 — LOGEMENT ET NATALITÉ : le fichier compact
# ----------------------------------------------------------------------------
#  Reproduit les résultats de l'article « La surface fait-elle les naissances ?
#  Logement et fécondité en France, 2014-2025 » et les parties logement du
#  bilan (page, diaporama, synthèse : sections 3.2 à 3.6) : modèles SRCV,
#  seuil de surface, norme de peuplement, coupe et panel, robustesse,
#  décomposition, contre-épreuve du recensement, fluidité résidentielle.
#
#  Fichier ENGENDRÉ par R compact/assembler_compacts.py à partir des scripts
#  de R/ (une section par script, code repris tel quel) : à régénérer après
#  toute modification d'un script plutôt qu'à corriger à la main.
#
#  À LANCER DEPUIS LA RACINE DU PROJET :
#     Rscript "R compact/1_logement.R"
#  En premier : les fichiers 2 et 3 lisent certaines de ses sorties et les
#  extractions du recensement (L21). Durée : près d'une heure (L03 et L10
#  dominent) ; COMPACT_SECTIONS permet de n'en lancer qu'une partie.
#
#  Dépendances : socle R/00_config.R, 00_utils.R, 00_prepa_fecondite.R,
#  00_norme_peuplement.R ; données Data/ (SRCV, recensements) ; DVF+ (DIR_DVF,
#  hors dépôt). Les analyses descriptives des premières notes (scripts 01 à
#  22) ne sont pas reprises : elles restent dans R/ et dans les fichiers A à D
#  du sous-dossier ancien/.
# ============================================================================

# ── Sommaire ───────────────────────────────────────────────────────────────
#  L01  Repondération des vagues 2022 et 2023  (R/47_reponderation_2022_2023.R)  [période 2006]
#  L02  Panel FPR 2022-2025 : logement en t, naissance en t+1  (R/06_panel.R)
#  L03  Surface, rang et statut ; décomposition de la baisse  (R/23_surface_parite_decomposition.R)  [période SRCV]
#  L04  Seuil de surface : tranches et point de rupture  (R/30_seuil_surface.R)  [période SRCV]
#  L05  Robustesse : la mesure de la naissance dans les vagues FPR  (R/28_robustesse_naissance_fpr.R)  [période SRCV]
#  L06  Robustesse : la ZEAT non renseignée de 2014  (R/52_robustesse_zeat.R)  [période 2014]
#  L07  Coupe contre panel : le test décisif  (R/29_coupe_vs_panel.R)  [période SRCV]
#  L08  Panel à horizon long : contrainte ou choix  (R/43_panel_horizon_long.R)  [période 2014]
#  L09  Norme de peuplement : la place pour un enfant de plus  (R/44_norme_peuplement.R)  [période SRCV]
#  L10  Intervalles de confiance de la décomposition (bootstrap)  (R/45_bootstrap_decomposition.R)  [période 2014]
#  L11  Qui vient en premier : le déménagement ou la naissance ?  (R/46_ordre_evenements.R)  [période SRCV]
#  L12  Robustesse : urbanisation et âge du conjoint  (R/36_robustesse_urbain_age_conjoint.R)  [période SRCV]
#  L13  Tests des prédictions du modèle à générations imbriquées  (R/32_tests_modele_olg.R)  [période SRCV]
#  L14  Un effet de composition géographique ?  (R/33_composition_geographique.R)  [période 2006]
#  L15  Le patrimoine financier comme contrôle  (R/24_patrimoine_financier_controle.R)  [période 2006]
#  L16  Indice de prix DVF+ par ZEAT  (R/26_dvf_zeat.R)
#  L17  Robustesse : maison ou appartement, indice DVF+  (R/27_robustesse_typlog_dvf.R)  [période SRCV]
#  L18  Graphiques des conditions de logement par âge  (R/31_graphiques_logement_par_age.R)
#  L19  Ménages logés dans moins de 60 m²  (R/37_fig_sous60_tous_menages.R)
#  L20  Le logement retarde-t-il les naissances ?  (R/35_age_acces_logement.R)  [période 2006]
#  L21  Recensement : extraction des couples féconds  (R/48_recensement_extraction.R)
#  L22  Recensement : les résultats SRCV à l'épreuve (2019, 2023)  (R/49_recensement_tests.R)
#  L23  Recensement sur trois millésimes (2014, 2019, 2023)  (R/53_recensement_trois_vagues.R)
#  L24  Fluidité résidentielle  (R/51_fluidite_residentielle.R)  [période 2006]
#  L25  Crédit, marché et capacité d'achat  (R/54_credit_marche_fluidite.R)  [période 2006]
#  L26  Naissances repoussées ou perdues : le manque de place selon l'âge  (R/55_report_naissances_age.R)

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
#  Bloc partagé bloc_28_variantes
#  Script 28 jusqu'à la ré-estimation : variantes de la naissance, modèles et
#  décomposition sous une variante. Utilisé par L05 (script 28) et L06 (script 52).
# ════════════════════════════════════════════════════════════════════════════
bloc_28_variantes <- bloc({
# ============================================================================
#  SRCV — 28. ROBUSTESSE : LA MESURE DE LA NAISSANCE DANS LES VAGUES FPR
# ----------------------------------------------------------------------------
#  Deux fragilités propres aux vagues 2022-2025, jamais testées jusqu'ici, et
#  qui peuvent l'une et l'autre faire bouger la réponse à la question centrale.
#
#  (1) DOUBLE COMPTAGE. Dans les fichiers FPR la naissance est reconstruite
#      comme « un enfant né en N ou N-1 est présent dans le ménage ». Un enfant
#      né en 2022 est donc compté dans la vague 2022 ET dans la vague 2023 pour
#      les ~68 % de ménages réinterrogés d'une vague à la suivante. Les effets
#      fixes d'année absorbent le niveau, mais pas la composition de qui est
#      compté deux fois. Trois variantes :
#        « né en N »    : fenêtre d'un an, cohorte incomplète (seuls les enfants
#                         nés avant la date d'enquête sont observés) ;
#        « né en N-1 »  : fenêtre d'un an, cohorte complète, la plus proche
#                         d'EVENEMEN_C (naissance dans les douze derniers mois) ;
#        « dédupliqué » : l'enfant né en N-1 n'est compté en N que si le ménage
#                         n'était PAS dans l'échantillon d'analyse en N-1, où il
#                         l'a déjà été. Chaque naissance compte une fois.
#      Dans chaque variante les contrôles pré-naissance (nb_enf_avant,
#      taille_avant) et le rang sont recalculés en cohérence : un couple dont
#      l'enfant né en N-1 n'est plus « une naissance » devient un couple qui a
#      déjà un enfant, ce qui est exact.
#  (2) PONDÉRATION 2022-2023. Les poids de ces deux vagues sont distordus
#      précisément sur les ménages avec nouveau-né (annexe C de l'étude,
#      scripts 17-18). Les modèles les gardaient au motif que les effets fixes
#      d'année absorbent la distorsion ; on ré-estime sans elles.
#
#  Pour chaque variante on ré-estime les spécifications PUBLIÉES du script 23 :
#  l'effet de la surface (+10 m², tableau « effet_surface »), le seuil à 50 m²
#  (tableau « seuil »), l'écart accédant/locataire au premier enfant (M5 du
#  tableau « escalier ») et la décomposition 2010-2025 (linéaire et en seuil,
#  modèle « logement prédéterminé »), y compris la borne haute « sans le canal
#  statut ».
#
#  À LANCER DEPUIS LA RACINE DU PROJET :
#     source("R/28_robustesse_naissance_fpr.R")
#
#  Sortie : Output/robustesse_naissance_fpr.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()

IPC <- charger_ipc()
if (!dir.exists("Output")) dir.create("Output")

BAISSE_RELATIVE <- (ICF_2025 - ICF_BASE) / ICF_BASE      # ICF_* : 00_config.R
ANCIENNETE_MIN  <- 3
SEUILS     <- c(-Inf, 50, 70, 90, 120, Inf)
LIB_SEUILS <- c("Moins de 50 m2", "50 a 69 m2", "70 a 89 m2 (ref.)",
                "90 a 119 m2", "120 m2 et plus")

DONNEES_FEC <- millesimes_prepares(restreindre = TRUE)   # couples, femme 15-49

# ============================================================================
#  §0 — LES VARIANTES DE LA NAISSANCE
# ============================================================================
cat("########## §0 — VARIANTES DE LA MESURE DE LA NAISSANCE ##########\n")

# Par ménage et vague FPR : un enfant né en N ? un enfant né en N-1 ?
# (même clé et même lecture que ajouter_naissance(), 00_utils.R)
naiss_fpr <- imap_dfr(keep(VAGUES, ~ !is.null(.x$naiss_ind)), function(cfg, an) {
  ni <- cfg$naiss_ind; N <- as.integer(an)
  lire_srcv(cfg$ind) %>%
    transmute(id    = trimws(as.character(.data[[ni$cle_ind]])),
              anais = num(.data[[ni$annais]])) %>%
    group_by(id) %>%
    summarise(ne_N  = as.integer(any(anais == N,     na.rm = TRUE)),
              ne_N1 = as.integer(any(anais == N - 1, na.rm = TRUE)),
              .groups = "drop") %>%
    mutate(annee = an)
})

# Ménages présents dans l'échantillon d'analyse à la vague PRÉCÉDENTE : c'est
# là que l'enfant né en N-1 a déjà été compté.
deja_vus <- imap_dfr(DONNEES_FEC, ~ tibble(annee = as.character(as.integer(.y) + 1),
                                          id = unique(.x$id), deja_vu = TRUE))

base <- bind_rows(imap(DONNEES_FEC, ~ .x %>% select(any_of(c(VARS_INTERET, "datent"))))) %>%
  left_join(naiss_fpr, by = c("annee", "id")) %>%
  left_join(deja_vus,  by = c("annee", "id")) %>%
  mutate(annee_num = as.integer(annee),
         est_fpr   = annee %in% vagues_fpr(),
         deja_vu   = coalesce(deja_vu, FALSE),
         ne_N      = coalesce(ne_N, 0L),
         ne_N1     = coalesce(ne_N1, 0L),
         naiss_ref = as.integer(naissance == "Oui"),
         naiss_N   = if_else(est_fpr, ne_N,  naiss_ref),
         naiss_N1  = if_else(est_fpr, ne_N1, naiss_ref),
         naiss_dd  = if_else(est_fpr,
                             as.integer(ne_N == 1L | (ne_N1 == 1L & !deja_vu)),
                             naiss_ref))

# Contrôle de cohérence : la référence DOIT être exactement « né en N ou N-1 ».
ecarts <- with(filter(base, est_fpr), sum(naiss_ref != as.integer(ne_N == 1L | ne_N1 == 1L)))
stopifnot("La reconstruction ne coincide pas avec ajouter_naissance()" = ecarts == 0)

diag <- base %>% filter(est_fpr) %>% group_by(annee) %>%
  summarise(n = n(), reference = sum(naiss_ref), ne_en_N = sum(naiss_N),
            ne_en_N1 = sum(naiss_N1), deduplique = sum(naiss_dd),
            # naissances de la référence qui ne tiennent qu'à un enfant né en
            # N-1 dans un ménage déjà présent en N-1 : comptées deux fois.
            deja_comptees = sum(naiss_ref == 1L & ne_N == 0L & ne_N1 == 1L & deja_vu),
            part_deja_comptees_pct = round(100 * deja_comptees / reference, 1),
            .groups = "drop")
cat("\nAmpleur du double comptage dans les vagues FPR (champ fecond) :\n")
print(as.data.frame(diag), row.names = FALSE)

VARIANTES <- list(
  "Reference (ne en N ou N-1)"   = list(var = "naiss_ref", vagues = names(VAGUES)),
  "Ne en N seulement"            = list(var = "naiss_N",   vagues = names(VAGUES)),
  "Ne en N-1 seulement"          = list(var = "naiss_N1",  vagues = names(VAGUES)),
  "Deduplique (menage x enfant)" = list(var = "naiss_dd",  vagues = names(VAGUES)),
  "Reference, hors 2022-2023"    = list(var = "naiss_ref",
                                        vagues = setdiff(names(VAGUES), c("2022", "2023"))),
  "Deduplique, hors 2022-2023"   = list(var = "naiss_dd",
                                        vagues = setdiff(names(VAGUES), c("2022", "2023"))),
  # Poids 2022 et 2023 recalés par le script 47 (calage sur l'état civil)
  "Reference, poids 2022-2023 recales" = list(var = "naiss_ref", vagues = names(VAGUES),
                                              poids_corriges = TRUE))
POIDS_CORRIGES <- if (file.exists("Output/poids_corriges_2022_2023.csv"))
  read_csv("Output/poids_corriges_2022_2023.csv", show_col_types = FALSE,
           col_types = cols(annee = col_character(), id = col_character(), .default = col_double()))

# Applique une variante : outcome, contrôles pré-naissance et rang recalculés,
# puis exactement les transformations et filtres du script 23.
preparer <- function(v) {
  d <- base %>% filter(annee %in% v$vagues)
  if (isTRUE(v$poids_corriges)) {
    stopifnot("Lancer d'abord le script 47" = !is.null(POIDS_CORRIGES))
    d <- d %>% mutate(id_n = normaliser_id(id)) %>%
      left_join(POIDS_CORRIGES %>% select(annee, id_n = id, poids_corrige), by = c("annee", "id_n")) %>%
      mutate(poids = coalesce(poids_corrige, poids)) %>% select(-id_n, -poids_corrige)
  }
  d %>%
    mutate(naiss01      = .data[[v$var]],
           nb_enf_avant = pmax(nb_enf - naiss01, 0),
           taille_avant = taille - naiss01,
           nb_enfants   = cut(nb_enf_avant, breaks = c(-Inf, 0, 1, 2, Inf),
                              labels = c("0", "1", "2", "3+")),
           rang         = factor(if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+"),
                                 levels = c("1er enfant", "Rang 2+")),
           cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
           niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
           surface_10   = surface / 10,
           nv_10k       = niveau_vie_reel / 10000,
           anciennete   = annee_num - datent,
           across(where(is.factor), ~ factor(as.character(.))),
           statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                                "Proprietaire_non_accedant")),
           rang    = factor(rang, levels = c("1er enfant", "Rang 2+")),
           surf_tr = relevel(factor(cut(surface, SEUILS, labels = LIB_SEUILS, right = FALSE),
                                    levels = LIB_SEUILS), ref = "70 a 89 m2 (ref.)")) %>%
    filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
           !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
           !is.na(poids), poids > 0)
}

# ── Outils communs (identiques au script 23) ────────────────────────────────
des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
ame <- function(m, vars, ...) as_tibble(avg_slopes(m, variables = vars,
                                                   wts = m$prior.weights, ...))
en_points <- function(x) x %>% mutate(across(any_of(c("estimate", "std.error",
                                                      "conf.low", "conf.high")),
                                             ~ 100 * .x))
fit <- function(d, f) {
  d <- droplevels(d)
  svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
}
predire <- function(m, d, w = d$poids)
  weighted.mean(as.numeric(predict(m, newdata = d, type = "response")), w)

F_BASE  <- naiss01 ~ surface_10 + cout_m2_reel + nv_10k + statut3 +
  age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee)
F_POOLE <- update(F_BASE, . ~ . + nb_enfants + taille_avant)
F_RANG1 <- F_BASE
F_TR    <- update(F_POOLE, . ~ . - surface_10 + surf_tr)
F_TR_1  <- update(F_RANG1, . ~ . - surface_10 + surf_tr)
F_M5    <- naiss01 ~ statut3 + age_c + I(age_c^2) + nb_enfants + taille_avant +
  nv_10k + csp + urbain + zeat + surface_10 + cout_m2_reel + factor(annee)

ligne <- function(bloc, lib, d, x, contraste = "surface_10") {
  x %>% en_points() %>%
    transmute(bloc = bloc, echantillon = lib, n = nrow(d), naissances = sum(d$naiss01),
              taux_base_pct = 100 * weighted.mean(d$naiss01, d$poids),
              contraste = if ("contrast" %in% names(x)) contrast else contraste,
              ame_pts = estimate, se = std.error, conf.low, conf.high, p.value)
}

# ── Décomposition 2010-2025 (§5 et §8 du script 23) sous une variante ───────
decomposer_variante <- function(d, di) {
  d10 <- filter(d, annee == ANNEE_BASE); d25 <- filter(d, annee == "2025")
  part_statut <- function(x) prop.table(tapply(x$poids, droplevels(x$statut3), sum))
  p10 <- part_statut(d10); p25 <- part_statut(d25)
  poids_statut <- d25$poids * unname((p10 / p25)[as.character(d25$statut3)])
  retrancher <- function(x) x %>%
    mutate(surf_tr = relevel(factor(cut(surface, SEUILS, labels = LIB_SEUILS, right = FALSE),
                                    levels = LIB_SEUILS), ref = "70 a 89 m2 (ref.)"))
  cf_surface <- d25 %>% mutate(surface = transposer(surface, poids, d10$surface, d10$poids),
                               surface_10 = surface / 10) %>% retrancher()
  cf_prix    <- d25 %>% mutate(cout_m2_reel = transposer(cout_m2_reel, poids,
                                                         d10$cout_m2_reel, d10$poids))
  cf_tout    <- cf_surface %>% mutate(cout_m2_reel = transposer(cout_m2_reel, poids,
                                                                d10$cout_m2_reel, d10$poids))
  modeles <- list("lineaire" = fit(di, F_POOLE), "en seuil" = fit(di, F_TR))
  map_dfr(modeles, function(m) {
    p0 <- predire(m, d25)
    tibble(contraste = c("Surface de 2010", "Prix au m2 de 2010", "Statuts de 2010",
                         "Surface + prix de 2010 (sans les statuts)",
                         "Logement complet de 2010"),
           p_cf = c(predire(m, cf_surface), predire(m, cf_prix),
                    predire(m, d25, poids_statut), predire(m, cf_tout),
                    predire(m, cf_tout, poids_statut))) %>%
      mutate(ecart_relatif_pct = 100 * (p_cf / p0 - 1),
             part = ecart_relatif_pct / (-100 * BAISSE_RELATIVE) * 100)
  }, .id = "spec") %>%
    transmute(bloc = paste0("Decomposition 2010-2025, surface ", spec,
                            " (part de la baisse de l'ICF, %)"),
              echantillon = "Installes 3 ans et plus, predit sur 2025",
              n = nrow(di), naissances = sum(di$naiss01), taux_base_pct = NA_real_,
              contraste, ame_pts = part, se = ecart_relatif_pct,
              conf.low = NA_real_, conf.high = NA_real_, p.value = NA_real_)
}

# ============================================================================
#  §1 — RÉ-ESTIMATION SOUS CHAQUE VARIANTE
# ============================================================================
cat("\n\n########## §1 — RE-ESTIMATION SOUS CHAQUE VARIANTE ##########\n")

estimer_variante <- function(v, nom) {
  t0 <- Sys.time()
  cat("\n=== ", nom, " ===\n")
  d   <- preparer(v)
  d1  <- filter(d, rang == "1er enfant")
  di  <- filter(d, anciennete >= ANCIENNETE_MIN)
  d1i <- filter(d1, anciennete >= ANCIENNETE_MIN)
  cat(sprintf("  %d obs, %d naissances | 1er enfant : %d obs, %d naissances\n",
              nrow(d), sum(d$naiss01), nrow(d1), sum(d1$naiss01)))

  # (a) Effet de la surface, +10 m2 (tableau effet_surface)
  ech_surf <- list("Ensemble" = list(d, F_POOLE), "1er enfant" = list(d1, F_RANG1),
                   "Ensemble - installes 3 ans et plus"   = list(di, F_POOLE),
                   "1er enfant - installes 3 ans et plus" = list(d1i, F_RANG1))
  surf <- imap_dfr(ech_surf, function(x, lib)
    ligne("Surface (+10 m2)", lib, x[[1]], ame(fit(x[[1]], x[[2]]), "surface_10")))

  # (b) Tranches de surface (tableau seuil), premier enfant
  tr <- imap_dfr(list("1er enfant" = d1, "1er enfant - installes 3 ans et plus" = d1i),
                 function(x, lib)
                   ligne("Tranches de surface (vs 70-89 m2)", lib, x, ame(fit(x, F_TR_1), "surf_tr")))

  # (c) Écart accédant / locataire, M5, premier enfant (tableau escalier)
  st <- ligne("Statut, M5 (vs locataire)", "1er enfant", d1, ame(fit(d1, F_M5), "statut3"))

  # (d) Décomposition 2010-2025
  dec <- tryCatch(decomposer_variante(d, di), error = function(e) {
    cat("  !! decomposition impossible :", conditionMessage(e), "\n"); tibble() })

  res <- bind_rows(surf, tr, st, dec) %>% mutate(variante = nom, .before = 1)
  cat(sprintf("  termine en %.0f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  res
}

})


# ────────────────────────────────────────────────────────────────────────────
#  SECTIONS
# ────────────────────────────────────────────────────────────────────────────

# ════════════════════════════════════════════════════════════════════════════
#  L01 · Repondération des vagues 2022 et 2023
#  Script d'origine : R/47_reponderation_2022_2023.R
#  Période SRCV : 2006, défaut de 00_config.R (8 vagues, base 2010)
#  Rôle : Poids corrigés des ménages avec nouveau-né (anomalie de pondération des vagues
#         2022-2023), relus par L05 et L24. Article : poids 2022-2023 recalés.
# ════════════════════════════════════════════════════════════════════════════
section("L01", "Repondération des vagues 2022 et 2023", periode = 2006, {
# ============================================================================
#  SRCV — 47. Repondérer les vagues 2022 et 2023 plutôt que les écarter
# ----------------------------------------------------------------------------
#  Dans ces deux vagues, les ménages avec nouveau-né portent des poids
#  anormalement faibles (annexe C de l'étude) : les statistiques pondérées les
#  écartent. On recale ici leurs poids (calage par raking, package survey)
#  sur deux types de marges :
#   - la STRUCTURE des ménages telle que la donnent les poids d'origine
#     (taille du ménage, âge de la personne de référence, statut d'occupation,
#     ZEAT) : le calage ne la modifie pas ;
#   - le NOMBRE d'enfants nés l'année précédant l'enquête, présents dans les
#     ménages, recalé sur l'état civil (Insee) : naissances de l'année N-1
#     multipliées par le rapport observé dans les vagues saines (2024, 2025)
#     entre ce compte pondéré et l'état civil — ce rapport absorbe les
#     différences de champ (Mayotte, ménages ordinaires, décès infantiles).
#  Contrôles : rapport entre le poids moyen des ménages avec nouveau-né et
#  celui des autres (1,21 à 1,30 de 2006 à 2018), et taux de naissance pondéré
#  des couples du champ, avant et après.
#  Sorties : Output/reponderation_2022_2023.csv (contrôles),
#            Output/poids_corriges_2022_2023.csv (annee, id, poids corrigé)
# ============================================================================

library(survey)

# Naissances de l'état civil, France entière (Insee)
NAISSANCES <- c("2021" = 742052, "2022" = 725997, "2023" = 677803, "2024" = 660787)
ANS <- c("2022", "2023", "2024", "2025")

menages <- map_dfr(ANS, function(an) {
  m <- charger_menages(an, VAGUES[[an]])
  i <- lire_srcv(VAGUES[[an]]$ind); names(i) <- toupper(names(i))
  bebes <- tibble(id = cle_menage_ind(i), anais = num(i$ANAIS)) %>%
    group_by(id) %>%
    summarise(nes_n1 = sum(anais == as.integer(an) - 1, na.rm = TRUE),
              nes_n_n1 = sum(anais >= as.integer(an) - 1, na.rm = TRUE), .groups = "drop")
  m %>% mutate(id = normaliser_id(id)) %>% left_join(bebes, by = "id") %>%
    mutate(nes_n1 = coalesce(nes_n1, 0L), nes_n_n1 = coalesce(nes_n_n1, 0L),
           taille_cl = factor(pmin(taille, 5)),
           age_cl = cut(age_pr, c(-Inf, 29, 39, 49, 64, Inf),
                        labels = c("<30", "30-39", "40-49", "50-64", "65+")),
           statut3 = factor(coalesce(as.character(statut3), "Inconnu")),
           zeat = factor(zeat))
}) %>% filter(!is.na(age_cl), !is.na(taille_cl))

# Rapport compte pondéré / état civil dans les vagues saines
couverture <- menages %>% group_by(annee) %>%
  summarise(enfants_nes_n1 = sum(poids * nes_n1), .groups = "drop") %>%
  mutate(etat_civil = NAISSANCES[as.character(as.integer(annee) - 1)],
         rapport = enfants_nes_n1 / etat_civil)
cat("Enfants nés l'année N-1, compte pondéré et état civil :\n"); print(as.data.frame(couverture))
r_sain <- mean(couverture$rapport[couverture$annee %in% c("2024", "2025")])

# Calage des vagues 2022 et 2023
caler <- function(an) {
  d <- filter(menages, annee == an)
  des <- svydesign(ids = ~1, weights = ~poids, data = d)
  marges <- function(v) { t <- tapply(d$poids, d[[v]], sum); t[t > 0] }
  f <- ~ taille_cl + age_cl + statut3 + zeat + nes_n1
  X <- model.matrix(f, d)
  cible <- colSums(X * d$poids)
  cible["nes_n1"] <- NAISSANCES[as.character(as.integer(an) - 1)] * r_sain
  cal <- calibrate(des, f, population = cible, calfun = "raking", maxit = 200)
  d %>% mutate(poids_corrige = weights(cal))
}
corriges <- bind_rows(caler("2022"), caler("2023"),
                      menages %>% filter(annee %in% c("2024", "2025")) %>% mutate(poids_corrige = poids))

controle <- corriges %>% group_by(annee) %>%
  summarise(rapport_poids_avant = mean(poids[nes_n_n1 > 0]) / mean(poids[nes_n_n1 == 0]),
            rapport_poids_apres = mean(poids_corrige[nes_n_n1 > 0]) / mean(poids_corrige[nes_n_n1 == 0]),
            enfants_nes_n1_avant = sum(poids * nes_n1), enfants_nes_n1_apres = sum(poids_corrige * nes_n1),
            menages_avant = sum(poids), menages_apres = sum(poids_corrige),
            facteur_max = max(poids_corrige / poids), facteur_min = min(poids_corrige / poids),
            .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x, 3)))
cat("\nContrôle du calage :\n"); print(as.data.frame(controle))

# Taux de naissance pondéré des couples du champ (femme de 15 à 49 ans)
activer_cache_prepa()   # (le socle est chargé en tête du fichier)
couples <- bind_rows(millesimes_prepares(restreindre = TRUE)[ANS]) %>%
  mutate(id = normaliser_id(id), naiss01 = as.integer(naissance == "Oui")) %>%
  left_join(corriges %>% select(annee, id, poids_corrige), by = c("annee", "id"))
taux <- couples %>% filter(!is.na(poids_corrige)) %>% group_by(annee) %>%
  summarise(n = n(), taux_brut = 100 * mean(naiss01),
            taux_poids_origine = 100 * weighted.mean(naiss01, poids),
            taux_poids_corriges = 100 * weighted.mean(naiss01, poids_corrige), .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x, 2)))
cat("\nTaux de naissance des couples du champ (%) :\n"); print(as.data.frame(taux))

write_csv(bind_rows(controle %>% mutate(bloc = "Controle du calage", .before = 1),
                    taux %>% mutate(bloc = "Taux de naissance des couples", .before = 1),
                    couverture %>% mutate(bloc = "Couverture des naissances", .before = 1)),
          "Output/reponderation_2022_2023.csv")
write_csv(corriges %>% filter(annee %in% c("2022", "2023")) %>% select(annee, id, poids, poids_corrige),
          "Output/poids_corriges_2022_2023.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L02 · Panel FPR 2022-2025 : logement en t, naissance en t+1
#  Script d'origine : R/06_panel.R
#  Période SRCV : sans objet
#  Rôle : Fichier du panel, relu par L07 (coupe contre panel).
#  Écrit dans Output/ : panel_naissance_logement.csv
# ════════════════════════════════════════════════════════════════════════════
section("L02", "Panel FPR 2022-2025 : logement en t, naissance en t+1", {
# ============================================================================
#  SRCV — Mise en PANEL des vagues FPR 2022-2025 + construction du fichier
#  d'analyse "logement (t) -> naissance (t+1)".
# ----------------------------------------------------------------------------
#  Chaînage des ménages sur DB030 (identifiant panel stable, vérifié : +1 an
#  d'âge de la PR et région constante entre vagues).
#
#  Une ligne = une TRANSITION ménage × (t -> t+1), pour t ∈ {2022,2023,2024} :
#    - Outcome    : naissance entre t et t+1 = un NOUVEL enfant (né en t ou t+1,
#      absent en t) apparaît dans le ménage en t+1  (détection par l'identifiant
#      individu RB030 : présent en t+1, absent en t, ANAIS ∈ {t, t+1}).
#    - Prédicteurs LOGEMENT mesurés en t (donc AVANT la naissance) : surface,
#      nb pièces, coût (HH070), valeur estimée (VFEPP, propriétaires), statut.
#    - Contrôles en t : parité PRÉ-naissance (NENFANTS_t), âge de la femme,
#      revenu, diplôme PR, CSP, nb d'actifs occupés, région, couple.
#
#  ⚠️ Un même ménage apparaît dans plusieurs transitions -> en modélisation
#  (07), regrouper les erreurs-types par ménage (svydesign ids=~id).
#  ⚠️ L'ordre temporel réduit la causalité inverse mais PAS l'anticipation
#  (déménagement en t en prévision d'un enfant en t+1).
#
#  Sortie : Output/panel_naissance_logement.csv
# ============================================================================


# Vagues FPR (2022+), détectées automatiquement depuis 00_config.R : ajouter
# une vague dans la config l'intègre ici sans toucher à ce script.
waves    <- sort(as.integer(vagues_fpr()))
men_path <- map_chr(as.character(waves), chemin_men)
ind_path <- map_chr(as.character(waves), chemin_ind)
stopifnot("Au moins 2 vagues FPR sont nécessaires pour construire des transitions" =
            length(waves) >= 2)

# ── Chargement ménages (variables logement + contrôles), niveau ménage ──────
COLS_MEN <- c("DB030","SURFACE","NPIECES","HH070","REMPR","VFEPPMIN","VFEPPMAX","STOC","EMMENAG",
              "NENFANTS","AGEPR","AGECJ","SEXEPR","SEXECJ","HY020","DIPDETPR","PCSM",
              "NACTOCCUP","ZEAT","COUPLEPR","DB090")

charger_men <- function(path, annee) {
  d <- lire_srcv(path)
  verifier_colonnes(d, COLS_MEN, paste0("(ménages ", annee, ")"))
  d %>% transmute(
    id       = trimws(as.character(DB030)),
    annee    = annee,
    surface  = num(SURFACE),
    npieces  = num(NPIECES),
    # COÛT = charges (HH070) + mensualité d'emprunt (REMPR, NA = pas d'emprunt).
    # HH070 seul exclut le remboursement du capital et sous-estime largement
    # la charge des accédants (438 € vs 850 € de mensualité en 2025).
    rembours = coalesce(num(REMPR), 0),
    cout_log_hors_emprunt = num(HH070),
    cout_log = num(HH070) + coalesce(num(REMPR), 0),
    vfepp    = (num(VFEPPMIN) + num(VFEPPMAX)) / 2,      # valeur estimée résidence (proprios)
    stoc     = trimws(as.character(STOC)),
    emmenag  = num(EMMENAG),
    nenf     = num(NENFANTS),
    agepr    = num(AGEPR), agecj = num(AGECJ),
    sexepr   = trimws(as.character(SEXEPR)), sexecj = trimws(as.character(SEXECJ)),
    revenu   = num(HY020),
    dipl_pr  = trimws(as.character(DIPDETPR)),
    csp      = trimws(as.character(PCSM)),
    nactocc  = num(NACTOCCUP),
    # ZEAT recodée et étiquetée comme partout ailleurs (00_utils.R). Les vagues
    # FPR n'ont aucune non-réponse : pas de modalité "Non renseigne" ici.
    zeat     = recode_zeat(ZEAT),
    couple   = trimws(as.character(COUPLEPR)),
    poids    = num(DB090)
  ) %>% mutate(
    # âge de la femme du ménage (PR ou conjointe ; SEXE : 1=H, 2=F)
    age_femme = case_when(sexepr == "2" ~ agepr, sexecj == "2" ~ agecj, TRUE ~ NA_real_),
    # statut d'occupation binaire (STOC : {1,2,3,6}=proprio/gratuit, {4,5}=locataire)
    proprio = if_else(stoc %in% c("1","2","3","6"), 1L,
                      if_else(stoc %in% c("4","5"), 0L, NA_integer_)),
    statut_occ = factor(proprio, levels = c(0, 1),
                        labels = c("Locataire", "Proprietaire_ou_gratuit")),
    # Statut en 3 postes : locataire / accédant (rembourse) / non accédant
    statut3 = recode_statut3(statut_occ, rembours)
  )
}

# ── Chargement individus (juste ce qu'il faut pour détecter les naissances) ─
charger_ind <- function(path) {
  d <- lire_srcv(path)
  verifier_colonnes(d, c("RB030", "RB040", "ANAIS"), "(fichier individus)")
  d %>% transmute(id  = trimws(as.character(RB040)),
                  pid = trimws(as.character(RB030)),
                  anais = num(ANAIS))
}

men_all <- map2(men_path, waves, charger_men)
ind_all <- map(ind_path, charger_ind)

# ── Construction des transitions t -> t+1 ───────────────────────────────────
transitions <- map_dfr(seq_len(length(waves) - 1), function(k) {
  t <- waves[k]; t1 <- waves[k + 1]
  men_t  <- men_all[[k]]
  men_t1 <- men_all[[k + 1]]
  ind_t  <- ind_all[[k]]
  ind_t1 <- ind_all[[k + 1]]

  # Ménages observés en t ET en t+1
  both <- inner_join(men_t, distinct(men_t1, id), by = "id")

  # Naissance = un individu apparaît en t+1 (absent en t), né en t ou t+1
  pids_t <- ind_t$pid
  bebes  <- ind_t1 %>%
    filter(anais %in% c(t, t1), !(pid %in% pids_t)) %>%
    distinct(id) %>% mutate(naissance = 1L)

  both %>%
    left_join(bebes, by = "id") %>%
    mutate(naissance = coalesce(naissance, 0L),
           annee_t = t, annee_t1 = t1)
})

# ── Variables dérivées pour le modèle ───────────────────────────────────────
# EUROS CONSTANTS 2025 : les transitions couvrent des années différentes ; sans
# déflation, "coût élevé" confondrait niveau réel et millésime. Coûts déflatés
# par l'IPC de l'année N, revenu (HY020, qui porte sur N-1) par celui de N-1.
IPC <- charger_ipc()

panel <- transitions %>%
  # Mensualités aberrantes (> MENSUALITE_MAX, 00_config.R) mesurées en t : transition supprimée.
  filter(rembours <= MENSUALITE_MAX) %>%
  mutate(
    cout_log_reel = deflater(cout_log, annee_t,     IPC, base = 2025),
    revenu_reel   = deflater(revenu,   annee_t - 1, IPC, base = 2025),
    vfepp_reel    = deflater(vfepp,    annee_t,     IPC, base = 2025),
  ) %>%
  mutate(
    parite = cut(nenf, breaks = c(-Inf, 0, 1, 2, Inf), labels = c("0","1","2","3+")),  # PRÉ-naissance
    # Surfaces implausibles -> NA, même règle que 00_prepa_fecondite.R. Le
    # fichier en contient une centaine (2022-2025), dont des années saisies
    # comme surfaces (1960, 2015...) : gardées, elles écrasaient l'effet de la
    # surface et son erreur-type dans 07 et 15.
    surface    = if_else(surface >= 9 & surface <= 400, surface, NA_real_),
    surface_10 = surface / 10,           # pour OR "par +10 m²"
    # Variables monétaires rééchelonnées, en EUROS CONSTANTS 2025
    cout_100   = cout_log_reel / 100,    # par +100 €/mois (réel)
    vfepp_100k = vfepp_reel / 100000,    # par +100 000 € (réel)
    revenu_10k = revenu_reel / 10000,    # par +10 000 €/an (réel)
    cout_m2    = cout_log_reel / if_else(surface >= 9 & surface <= 400, surface, NA_real_),
    proprio_f  = factor(proprio, levels = c(0,1), labels = c("Locataire","Proprietaire")),
    couple_f   = factor(couple == "1", labels = c("Non","Oui")),
    csp        = factor(csp), dipl_pr = factor(dipl_pr), zeat = factor(zeat),
    annee_t    = factor(annee_t)
  ) %>%
  relocate(id, annee_t, annee_t1, naissance)

# ── Diagnostics ──────────────────────────────────────────────────────────────
cat("Transitions (ménages × t->t+1) :", nrow(panel), "\n")
cat("Naissances (t+1) :", sum(panel$naissance), sprintf("(%.2f %%)\n", 100*mean(panel$naissance)))
cat("\nNaissances par transition :\n")
panel %>% group_by(annee_t) %>% summarise(n = n(), naiss = sum(naissance),
          taux = round(100*mean(naissance),2), .groups="drop") %>% print()
cat("\nÀ risque : femmes 15-49 ans, couple :",
    sum(panel$age_femme >= 15 & panel$age_femme <= 49 & panel$couple == "1", na.rm=TRUE), "\n")

# ── Export ───────────────────────────────────────────────────────────────────
if (!dir.exists("Output")) dir.create("Output")
write_csv(panel, "Output/panel_naissance_logement.csv")
cat("\nExporté : Output/panel_naissance_logement.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L03 · Surface, rang et statut ; décomposition de la baisse
#  Script d'origine : R/23_surface_parite_decomposition.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Article : effets de la surface, du coût au m² et du niveau de vie (tab:surface), statuts,
#         décomposition de la baisse, surface linéaire (tab:decompo). Bilan 3.3.
#         Le canal « âge des couples » (poids_relatif_canaux) sert à la décomposition SRCV du fichier 3.
#  Écrit dans Output/ : faits_par_rang.csv, quartiles_surface.csv, natalite_par_rang.csv, escalier_statut.csv, parametrisation_surface.csv, poids_relatif_canaux.csv, contrefactuel_locataires_jeunes.csv, robustesse_periode.csv …
# ════════════════════════════════════════════════════════════════════════════
section("L03", "Surface, rang et statut ; décomposition de la baisse", periode = "SRCV", {
# ============================================================================
#  SRCV — 23. SURFACE, RANG DE NAISSANCE, STATUT D'OCCUPATION
#            et DÉCOMPOSITION DE LA BAISSE DE NATALITÉ 2010-2025
# ----------------------------------------------------------------------------
#  Ce script déplace la focale du TAUX D'EFFORT (02a/02b, résultat nul) vers
#  la QUANTITÉ de logement (surface) et le STATUT d'occupation, et répond à
#  quatre questions :
#
#   §2  L'effet de la surface diffère-t-il pour le PREMIER enfant et pour les
#       rangs suivants ?
#   §3  Le statut de locataire pèse-t-il, une fois l'ÂGE contrôlé ? Et si un
#       effet propriétaire subsiste, est-ce un effet REVENU sous-jacent ?
#       -> escalier de contrôles, l'effet est lu après chaque ajout.
#   §4  L'effet est-il CONTINU selon la géographie (ZEAT) et le degré
#       d'urbanisation (tranche d'unité urbaine) ?
#   §5  Quelle PART de la baisse de la natalité 2010-2025 peut être imputée au
#       logement ? Contrefactuel : on donne aux ménages de 2025 les conditions
#       de logement de 2010 (surface, prix au m², répartition des statuts) et
#       on re-prédit. Trois jeux d'élasticités : association (borne haute),
#       logement prédéterminé (estimation retenue), MDE (borne de puissance).
#
#  À LANCER DEPUIS LA RACINE DU PROJET :
#     source("R/23_surface_parite_decomposition.R")
#
#  Sorties : natalite_par_rang.csv, escalier_statut.csv, gradient_geo.csv,
#            decomposition_natalite.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()

IPC <- charger_ipc()
if (!dir.exists("Output")) dir.create("Output")

# ── Repères externes : la baisse de natalité à expliquer ────────────────────
#  SRCV ne peut PAS servir à mesurer cette baisse : la naissance est lue dans
#  le module "événements" jusqu'en 2018 et RECONSTRUITE depuis le fichier
#  individus à partir de 2022 (fenêtre de deux millésimes). L'écart de niveau
#  entre 2010 et 2025 mêlerait évolution réelle et changement de mesure.
#  On ancre donc le dénominateur sur l'indicateur conjoncturel de fécondité
#  publié par l'Insee, et on n'utilise SRCV que pour les ÉLASTICITÉS et pour
#  l'ÉVOLUTION DES CONDITIONS DE LOGEMENT (mesurées, elles, à l'identique).
#  ICF_BASE et ICF_2025 sont définis dans 00_config.R (source unique, avec la
#  référence Insee). Le 1,58 utilisé dans une première version pour 2025 n'était
#  pas vérifié : l'Insee publie 1,56 (bilan démographique 2025, février 2026).
BAISSE_RELATIVE <- (ICF_2025 - ICF_BASE) / ICF_BASE          # ~ -22,8 %

# ============================================================================
#  §0 — DONNÉES
# ============================================================================
DONNEES_FEC <- millesimes_prepares(restreindre = TRUE)   # couples, femme 15-49

df <- bind_rows(imap(DONNEES_FEC, ~ .x %>% select(any_of(c(VARS_INTERET, "datent"))))) %>%
  mutate(
    annee_num       = as.integer(annee),
    naiss01         = as.integer(naissance == "Oui"),
    cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
    revenu_reel     = deflater(revenu,     annee_num - 1, IPC, base = 2025),
    niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
    surface_10      = surface / 10,
    nv_10k          = niveau_vie_reel / 10000,
    anciennete      = annee_num - datent,
    # RANG : le contrôle doit être PRÉ-naissance (nb_enf_avant), sinon une
    # naissance implique mécaniquement au moins un enfant -> bad control.
    rang            = factor(if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+"),
                             levels = c("1er enfant", "Rang 2+")),
    # Les facteurs conservés en mémoire gardent leurs niveaux vides : on refait
    # l'aller-retour caractère -> facteur, comme dans les fichiers compacts.
    across(where(is.factor), ~ factor(as.character(.))),
    statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                         "Proprietaire_non_accedant")),
    rang    = factor(rang, levels = c("1er enfant", "Rang 2+"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0)

cat("Champ : couples, femme", AGE_MIN, "-", AGE_MAX, "ans |",
    nrow(df), "menages x millesimes |", sum(df$naiss01), "naissances\n")
cat("Repartition par rang :\n"); print(table(df$rang, df$naissance))

des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
# Sur les sous-champs, certains facteurs deviennent constants — `demenage` est
# forcément "Non" chez les ménages installés depuis 3 ans. On retire ces termes
# de la formule plutôt que de laisser model.matrix() échouer.
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
ame <- function(m, vars, ...) as_tibble(avg_slopes(m, variables = vars,
                                                   wts = m$prior.weights, ...))
# Les effets marginaux sont convertis en POINTS de pourcentage.
en_points <- function(x) x %>% mutate(across(any_of(c("estimate", "std.error",
                                                      "conf.low", "conf.high")),
                                             ~ 100 * .x))

# ============================================================================
#  §1 — FAITS : surface, statut et taux de naissance selon le rang
# ----------------------------------------------------------------------------
#  2022 et 2023 sont écartées des TAUX pondérés (anomalie de pondération
#  documentée dans R/17-18 : les ménages avec nouveau-né y portent un poids
#  anormalement faible). Elles restent dans les MODÈLES, où la distorsion est
#  absorbée par les effets fixes d'année.
# ============================================================================
cat("\n\n########## §1 — FAITS DESCRIPTIFS ##########\n")

VAGUES_TAUX <- setdiff(names(DONNEES_FEC), c("2022", "2023"))

faits <- df %>% filter(annee %in% VAGUES_TAUX) %>%
  group_by(annee, rang, statut3) %>%
  summarise(n = n(),
            taux_naiss_pct = 100 * weighted.mean(naiss01, poids),
            surface_moy    = weighted.mean(surface, poids),
            surf_pers_moy  = weighted.mean(surf_pers, poids, na.rm = TRUE),
            cout_m2_reel   = weighted.mean(cout_m2_reel, poids),
            nv_k           = weighted.mean(niveau_vie_reel, poids) / 1000,
            age_moy        = weighted.mean(age_femme, poids),
            .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(as.data.frame(faits), row.names = FALSE)
ecrire(faits, "Output/faits_par_rang.csv")

# Taux de naissance par quartile de surface (pondéré), séparément par rang.
quartiles_surface <- df %>% filter(annee %in% VAGUES_TAUX) %>%
  group_by(rang) %>%
  mutate(q = cut(surface, c(-Inf, wquantile(surface, poids, c(.25, .5, .75)), Inf),
                 labels = c("Q1", "Q2", "Q3", "Q4"))) %>%
  group_by(rang, q) %>%
  summarise(n = n(), surface_med = round(wquantile(surface, poids, .5)),
            taux_naiss_pct = round(100 * weighted.mean(naiss01, poids), 2),
            age_moy = round(weighted.mean(age_femme, poids), 1),
            nv_k = round(weighted.mean(niveau_vie_reel, poids) / 1000, 1),
            part_locataire_pct = round(100 * weighted.mean(statut3 == "Locataire", poids), 1),
            .groups = "drop")
cat("\nTaux de naissance par quartile de surface :\n")
print(as.data.frame(quartiles_surface), row.names = FALSE)
ecrire(quartiles_surface, "Output/quartiles_surface.csv")

# ============================================================================
#  §2 — EFFET DE LA SURFACE PAR RANG DE NAISSANCE
# ----------------------------------------------------------------------------
#  Décomposition prix x quantité : à revenu et prix au m² donnés, `surface_10`
#  mesure la QUANTITÉ de logement consommée.
#  Le modèle du 1er enfant exclut `nb_enfants` (constant par construction) et
#  `taille_avant` (quasi constant : 2 personnes).
# ============================================================================
cat("\n\n########## §2 — SURFACE ET RANG DE NAISSANCE ##########\n")

F_BASE   <- naiss01 ~ surface_10 + cout_m2_reel + nv_10k + statut3 +
  age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee)
F_POOLE  <- update(F_BASE, . ~ . + nb_enfants + taille_avant)
F_RANG1  <- F_BASE
F_RANG2  <- update(F_BASE, . ~ . + nb_enfants + taille_avant)

VARS_LOG <- c("surface_10", "cout_m2_reel", "nv_10k")

estimer_rang <- function(d, f, lib) {
  d <- droplevels(d)
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
  ame(m, VARS_LOG) %>% en_points() %>%
    transmute(echantillon = lib, n = nrow(d), naissances = sum(d$naiss01),
              taux_base_pct = 100 * weighted.mean(d$naiss01, d$poids),
              variable = term, ame_pts = estimate, se = std.error,
              conf.low, conf.high, p.value)
}

res_rang <- bind_rows(
  estimer_rang(df, F_POOLE, "Ensemble"),
  estimer_rang(filter(df, rang == "1er enfant"), F_RANG1, "1er enfant"),
  estimer_rang(filter(df, rang == "Rang 2+"),    F_RANG2, "Rang 2 et plus"))

cat("\nEffets marginaux moyens (points de %) :\n")
print(as.data.frame(res_rang %>% mutate(across(where(is.numeric), ~ round(.x, 4)))),
      row.names = FALSE)

# ── Test formel de la différence entre rangs : interaction ─────────────────
m_int <- svyglm(update(F_POOLE, . ~ . + surface_10:rang + statut3:rang),
                design = des(df), family = quasibinomial(link = "probit"))
cat("\nInteraction surface x rang (coefficients du modele) :\n")
print(as.data.frame(tidy(m_int) %>% filter(str_detect(term, "rang")) %>%
        mutate(across(where(is.numeric), ~ round(.x, 4)))), row.names = FALSE)
cat("\nEffet marginal de la surface PAR RANG (modele unique avec interaction) :\n")
ame_par_rang <- ame(m_int, "surface_10", by = "rang") %>% en_points()
print(as.data.frame(ame_par_rang %>% mutate(across(where(is.numeric), ~ round(.x, 4)))),
      row.names = FALSE)
cat("\nTest de Wald sur l'interaction surface x rang :\n")
print(regTermTest(m_int, ~ surface_10:rang))

# ── Logement PRÉDÉTERMINÉ : le même exercice chez les non-déménageurs ──────
#  L'anticipation est le biais central : on emménage plus grand PARCE QU'on
#  prépare une naissance. Chez les ménages installés depuis >= 3 ans, le
#  logement ne peut plus être une conséquence de la naissance à venir.
ANCIENNETE_MIN <- 3
res_rang_pred <- bind_rows(
  estimer_rang(filter(df, anciennete >= ANCIENNETE_MIN), F_POOLE,
               "Ensemble - installes 3 ans et plus"),
  estimer_rang(filter(df, anciennete >= ANCIENNETE_MIN, rang == "1er enfant"), F_RANG1,
               "1er enfant - installes 3 ans et plus"),
  estimer_rang(filter(df, anciennete >= ANCIENNETE_MIN, rang == "Rang 2+"), F_RANG2,
               "Rang 2 et plus - installes 3 ans et plus"),
  estimer_rang(filter(df, anciennete < ANCIENNETE_MIN), F_POOLE,
               "Ensemble - demenageurs recents"))
cat("\nLogement predetermine (anciennete >= 3 ans) :\n")
print(as.data.frame(res_rang_pred %>% mutate(across(where(is.numeric), ~ round(.x, 4)))),
      row.names = FALSE)

# Part des ménages ayant déménagé récemment, avec et sans naissance : mesure
# directe de l'anticipation.
cat("\nAnticipation : part de menages installes depuis moins de 3 ans\n")
print(as.data.frame(df %>% filter(!is.na(anciennete)) %>%
  group_by(rang, naissance) %>%
  summarise(n = n(),
            part_recents_pct = round(100 * weighted.mean(anciennete < 3, poids), 1),
            .groups = "drop")), row.names = FALSE)

res_rang_tout <- bind_rows(res_rang, res_rang_pred)
ecrire(res_rang_tout, "Output/natalite_par_rang.csv")

# ============================================================================
#  §3 — LE STATUT D'OCCUPATION : ESCALIER DE CONTRÔLES
# ----------------------------------------------------------------------------
#  On part de l'écart BRUT locataire / propriétaire et on ajoute les contrôles
#  un par un. Si l'écart s'effondre à l'ajout du revenu, l'"effet propriétaire"
#  n'est qu'un effet revenu ; s'il s'effondre à l'ajout de l'âge, c'est un
#  effet de cycle de vie.
# ============================================================================
cat("\n\n########## §3 — ESCALIER DE CONTROLES : STATUT D'OCCUPATION ##########\n")

ESCALIER <- list(
  "M0 : statut seul"            = naiss01 ~ statut3 + factor(annee),
  "M1 : + age"                  = naiss01 ~ statut3 + age_c + I(age_c^2) + factor(annee),
  "M2 : + rang et taille"       = naiss01 ~ statut3 + age_c + I(age_c^2) +
    nb_enfants + taille_avant + factor(annee),
  "M3 : + niveau de vie"        = naiss01 ~ statut3 + age_c + I(age_c^2) +
    nb_enfants + taille_avant + nv_10k + factor(annee),
  "M4 : + CSP et geographie"    = naiss01 ~ statut3 + age_c + I(age_c^2) +
    nb_enfants + taille_avant + nv_10k + csp + urbain + zeat + factor(annee),
  "M5 : + logement (surface, prix au m2)" = naiss01 ~ statut3 + age_c + I(age_c^2) +
    nb_enfants + taille_avant + nv_10k + csp + urbain + zeat +
    surface_10 + cout_m2_reel + factor(annee))

escalier_sur <- function(d, lib) {
  d <- droplevels(d)
  imap_dfr(ESCALIER, function(f, nom) {
    m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
    ame(m, "statut3") %>% en_points() %>%
      transmute(echantillon = lib, modele = nom, contraste = contrast,
                ame_pts = estimate, conf.low, conf.high, p.value)
  })
}
res_escalier <- bind_rows(
  escalier_sur(df, "Ensemble"),
  escalier_sur(filter(df, rang == "1er enfant"), "1er enfant"),
  escalier_sur(filter(df, rang == "Rang 2+"),    "Rang 2 et plus"))

cat("\nEcart de probabilite de naissance vs LOCATAIRE (points de %) :\n")
print(as.data.frame(res_escalier %>% mutate(across(where(is.numeric), ~ round(.x, 3)))),
      row.names = FALSE)
ecrire(res_escalier, "Output/escalier_statut.csv")

# Écart d'âge et de revenu entre statuts : ce que l'escalier absorbe.
cat("\nCe que les controles absorbent (moyennes ponderees) :\n")
print(as.data.frame(df %>% group_by(statut3) %>%
  summarise(n = n(), age = round(weighted.mean(age_femme, poids), 1),
            nv_k = round(weighted.mean(niveau_vie_reel, poids) / 1000, 1),
            surface = round(weighted.mean(surface, poids), 1),
            part_1er_enfant_pct = round(100 * weighted.mean(rang == "1er enfant", poids), 1),
            .groups = "drop")), row.names = FALSE)

# ============================================================================
#  §4 — GRADIENT GÉOGRAPHIQUE ET DEGRÉ D'URBANISATION
# ----------------------------------------------------------------------------
#  `densite` (tranche d'unité urbaine en 5 classes) n'est disponible qu'à
#  partir de 2014 : avant, les fichiers ne portent que TAU99, qui mesure des
#  AIRES urbaines et n'est pas comparable (cf. 00_utils.R).
# ============================================================================
cat("\n\n########## §4 — GRADIENT GEOGRAPHIQUE ET URBANISATION ##########\n")

df_d <- df %>% filter(!is.na(densite)) %>% droplevels()
cat("Champ densite (2014+) :", nrow(df_d), "menages,",
    length(unique(df_d$annee)), "millesimes\n")

F_DENS <- naiss01 ~ surface_10 * densite + statut3 * densite + cout_m2_reel +
  nv_10k + nb_enfants + taille_avant + age_c + I(age_c^2) + demenage + csp +
  zeat + factor(annee)
m_dens <- svyglm(F_DENS, design = des(df_d), family = quasibinomial(link = "probit"))

grad_surface <- ame(m_dens, "surface_10", by = "densite") %>% en_points()
grad_statut  <- ame(m_dens, "statut3",    by = "densite") %>% en_points()

cat("\nEffet de la surface (+10 m2) par tranche d'unite urbaine :\n")
print(as.data.frame(grad_surface %>%
        select(densite, estimate, conf.low, conf.high, p.value) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\nEcart de statut vs locataire, par tranche d'unite urbaine :\n")
print(as.data.frame(grad_statut %>%
        select(densite, contrast, estimate, conf.low, conf.high, p.value) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

cat("\nTest de Wald sur les interactions surface x densite :\n")
print(regTermTest(m_dens, ~ surface_10:densite))
cat("\nTest de Wald sur les interactions statut x densite :\n")
print(regTermTest(m_dens, ~ statut3:densite))

# ── Même exercice sur les ZEAT (8 vagues) ──────────────────────────────────
F_ZEAT <- naiss01 ~ surface_10 * zeat + statut3 * zeat + cout_m2_reel + nv_10k +
  nb_enfants + taille_avant + age_c + I(age_c^2) + demenage + csp + urbain +
  factor(annee)
df_z <- df %>% filter(!zeat %in% c("Non renseigne", "Code 6 (2014)")) %>% droplevels()
m_zeat <- svyglm(F_ZEAT, design = des(df_z), family = quasibinomial(link = "probit"))
grad_zeat <- ame(m_zeat, "surface_10", by = "zeat") %>% en_points()
cat("\nEffet de la surface (+10 m2) par ZEAT :\n")
print(as.data.frame(grad_zeat %>% select(zeat, estimate, conf.low, conf.high, p.value) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\nTest de Wald sur les interactions surface x ZEAT :\n")
print(regTermTest(m_zeat, ~ surface_10:zeat))

ecrire(bind_rows(
  grad_surface %>% transmute(dimension = "Tranche d'unite urbaine",
                             variable = "Surface (+10 m2)",
                             zone = as.character(densite),
                             ame_pts = estimate, conf.low, conf.high, p.value),
  grad_statut  %>% transmute(dimension = "Tranche d'unite urbaine",
                             variable = paste("Statut :", contrast),
                             zone = as.character(densite),
                             ame_pts = estimate, conf.low, conf.high, p.value),
  grad_zeat    %>% transmute(dimension = "ZEAT", variable = "Surface (+10 m2)",
                             zone = as.character(zeat),
                             ame_pts = estimate, conf.low, conf.high, p.value)),
  "Output/gradient_geo.csv")

# ============================================================================
#  §5 — QUELLE PART DE LA BAISSE DE NATALITÉ EST IMPUTABLE AU LOGEMENT ?
# ----------------------------------------------------------------------------
#  Contrefactuel rang-préservant : on donne aux ménages de 2025 la distribution
#  de surface et de prix au m² de 2010 (chaque ménage prend la valeur située au
#  MÊME rang pondéré dans la distribution de 2010), et on repondère pour
#  retrouver la répartition des statuts de 2010. On re-prédit la probabilité de
#  naissance avec le MÊME modèle et le MÊME effet fixe d'année : la rupture de
#  mesure de la naissance entre 2018 et 2022 est donc sans effet sur le
#  résultat, seul le dénominateur (la baisse totale) vient de l'Insee.
# ============================================================================
cat("\n\n########## §5 — DECOMPOSITION DE LA BAISSE DE NATALITE ##########\n")

# rang_pondere() et transposer() : 00_utils.R (partagées avec le script 28).

d10 <- df %>% filter(annee == ANNEE_BASE)
d25 <- df %>% filter(annee == "2025")
cat("2010 : n =", nrow(d10), " | 2025 : n =", nrow(d25), "\n")

# Modèle de référence : le modèle poolé du §2, estimé sur les 8 vagues.
m_ref <- svyglm(F_POOLE, design = des(df), family = quasibinomial(link = "probit"))

# Répartition des statuts et conditions moyennes, 2010 vs 2025.
part_statut <- function(d) prop.table(tapply(d$poids, droplevels(d$statut3), sum))
p10 <- part_statut(d10); p25 <- part_statut(d25)
conditions <- tibble(
  grandeur = c("Surface moyenne (m2)", "Surface mediane (m2)",
               "Cout au m2 (EUR/mois, constants 2025)",
               "Part locataires (%)", "Part accedants (%)", "Part non accedants (%)",
               "Age moyen de la femme", "Niveau de vie (kEUR/an/UC)"),
  v2010 = c(weighted.mean(d10$surface, d10$poids), wquantile(d10$surface, d10$poids, .5),
            weighted.mean(d10$cout_m2_reel, d10$poids), 100 * p10[["Locataire"]],
            100 * p10[["Proprietaire_accedant"]], 100 * p10[["Proprietaire_non_accedant"]],
            weighted.mean(d10$age_femme, d10$poids),
            weighted.mean(d10$niveau_vie_reel, d10$poids) / 1000),
  v2025 = c(weighted.mean(d25$surface, d25$poids), wquantile(d25$surface, d25$poids, .5),
            weighted.mean(d25$cout_m2_reel, d25$poids), 100 * p25[["Locataire"]],
            100 * p25[["Proprietaire_accedant"]], 100 * p25[["Proprietaire_non_accedant"]],
            weighted.mean(d25$age_femme, d25$poids),
            weighted.mean(d25$niveau_vie_reel, d25$poids) / 1000)) %>%
  mutate(ecart = v2025 - v2010, across(where(is.numeric), ~ round(.x, 2)))
cat("\nConditions de logement et de vie, 2010 vs 2025 (champ : couples 15-49) :\n")
print(as.data.frame(conditions), row.names = FALSE)

# ── Contrefactuels ─────────────────────────────────────────────────────────
predire <- function(m, d, w = d$poids)
  weighted.mean(as.numeric(predict(m, newdata = d, type = "response")), w)

cf_surface <- d25 %>% mutate(
  surface    = transposer(surface, poids, d10$surface, d10$poids),
  surface_10 = surface / 10)
cf_prix <- d25 %>% mutate(
  cout_m2_reel = transposer(cout_m2_reel, poids, d10$cout_m2_reel, d10$poids))
# Statut : repondération pour retrouver les parts de 2010 (la composition
# change, pas les caractéristiques individuelles).
poids_statut <- d25$poids * unname((p10 / p25)[as.character(d25$statut3)])
cf_tout <- cf_surface %>% mutate(
  cout_m2_reel = transposer(cout_m2_reel, poids, d10$cout_m2_reel, d10$poids))

# « Surface + prix (sans les statuts) » : BORNE HAUTE du logement. Le canal
# statut est le plus exposé à la causalité inverse (l'accession comme acte par
# lequel un couple signale qu'il s'installe, §3.3 de l'étude) : si une part de
# son coefficient est de l'anticipation, le canal compensateur est surestimé et
# le solde « nul » ne l'est plus. Cette ligne donne ce que vaudrait le logement
# sans lui.
decomposer <- function(m, lib) {
  p_obs <- predire(m, d25)
  tibble(modele = lib,
         canal = c("Observe 2025", "Surface de 2010", "Prix au m2 de 2010",
                   "Statuts de 2010",
                   "Surface + prix de 2010 (sans les statuts)",
                   "Logement complet de 2010 (surface + prix + statuts)"),
         p_pct = 100 * c(p_obs, predire(m, cf_surface), predire(m, cf_prix),
                         predire(m, d25, poids_statut),
                         predire(m, cf_tout),
                         predire(m, cf_tout, poids_statut))) %>%
    mutate(ecart_pts = p_pct - 100 * p_obs,
           ecart_relatif_pct = 100 * (p_pct / (100 * p_obs) - 1),
           # Part de la baisse 2010-2025 de l'ICF que ce canal reproduirait.
           part_de_la_baisse_pct = ecart_relatif_pct / (-100 * BAISSE_RELATIVE) * 100)
}

# Modèle "logement prédéterminé" : c'est l'estimation à retenir, la surface
# n'y peut pas être une conséquence de la naissance à venir.
d_pred <- droplevels(filter(df, anciennete >= ANCIENNETE_MIN))
m_pred <- svyglm(elaguer(F_POOLE, d_pred), design = des(d_pred),
                 family = quasibinomial(link = "probit"))

decompo <- bind_rows(
  decomposer(m_ref,  "Association (borne haute)"),
  decomposer(m_pred, "Logement predetermine (retenu)")) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
cat("\nContrefactuels :\n"); print(as.data.frame(decompo), row.names = FALSE)

# ── Borne de puissance : et si le vrai effet valait le MDE ? ───────────────
#  L'effet le plus petit que l'échantillon des non-déménageurs pourrait
#  détecter (alpha = 5 %, puissance 80 %). Au-delà, on l'aurait vu.
Z_MDE <- qnorm(0.975) + qnorm(0.80)
se_surface_pred <- res_rang_pred %>%
  filter(echantillon == "Ensemble - installes 3 ans et plus",
         variable == "surface_10") %>% pull(se)
mde_surface      <- Z_MDE * se_surface_pred
delta_surface_m2 <- weighted.mean(d25$surface, d25$poids) -
                    weighted.mean(d10$surface, d10$poids)
taux_ref_pct     <- 100 * weighted.mean(d25$naiss01, d25$poids)
effet_max_pts    <- abs(delta_surface_m2 / 10 * mde_surface)
borne_mde <- tibble(
  grandeur = c("Ecart de surface 2025-2010 (m2)",
               "MDE de l'effet surface (pts pour +10 m2)",
               "Effet maximal non detectable (pts)",
               "Taux de naissance de reference (%)",
               "Effet maximal en % du taux de naissance",
               "Part maximale de la baisse imputable a la surface (%)"),
  valeur = c(delta_surface_m2, mde_surface, effet_max_pts, taux_ref_pct,
             100 * effet_max_pts / taux_ref_pct,
             (100 * effet_max_pts / taux_ref_pct) / (-100 * BAISSE_RELATIVE) * 100)) %>%
  mutate(valeur = round(valeur, 3))
cat("\nBorne de puissance (MDE) :\n"); print(as.data.frame(borne_mde), row.names = FALSE)

ecrire(bind_rows(
  conditions %>% transmute(bloc = "Conditions 2010 vs 2025", cle = grandeur,
                           v2010, v2025, valeur = ecart),
  decompo    %>% transmute(bloc = paste("Contrefactuel -", modele), cle = canal,
                           valeur = ecart_relatif_pct, part = part_de_la_baisse_pct),
  borne_mde  %>% transmute(bloc = "Borne de puissance (MDE)", cle = grandeur, valeur)),
  "Output/decomposition_natalite.csv")

cat("\n\n=== 23 termine. Baisse de l'ICF a expliquer :",
    round(100 * BAISSE_RELATIVE, 1), "% entre 2010 et 2025 (Insee). ===\n")

# ============================================================================
#  §6 — CE À QUOI LA CONCLUSION TIENT
# ----------------------------------------------------------------------------
#  (a) PARAMÉTRISATION. « +10 m² » n'a pas le même sens selon ce qu'on tient
#      fixe. À PRIX AU M² constant, c'est « habiter plus grand en payant plus »
#      (arbitrage de niveau de vie). À BUDGET TOTAL constant, c'est « habiter
#      plus grand pour le même loyer », donc plus loin ou moins bien situé.
#      R/15 (panel) tenait le budget total fixe et trouvait zéro ; le §2 tient
#      le prix au m² fixe et trouve un effet. On teste ici les deux
#      paramétrisations sur le MÊME échantillon.
#  (b) POIDS RELATIF. Le logement n'est qu'un candidat parmi d'autres : on
#      refait le contrefactuel du §5 sur l'ÂGE et sur le NIVEAU DE VIE, pour
#      savoir ce que le logement pèse face au vieillissement du champ fécond.
#  (c) SOUS-POPULATION EXPOSÉE. Les conditions de logement ne se sont dégradées
#      que chez les locataires de moins de 40 ans : on y refait le
#      contrefactuel, puis on le ramène au poids du groupe dans le champ.
# ============================================================================
cat("\n\n########## §6 — CE A QUOI LA CONCLUSION TIENT ##########\n")

# ── (a) Les deux paramétrisations, même échantillon ────────────────────────
df <- df %>% mutate(cout_100 = deflater(cout_log, annee_num, IPC, base = 2025) / 100)
F_BUDGET <- update(F_POOLE, . ~ . - cout_m2_reel + cout_100)

comparer_param <- function(d, lib) {
  d <- droplevels(d)
  bind_rows(
    ame(svyglm(elaguer(F_POOLE, d), design = des(d),
               family = quasibinomial(link = "probit")), "surface_10") %>%
      en_points() %>% mutate(parametrisation = "A prix au m2 constant"),
    ame(svyglm(elaguer(F_BUDGET, d), design = des(d),
               family = quasibinomial(link = "probit")), "surface_10") %>%
      en_points() %>% mutate(parametrisation = "A budget total constant")) %>%
    transmute(echantillon = lib, n = nrow(d), naissances = sum(d$naiss01),
              parametrisation, ame_pts = estimate, se = std.error,
              conf.low, conf.high, p.value)
}
res_param <- bind_rows(
  comparer_param(df, "Ensemble"),
  comparer_param(filter(df, anciennete >= ANCIENNETE_MIN), "Installes 3 ans et plus"),
  comparer_param(filter(df, rang == "1er enfant"), "1er enfant"),
  comparer_param(filter(df, rang == "1er enfant", anciennete >= ANCIENNETE_MIN),
                 "1er enfant, installes 3 ans et plus")) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4)))
cat("\n(a) Effet de +10 m2 selon ce qu'on tient fixe :\n")
print(as.data.frame(res_param), row.names = FALSE)
ecrire(res_param, "Output/parametrisation_surface.csv")

# ── (b) Logement, âge, niveau de vie : contrefactuels comparables ──────────
#  L'âge est transposé À PARITÉ DONNÉE (dans chaque classe de nb_enfants) :
#  transposé sur l'ensemble du champ, il donnerait à des ménages rajeunis la
#  parité élevée de leurs aînés, combinaison qui n'existe pas en 2010 et qui
#  gonflerait le contrefactuel. Reste que l'exercice ne dit rien de causal :
#  l'âge et le niveau de vie ne sont pas des leviers, ce sont des repères.
transposer_par <- function(x, w, g, x_ref, w_ref, g_ref, n_min = 30) {
  out <- x
  for (lv in unique(as.character(g[!is.na(g)]))) {
    i <- which(as.character(g) == lv); j <- which(as.character(g_ref) == lv)
    if (length(j) >= n_min) out[i] <- transposer(x[i], w[i], x_ref[j], w_ref[j])
  }
  out
}
cf_age <- d25 %>% mutate(
  age_femme = transposer_par(age_femme, poids, nb_enfants,
                             d10$age_femme, d10$poids, d10$nb_enfants),
  age_c     = (age_femme - 30) / 10)
cf_nv <- d25 %>% mutate(
  niveau_vie_reel = transposer(niveau_vie_reel, poids, d10$niveau_vie_reel, d10$poids),
  nv_10k          = niveau_vie_reel / 10000)

poids_relatif <- function(m, lib) {
  p_obs <- predire(m, d25)
  tibble(modele = lib,
         canal = c("Logement (surface + prix + statuts) de 2010",
                   "Structure par age de 2010", "Niveau de vie de 2010"),
         p_pct = 100 * c(predire(m, cf_tout, poids_statut), predire(m, cf_age),
                         predire(m, cf_nv))) %>%
    mutate(ecart_relatif_pct = 100 * (p_pct / (100 * p_obs) - 1),
           part_de_la_baisse_pct = ecart_relatif_pct / (-100 * BAISSE_RELATIVE) * 100)
}
res_poids <- bind_rows(poids_relatif(m_ref,  "Association (borne haute)"),
                       poids_relatif(m_pred, "Logement predetermine (retenu)")) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
cat("\n(b) Ce que chaque canal reproduirait de la baisse 2010-2025 :\n")
print(as.data.frame(res_poids), row.names = FALSE)
ecrire(res_poids, "Output/poids_relatif_canaux.csv")

# ── (c) Là où le logement s'est vraiment dégradé : locataires de < 40 ans ──
loc10 <- d10 %>% filter(statut3 == "Locataire", age_femme < 40)
loc25 <- d25 %>% filter(statut3 == "Locataire", age_femme < 40)
part_groupe <- sum(loc25$poids) / sum(d25$poids)
cat("\n(c) Locataires de moins de 40 ans : n2010 =", nrow(loc10),
    "| n2025 =", nrow(loc25),
    sprintf("| part du champ en 2025 : %.1f %%\n", 100 * part_groupe))
cat("    Surface moyenne :", round(weighted.mean(loc10$surface, loc10$poids), 1), "->",
    round(weighted.mean(loc25$surface, loc25$poids), 1), "m2\n")
cat("    Cout au m2 :", round(weighted.mean(loc10$cout_m2_reel, loc10$poids), 2), "->",
    round(weighted.mean(loc25$cout_m2_reel, loc25$poids), 2), "EUR/mois\n")

cf_loc <- loc25 %>% mutate(
  surface      = transposer(surface, poids, loc10$surface, loc10$poids),
  surface_10   = surface / 10,
  cout_m2_reel = transposer(cout_m2_reel, poids, loc10$cout_m2_reel, loc10$poids))
res_loc <- map_dfr(list("Association (borne haute)" = m_ref,
                        "Logement predetermine (retenu)" = m_pred),
  function(m) {
    p0 <- predire(m, loc25); p1 <- predire(m, cf_loc)
    tibble(p_obs_pct = 100 * p0, p_cf_pct = 100 * p1,
           ecart_relatif_pct = 100 * (p1 / p0 - 1),
           # Ramené à l'ensemble du champ : le groupe ne pèse qu'une fraction.
           effet_sur_le_champ_pct = 100 * (p1 - p0) * part_groupe / predire(m, d25),
           part_de_la_baisse_pct = (100 * (p1 - p0) * part_groupe / predire(m, d25)) /
             (-100 * BAISSE_RELATIVE) * 100)
  }, .id = "modele") %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
cat("\n    Contrefactuel restreint aux locataires de moins de 40 ans :\n")
print(as.data.frame(res_loc), row.names = FALSE)
ecrire(res_loc, "Output/contrefactuel_locataires_jeunes.csv")

# ── Convergence des modèles utilisés ───────────────────────────────────────
cat("\nConvergence :",
    paste(c("m_ref", "m_pred", "m_int", "m_dens", "m_zeat"),
          c(m_ref$converged, m_pred$converged, m_int$converged,
            m_dens$converged, m_zeat$converged), sep = "=", collapse = " | "), "\n")

# ============================================================================
#  §7 — ROBUSTESSE ET FORME DU LIEN
# ----------------------------------------------------------------------------
#  (a) La définition de la naissance change entre 2018 et 2022 (module
#      « événements » puis reconstruction depuis le fichier individus). On
#      ré-estime séparément de part et d'autre de la rupture : si l'effet de
#      la surface tenait à la définition, il ne survivrait pas aux deux.
#  (b) FORME. Le §1 suggère un SEUIL plutôt qu'une pente : chez les couples
#      sans enfant, le quartile le plus petit décroche, les trois autres se
#      tiennent. On estime donc la surface en TRANCHES plutôt qu'en linéaire.
# ============================================================================
cat("\n\n########## §7 — ROBUSTESSE ET FORME DU LIEN ##########\n")

# ── (a) De part et d'autre de la rupture de mesure ─────────────────────────
res_periode <- bind_rows(
  estimer_rang(filter(df, annee_num <= 2018), F_POOLE, "2006-2018 (EVENEMEN_C)"),
  estimer_rang(filter(df, annee_num >= 2022), F_POOLE, "2022-2025 (fichier individus)"),
  estimer_rang(filter(df, annee_num <= 2018, anciennete >= ANCIENNETE_MIN), F_POOLE,
               "2006-2018, installes 3 ans et plus"),
  estimer_rang(filter(df, annee_num >= 2022, anciennete >= ANCIENNETE_MIN), F_POOLE,
               "2022-2025, installes 3 ans et plus"),
  estimer_rang(filter(df, annee_num <= 2018, rang == "1er enfant"), F_RANG1,
               "2006-2018, 1er enfant"),
  estimer_rang(filter(df, annee_num >= 2022, rang == "1er enfant"), F_RANG1,
               "2022-2025, 1er enfant")) %>%
  filter(variable == "surface_10") %>% mutate(across(where(is.numeric), ~ round(.x, 4)))
cat("\n(a) Effet de la surface (+10 m2) de part et d'autre de 2018 :\n")
print(as.data.frame(res_periode), row.names = FALSE)
ecrire(res_periode, "Output/robustesse_periode.csv")

# ── (b) Surface en tranches : seuil ou pente ? ─────────────────────────────
SEUILS <- c(-Inf, 50, 70, 90, 120, Inf)
LIB_SEUILS <- c("Moins de 50 m2", "50 a 69 m2", "70 a 89 m2 (ref.)",
                "90 a 119 m2", "120 m2 et plus")
df <- df %>% mutate(surf_tr = factor(cut(surface, SEUILS, labels = LIB_SEUILS,
                                         right = FALSE),
                                     levels = LIB_SEUILS))
df$surf_tr <- relevel(df$surf_tr, ref = "70 a 89 m2 (ref.)")

F_TR   <- update(F_POOLE, . ~ . - surface_10 + surf_tr)
F_TR_1 <- update(F_RANG1, . ~ . - surface_10 + surf_tr)

estimer_tranches <- function(d, f, lib) {
  d <- droplevels(d)
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
  ame(m, "surf_tr") %>% en_points() %>%
    transmute(echantillon = lib, n = nrow(d), naissances = sum(d$naiss01),
              contraste = contrast, ame_pts = estimate,
              conf.low, conf.high, p.value)
}
res_tranches <- bind_rows(
  estimer_tranches(df, F_TR, "Ensemble"),
  estimer_tranches(filter(df, rang == "1er enfant"), F_TR_1, "1er enfant"),
  estimer_tranches(filter(df, rang == "1er enfant", anciennete >= ANCIENNETE_MIN),
                   F_TR_1, "1er enfant, installes 3 ans et plus"),
  estimer_tranches(filter(df, rang == "Rang 2+"), F_TR, "Rang 2 et plus")) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
cat("\n(b) Ecart de probabilite de naissance par tranche de surface (pts) :\n")
print(as.data.frame(res_tranches), row.names = FALSE)
ecrire(res_tranches, "Output/surface_en_tranches.csv")

# Répartition des couples sans enfant dans ces tranches, 2010 vs 2025 : c'est
# la part sous le seuil qui compte, pas la surface moyenne.
cat("\nRepartition des couples SANS ENFANT par tranche de surface (%) :\n")
print(as.data.frame(df %>% filter(rang == "1er enfant", annee %in% VAGUES_TAUX) %>%
  group_by(annee, surf_tr) %>% summarise(w = sum(poids), .groups = "drop_last") %>%
  mutate(part_pct = round(100 * w / sum(w), 1)) %>% ungroup() %>%
  select(-w) %>% pivot_wider(names_from = surf_tr, values_from = part_pct)),
  row.names = FALSE)

# ============================================================================
#  §8 — LA DÉCOMPOSITION AVEC LA SPÉCIFICATION EN SEUIL
# ----------------------------------------------------------------------------
#  Le §7(b) montre que le lien n'est pas une pente mais une MARCHE à 50 m² :
#  en dessous, la probabilité de première naissance chute de 8 points ; au-delà,
#  la surface ne départage presque plus. Une spécification linéaire ne peut donc
#  pas capter ce qui s'est réellement passé entre 2010 et 2025 — la surface
#  MOYENNE n'a pas bougé, mais la part des couples sans enfant logés sous 50 m²
#  est passée de 15,1 à 19,1 %. On refait donc le contrefactuel du §5 avec les
#  tranches. Le contrefactuel étant rang-préservant, il transpose toute la
#  distribution et pas seulement sa moyenne : il suffit de recalculer la tranche
#  à partir de la surface transposée.
# ============================================================================
cat("\n\n########## §8 — DECOMPOSITION AVEC SPECIFICATION EN SEUIL ##########\n")

d_pred_tr <- droplevels(filter(df, anciennete >= ANCIENNETE_MIN))
m_seuil <- svyglm(elaguer(F_TR, d_pred_tr), design = des(d_pred_tr),
                  family = quasibinomial(link = "probit"))

retrancher <- function(d) d %>%
  mutate(surf_tr = relevel(factor(cut(surface, SEUILS, labels = LIB_SEUILS,
                                      right = FALSE), levels = LIB_SEUILS),
                           ref = "70 a 89 m2 (ref.)"))
cf_surface_tr <- retrancher(cf_surface)
cf_tout_tr    <- retrancher(cf_tout)

p0 <- predire(m_seuil, retrancher(d25))   # d25 date du §5 : sans surf_tr
res_seuil <- tibble(
  canal = c("Observe 2025", "Surface de 2010 (tranches)", "Prix au m2 de 2010",
            "Statuts de 2010", "Surface + prix de 2010 (sans les statuts)",
            "Logement complet de 2010"),
  p_pct = 100 * c(p0, predire(m_seuil, cf_surface_tr),
                  predire(m_seuil, retrancher(cf_prix)),
                  predire(m_seuil, retrancher(d25), poids_statut),
                  predire(m_seuil, cf_tout_tr),
                  predire(m_seuil, cf_tout_tr, poids_statut))) %>%
  mutate(ecart_relatif_pct = 100 * (p_pct / (100 * p0) - 1),
         part_de_la_baisse_pct = ecart_relatif_pct / (-100 * BAISSE_RELATIVE) * 100,
         across(where(is.numeric), ~ round(.x, 3)))
cat("\nContrefactuel, specification en seuil :\n")
print(as.data.frame(res_seuil), row.names = FALSE)

part_sous50 <- function(d, lib) tibble(
  situation = lib,
  couples_sans_enfant_pct = 100 * weighted.mean(
    filter(d, rang == "1er enfant")$surf_tr == "Moins de 50 m2",
    filter(d, rang == "1er enfant")$poids),
  ensemble_du_champ_pct = 100 * weighted.mean(d$surf_tr == "Moins de 50 m2", d$poids))
sous50 <- bind_rows(
  part_sous50(retrancher(d10), "2010 observe"),
  part_sous50(retrancher(d25), "2025 observe"),
  part_sous50(cf_surface_tr,   "2025, surfaces de 2010")) %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))
cat("\nPart des menages loges sous 50 m2 :\n")
print(as.data.frame(sous50), row.names = FALSE)

ecrire(bind_rows(
  res_seuil %>% transmute(bloc = "Contrefactuel - seuil", cle = canal,
                          valeur = ecart_relatif_pct, part = part_de_la_baisse_pct),
  sous50 %>% transmute(bloc = "Part sous 50 m2", cle = situation,
                       valeur = couples_sans_enfant_pct, part = ensemble_du_champ_pct)),
  "Output/decomposition_seuil.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L04 · Seuil de surface : tranches et point de rupture
#  Script d'origine : R/30_seuil_surface.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Article : surface en tranches (tab:seuil), décomposition en tranches (tab:decompo).
#         seuil_surface_decomposition sert à la décomposition SRCV du fichier 3.
#  Écrit dans Output/ : seuil_surface_sensibilite.csv, seuil_surface_decomposition.csv
# ════════════════════════════════════════════════════════════════════════════
section("L04", "Seuil de surface : tranches et point de rupture", periode = "SRCV", {
# ============================================================================
#  SRCV — 30. LE SEUIL À 50 M² : BORNE POSÉE OU POINT DE RUPTURE ?
# ----------------------------------------------------------------------------
#  Le script 23 spécifie la surface en tranches 50 / 70 / 90 / 120 m², des
#  nombres ronds posés a priori, et l'étude parle d'une « marche à 50 m² ». Or
#  une marche lue dans des tranches choisies n'est qu'un choix de bornes tant
#  qu'on n'a pas vérifié qu'elle ne dépend pas de la borne. Trois tests :
#
#   (a) TRANCHES FINES de 10 m² sous 70 m² : où la probabilité décroche-t-elle ?
#   (b) BORNE BASSE DÉPLACÉE (40, 45, 50, 55, 60 m²), les autres bornes fixes :
#       l'écart de la tranche la plus petite change-t-il avec la borne ? Avec,
#       pour chaque borne, la part des couples sans enfant qu'elle capte en
#       2010 et 2025 (l'exposition qui alimente la décomposition).
#   (c) RECHERCHE DE POINT DE RUPTURE : une indicatrice « surface < c » pour c
#       de 35 à 75 m², sans puis avec la pente linéaire ; la borne retenue est
#       celle qui minimise la déviance. Si c'est 50, la marche est estimée et
#       non posée ; si la déviance est plate, il n'y a pas de marche nette.
#
#  À LANCER DEPUIS LA RACINE DU PROJET :
#     source("R/30_seuil_surface.R")
#
#  Sortie : Output/seuil_surface_sensibilite.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()

IPC <- charger_ipc()
if (!dir.exists("Output")) dir.create("Output")
ANCIENNETE_MIN <- 3

DONNEES_FEC <- millesimes_prepares(restreindre = TRUE)
df <- bind_rows(imap(DONNEES_FEC, ~ .x %>% select(any_of(c(VARS_INTERET, "datent"))))) %>%
  mutate(annee_num       = as.integer(annee),
         naiss01         = as.integer(naissance == "Oui"),
         cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
         niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
         surface_10 = surface / 10, nv_10k = niveau_vie_reel / 10000,
         anciennete = annee_num - datent,
         rang = factor(if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+"),
                       levels = c("1er enfant", "Rang 2+")),
         across(where(is.factor), ~ factor(as.character(.))),
         statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                              "Proprietaire_non_accedant")),
         rang = factor(rang, levels = c("1er enfant", "Rang 2+"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0)

des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
ame <- function(m, vars, ...) as_tibble(avg_slopes(m, variables = vars,
                                                   wts = m$prior.weights, ...))
en_points <- function(x) x %>% mutate(across(any_of(c("estimate", "std.error",
                                                      "conf.low", "conf.high")),
                                             ~ 100 * .x))
fit <- function(d, f) {
  d <- droplevels(d)
  svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
}

F_RANG1 <- naiss01 ~ surface_10 + cout_m2_reel + nv_10k + statut3 +
  age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee)
F_POOLE <- update(F_RANG1, . ~ . + nb_enfants + taille_avant)

d1  <- filter(df, rang == "1er enfant")
d1i <- filter(d1, anciennete >= ANCIENNETE_MIN)
ECH <- list("1er enfant"                           = list(d1,  F_RANG1),
            "1er enfant - installes 3 ans et plus" = list(d1i, F_RANG1),
            "Ensemble"                             = list(df,  F_POOLE))

vide <- tibble(bloc = character(), echantillon = character(), borne = numeric(),
               contraste = character(), n = integer(), naissances = integer(),
               ame_pts = numeric(), se = numeric(), conf.low = numeric(),
               conf.high = numeric(), p.value = numeric(), deviance = numeric(),
               part_2010_pct = numeric(), part_2025_pct = numeric())
ligne <- function(bloc, lib, d, x, borne = NA_real_, deviance = NA_real_) {
  x %>% en_points() %>%
    transmute(bloc = bloc, echantillon = lib, borne = borne,
              contraste = if ("contrast" %in% names(x)) contrast else "surface_10",
              n = nrow(d), naissances = sum(d$naiss01),
              ame_pts = estimate, se = std.error, conf.low, conf.high, p.value,
              deviance = deviance)
}
# Part pondérée des couples sans enfant d'une vague dans une condition logique
part <- function(an, cond) {
  x <- filter(d1, annee == an)
  100 * weighted.mean(cond(x$surface), x$poids)
}

# ============================================================================
#  (a) TRANCHES FINES
# ============================================================================
cat("########## (a) TRANCHES FINES DE 10 M2 ##########\n")
SEUILS_FINS <- c(-Inf, 40, 50, 60, 70, 90, 120, Inf)
LIB_FINS    <- c("Moins de 40 m2", "40 a 49 m2", "50 a 59 m2", "60 a 69 m2",
                 "70 a 89 m2 (ref.)", "90 a 119 m2", "120 m2 et plus")
tranche_fine <- function(s) relevel(factor(cut(s, SEUILS_FINS, labels = LIB_FINS, right = FALSE),
                                          levels = LIB_FINS), ref = "70 a 89 m2 (ref.)")
res_a <- imap_dfr(ECH, function(x, lib) {
  d <- x[[1]] %>% mutate(surf_fin = tranche_fine(surface))
  m <- fit(d, update(x[[2]], . ~ . - surface_10 + surf_fin))
  ligne("(a) Tranches fines", lib, d, ame(m, "surf_fin"))
})
# Exposition : répartition des couples sans enfant par tranche fine
expo_a <- map_dfr(LIB_FINS, function(l) tibble(
  bloc = "(a) Tranches fines", echantillon = "Exposition, couples sans enfant",
  contraste = l,
  part_2010_pct = part(ANNEE_BASE, function(s) tranche_fine(s) == l),
  part_2025_pct = part("2025", function(s) tranche_fine(s) == l)))
cat("\nEcart par tranche fine (points de %) :\n")
print(as.data.frame(res_a %>% select(echantillon, contraste, ame_pts, conf.low, conf.high, p.value) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\nRepartition des couples sans enfant (%), 2010 -> 2025 :\n")
print(as.data.frame(expo_a %>% select(contraste, part_2010_pct, part_2025_pct) %>%
        mutate(across(where(is.numeric), ~ round(.x, 1)))), row.names = FALSE)

# ============================================================================
#  (b) BORNE BASSE DÉPLACÉE
# ============================================================================
cat("\n\n########## (b) BORNE BASSE DEPLACEE ##########\n")
BORNES <- c(40, 45, 50, 55, 60)
res_b <- map_dfr(BORNES, function(b) {
  s   <- c(-Inf, b, 70, 90, 120, Inf)
  lib <- c(paste("Moins de", b, "m2"), paste(b, "a 69 m2"), "70 a 89 m2 (ref.)",
           "90 a 119 m2", "120 m2 et plus")
  tr  <- function(x) relevel(factor(cut(x, s, labels = lib, right = FALSE), levels = lib),
                             ref = "70 a 89 m2 (ref.)")
  imap_dfr(ECH[1:2], function(x, l) {
    d <- x[[1]] %>% mutate(surf_b = tr(surface))
    m <- fit(d, update(x[[2]], . ~ . - surface_10 + surf_b))
    ligne("(b) Borne basse deplacee", l, d, ame(m, "surf_b"), borne = b) %>%
      filter(str_detect(contraste, "^Moins de|a 69 m2")) %>%
      mutate(part_2010_pct = if_else(str_detect(contraste, "^Moins de"),
                                     part(ANNEE_BASE, function(v) v < b), NA_real_),
             part_2025_pct = if_else(str_detect(contraste, "^Moins de"),
                                     part("2025", function(v) v < b), NA_real_))
  })
})
cat("\nEcart de la tranche basse vs 70-89 m2 selon la borne (points de %) :\n")
print(as.data.frame(res_b %>% select(echantillon, borne, contraste, ame_pts, conf.low, conf.high,
                                     p.value, part_2010_pct, part_2025_pct) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

# ============================================================================
#  (c) RECHERCHE DE POINT DE RUPTURE
# ============================================================================
cat("\n\n########## (c) POINT DE RUPTURE ##########\n")
CANDIDATS <- seq(35, 75, by = 5)
res_c <- map_dfr(CANDIDATS, function(cc) {
  imap_dfr(ECH[1:2], function(x, l) {
    d <- x[[1]] %>% mutate(sous_c = factor(surface < cc, levels = c(FALSE, TRUE),
                                           labels = c("Non", "Oui")))
    bind_rows(
      { m <- fit(d, update(x[[2]], . ~ . - surface_10 + sous_c))
        ligne("(c) Point de rupture, sans pente", l, d, ame(m, "sous_c"), borne = cc,
              deviance = m$deviance) },
      { m <- fit(d, update(x[[2]], . ~ . + sous_c))
        ligne("(c) Point de rupture, avec pente lineaire", l, d, ame(m, "sous_c"), borne = cc,
              deviance = m$deviance) })
  })
})
cat("\nIndicatrice 'surface < c' : ecart (points de %), p et deviance du modele :\n")
print(as.data.frame(res_c %>% select(bloc, echantillon, borne, ame_pts, p.value, deviance) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\nBorne de deviance minimale :\n")
print(as.data.frame(res_c %>% group_by(bloc, echantillon) %>%
        slice_min(deviance, n = 1) %>% ungroup() %>%
        select(bloc, echantillon, borne, ame_pts, p.value) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

ecrire(bind_rows(vide, res_a, expo_a, res_b, res_c), "Output/seuil_surface_sensibilite.csv")

# ============================================================================
#  (d) LA DÉCOMPOSITION 2010-2025 DÉPEND-ELLE DE LA BORNE ?
# ----------------------------------------------------------------------------
#  Le canal « surface » de la décomposition (script 23, §8) est estimé avec les
#  tranches 50/70/90/120. Si la marche est en réalité vers 60 m², la part de la
#  baisse imputable à la surface pourrait en dépendre. On refait le calcul avec
#  trois découpages, sur le modèle « logement prédéterminé ».
# ============================================================================
cat("\n\n########## (d) DECOMPOSITION SELON LES BORNES ##########\n")
BAISSE_RELATIVE <- (ICF_2025 - ICF_BASE) / ICF_BASE      # ICF_* : 00_config.R
d10 <- filter(df, annee == ANNEE_BASE); d25 <- filter(df, annee == "2025")
di  <- filter(df, anciennete >= ANCIENNETE_MIN)
part_statut <- function(x) prop.table(tapply(x$poids, droplevels(x$statut3), sum))
p10 <- part_statut(d10); p25 <- part_statut(d25)
poids_statut <- d25$poids * unname((p10 / p25)[as.character(d25$statut3)])
predire <- function(m, d, w = d$poids)
  weighted.mean(as.numeric(predict(m, newdata = d, type = "response")), w)
cf_surface <- d25 %>% mutate(surface = transposer(surface, poids, d10$surface, d10$poids),
                             surface_10 = surface / 10)
cf_tout <- cf_surface %>% mutate(cout_m2_reel = transposer(cout_m2_reel, poids,
                                                           d10$cout_m2_reel, d10$poids))
DECOUPAGES <- list("50 / 70 / 90 / 120 (etude)" = c(-Inf, 50, 70, 90, 120, Inf),
                   "60 / 90 / 120"              = c(-Inf, 60, 90, 120, Inf),
                   "40 / 60 / 90 / 120"         = c(-Inf, 40, 60, 90, 120, Inf))
res_d <- imap_dfr(DECOUPAGES, function(s, nom) {
  lib <- paste0("T", seq_len(length(s) - 1))
  tr  <- function(x) x %>% mutate(surf_tr = factor(cut(surface, s, labels = lib, right = FALSE),
                                                   levels = lib))
  m  <- fit(tr(di), update(F_POOLE, . ~ . - surface_10 + surf_tr))
  p0 <- predire(m, tr(d25))
  ecart <- 100 * (c(predire(m, tr(cf_surface)), predire(m, tr(cf_tout)),
                    predire(m, tr(cf_tout), poids_statut)) / p0 - 1)
  tibble(bornes = nom,
         canal = c("Surface de 2010", "Surface + prix de 2010 (sans les statuts)",
                   "Logement complet de 2010"),
         ecart_relatif_pct = ecart,
         part_de_la_baisse_pct = ecart / (-100 * BAISSE_RELATIVE) * 100)
})
cat("\nPart de la baisse de l'ICF reproduite (%), selon les bornes :\n")
print(as.data.frame(res_d %>% mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)
ecrire(res_d, "Output/seuil_surface_decomposition.csv")

cat("\n=== 30 termine. ===\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L05 · Robustesse : la mesure de la naissance dans les vagues FPR
#  Script d'origine : R/28_robustesse_naissance_fpr.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Article, annexe : robustesse à la mesure de la naissance (tab:fpr).
#  Écrit dans Output/ : robustesse_naissance_fpr.csv
# ════════════════════════════════════════════════════════════════════════════
section("L05", "Robustesse : la mesure de la naissance dans les vagues FPR", periode = "SRCV", {
bloc_28_variantes()   # variantes, modèles et décomposition (bloc partagé avec L06)
resultats <- imap_dfr(VARIANTES, estimer_variante)
ecrire(resultats, "Output/robustesse_naissance_fpr.csv")

# ============================================================================
#  §2 — SYNTHÈSE : les chiffres publiés tiennent-ils ?
# ============================================================================
cat("\n\n########## §2 — SYNTHESE ##########\n")
arrondi <- function(x) x %>% mutate(across(where(is.numeric), ~ round(.x, 3)))

cat("\n(a) Effet de la surface, +10 m2 (points de %) :\n")
print(as.data.frame(resultats %>% filter(bloc == "Surface (+10 m2)") %>%
  select(variante, echantillon, ame_pts, p.value) %>%
  pivot_wider(names_from = echantillon, values_from = c(ame_pts, p.value)) %>% arrondi()),
  row.names = FALSE)

cat("\n(b) Moins de 50 m2 vs 70-89 m2, premier enfant (points de %) :\n")
print(as.data.frame(resultats %>%
  filter(bloc == "Tranches de surface (vs 70-89 m2)", str_detect(contraste, "Moins de 50")) %>%
  select(variante, echantillon, ame_pts, conf.low, conf.high, p.value) %>% arrondi()),
  row.names = FALSE)

cat("\n(c) Accedant vs locataire, M5, premier enfant (points de %) :\n")
print(as.data.frame(resultats %>%
  filter(bloc == "Statut, M5 (vs locataire)", str_detect(contraste, "accedant -")) %>%
  select(variante, contraste, ame_pts, conf.low, conf.high, p.value) %>% arrondi()),
  row.names = FALSE)

cat("\n(d) Decomposition : part de la baisse de l'ICF reproduite (%) :\n")
print(as.data.frame(resultats %>% filter(str_detect(bloc, "Decomposition")) %>%
  mutate(spec = if_else(str_detect(bloc, "lineaire"), "lineaire", "seuil")) %>%
  select(variante, spec, contraste, ame_pts) %>%
  pivot_wider(names_from = spec, values_from = ame_pts) %>% arrondi()),
  row.names = FALSE)

cat("\n=== 28 termine. Baisse de l'ICF a expliquer :",
    round(100 * BAISSE_RELATIVE, 1), "% (", ICF_BASE, "->", ICF_2025, "). ===\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L06 · Robustesse : la ZEAT non renseignée de 2014
#  Script d'origine : R/52_robustesse_zeat.R
#  Période SRCV : 2014 (vagues 2014-2025)
#  Rôle : Article : robustesse à la ZEAT manquante en 2014 (sans ZEAT, ZEAT imputée par le panel).
#  Écrit dans Output/ : robustesse_zeat.csv
# ════════════════════════════════════════════════════════════════════════════
section("L06", "Robustesse : la ZEAT non renseignée de 2014", periode = 2014, {
# ============================================================================
#  SRCV — 52. La ZEAT « non renseignée » de 2014 biaise-t-elle les résultats ?
# ----------------------------------------------------------------------------
#  En 2010 et 2014, la ZEAT manque pour 21 à 23 % des couples, et surtout pour
#  ceux qui viennent d'emménager (42 % de mobiles contre 4 % ; script 51). Les
#  modèles de naissance l'utilisent en effets fixes, avec une modalité
#  « Non renseigne » : comme les naissances suivent souvent un déménagement,
#  cette modalité pourrait absorber une partie de l'association.
#  On reprend la mécanique du script 28 (mêmes échantillons, mêmes modèles,
#  mêmes chiffres que l'article) sous trois variantes :
#   - référence (doit redonner les chiffres publiés) ;
#   - sans ZEAT dans les modèles ;
#   - ZEAT de 2014 imputée par celle du même ménage en 2018 (panel 2014-2018,
#     fichier ménages complet de 2018), la modalité restant pour les autres.
#  À lancer avec SRCV_DEBUT=2014 (période de l'article).
#  Sortie : Output/robustesse_zeat.csv (suffixée selon SRCV_DEBUT)
# ============================================================================

bloc_28_variantes()   # début du script 28
# (fin de l'emprunt au script 28)

NR <- "Non renseigne"
REF <- VARIANTES[["Reference (ne en N ou N-1)"]]
cat("\nZEAT non renseignée par vague (champ fécond) :\n")
print(base %>% group_by(annee) %>% summarise(n = n(), non_renseignee_pct = round(100 * mean(zeat == NR), 1)))

# ── ZEAT de 2014 imputée par le panel ──────────────────────────────────────
z18 <- charger_menages("2018", VAGUES[["2018"]]) %>%
  transmute(id_n = normaliser_id(id), zeat18 = as.character(zeat)) %>%
  filter(zeat18 != NR) %>% distinct(id_n, .keep_all = TRUE)
base_imputee <- base %>% mutate(id_n = normaliser_id(id)) %>%
  left_join(z18, by = "id_n") %>%
  mutate(impute = annee == "2014" & zeat == NR & !is.na(zeat18),
         zeat = factor(if_else(impute, zeat18, as.character(zeat)), levels = levels(base$zeat))) %>%
  select(-id_n, -zeat18)
imputation <- base_imputee %>% filter(annee == "2014") %>%
  summarise(non_renseignees = sum(base$annee == "2014" & base$zeat == NR), imputees = sum(impute),
            restantes = sum(zeat == NR))
cat("\nImputation de la ZEAT 2014 par le panel 2018 :\n"); print(imputation)

# ── Les trois variantes ────────────────────────────────────────────────────
FORMULES <- c("F_BASE", "F_POOLE", "F_RANG1", "F_TR", "F_TR_1", "F_M5")
originales <- mget(FORMULES)
base_origine <- base
resultats <- bind_rows(
  estimer_variante(REF, "Reference (article)"),
  { for (f in FORMULES) assign(f, update(originales[[f]], . ~ . - zeat))
    r <- estimer_variante(REF, "Sans ZEAT")
    for (f in FORMULES) assign(f, originales[[f]])
    r },
  { base <- base_imputee
    r <- estimer_variante(REF, "ZEAT 2014 imputee par le panel 2018")
    base <- base_origine
    r })
ecrire(resultats, "Output/robustesse_zeat.csv")

# ── Comparaison avec les chiffres publiés ──────────────────────────────────
cle <- function(r) case_when(
  r$bloc == "Surface (+10 m2)" ~ paste("Surface +10 m2,", r$echantillon),
  r$bloc == "Tranches de surface (vs 70-89 m2)" & grepl("Moins de 50", r$contraste) ~
    paste("Moins de 50 m2,", r$echantillon),
  r$bloc == "Statut, M5 (vs locataire)" & grepl("^Proprietaire_accedant -", r$contraste) ~
    "Accedant vs locataire, 1er enfant",
  grepl("Decomposition", r$bloc) & r$contraste == "Surface de 2010" ~
    paste("Part de la baisse, surface", if_else(grepl("lineaire", r$bloc), "lineaire", "en tranches")),
  TRUE ~ NA_character_)
comparaison <- resultats %>% mutate(indicateur = cle(.)) %>% filter(!is.na(indicateur)) %>%
  select(variante, indicateur, valeur = ame_pts, p.value) %>%
  mutate(valeur = round(valeur, 2), p.value = round(p.value, 3))
cat("\nComparaison (article : surface 0,34 / 0,59 / installés 0,35 ; < 50 m2 installés -9,13 ;",
    "accédant 5,15 ; part 3,8 / 19,0 %) :\n")
print(as.data.frame(comparaison %>% select(-p.value) %>% pivot_wider(names_from = variante, values_from = valeur)),
      row.names = FALSE)
})

# ════════════════════════════════════════════════════════════════════════════
#  L07 · Coupe contre panel : le test décisif
#  Script d'origine : R/29_coupe_vs_panel.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Article : coupe et panel, naissance contemporaine et suivante (tab:panel). Lit le panel de L02.
#  Écrit dans Output/ : coupe_vs_panel.csv
# ════════════════════════════════════════════════════════════════════════════
section("L07", "Coupe contre panel : le test décisif", periode = "SRCV", {
# ============================================================================
#  SRCV — 29. COUPE vs PANEL : LE TEST DÉCISIF
# ----------------------------------------------------------------------------
#  L'effet de la surface sur la probabilité de naissance vaut +0,38 point pour
#  +10 m² en coupe empilée chez les ménages installés depuis trois ans (script
#  23), mais +0,09 point, non significatif, en panel (script 15 : logement en
#  t, naissance entre t et t+1 ; -0,007 avant le filtrage des surfaces
#  aberrantes dans 06, le 2026-10-01). Le §6 du script 23 a établi que la PARAMÉTRISATION (prix au m²
#  constant ou budget total constant) n'y est pour rien. Restait à savoir si
#  l'écart vient du DESIGN (ordre temporel, échantillon chaîné) ou de la
#  SPÉCIFICATION (probit contre logit, prix au m² contre coût total, jeu de
#  contrôles). Ce test n'avait jamais été fait.
#
#  On prend l'ÉCHANTILLON DU PANEL (couples observés en t ET en t+1) et on y
#  estime EXACTEMENT la spécification de la coupe (probit, cout_m2, mêmes
#  contrôles, mêmes effets marginaux) :
#    (a) sur la naissance CONTEMPORAINE, en t   -> « la coupe sur l'échantillon du panel »
#    (b) sur la naissance SUIVANTE, t -> t+1     -> « le panel avec la spécification de la coupe »
#    (c) pour mémoire, la spécification du script 15 (coût total, diplôme,
#        actifs occupés) sur la naissance t -> t+1, en probit et en logit.
#  Si (a) retrouve l'effet de la coupe et (b) ne le retrouve pas, l'écart tient
#  au design ; si (a) ne le retrouve pas non plus, il tient à l'échantillon.
#
#  Entrée : Output/panel_naissance_logement.csv (script 06)
#  Sortie : Output/coupe_vs_panel.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()

IPC <- charger_ipc()
if (!dir.exists("Output")) dir.create("Output")
ANCIENNETE_MIN <- 3

# Naissance en t+1 telle que construite par le script 06 : un nouvel individu,
# né en t ou t+1 et absent en t, apparaît dans le ménage en t+1.
# L'identifiant DOIT être lu en caractère : "05493400" perdrait son zéro.
panel <- read_csv("Output/panel_naissance_logement.csv", show_col_types = FALSE,
                  col_types = cols(id = col_character(), .default = col_guess())) %>%
  transmute(id = trimws(id), annee = as.character(annee_t),
            naiss_t1 = as.integer(naissance))
ANS_T <- as.character(sort(unique(as.integer(panel$annee))))    # 2022, 2023, 2024

DONNEES_FEC <- millesimes_prepares(restreindre = TRUE)

coupe <- bind_rows(imap(DONNEES_FEC[ANS_T],
                        ~ .x %>% select(any_of(c(VARS_INTERET, "datent"))))) %>%
  mutate(annee_num       = as.integer(annee),
         naiss01         = as.integer(naissance == "Oui"),
         cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
         cout_log_reel   = deflater(cout_log,   annee_num,     IPC, base = 2025),
         revenu_reel     = deflater(revenu,     annee_num - 1, IPC, base = 2025),
         niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
         surface_10 = surface / 10, nv_10k = niveau_vie_reel / 10000,
         cout_100   = cout_log_reel / 100, revenu_10k = revenu_reel / 10000,
         anciennete = annee_num - datent,
         # Rang et contrôles selon l'outcome : pré-naissance de t pour la
         # naissance en t ; parité OBSERVÉE en t pour la naissance en t+1.
         rang_t       = factor(if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+")),
         rang_t1      = factor(if_else(nb_enf == 0,       "1er enfant", "Rang 2+")),
         nb_enfants_t = cut(nb_enf, breaks = c(-Inf, 0, 1, 2, Inf),
                            labels = c("0", "1", "2", "3+")),
         taille_t     = taille,
         across(where(is.factor), ~ factor(as.character(.))),
         statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                              "Proprietaire_non_accedant")),
         diplome = factor(diplome)) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0)

pan <- coupe %>% inner_join(panel, by = c("annee", "id"))

cat("Coupe 2022-2024 (champ fecond) :", nrow(coupe), "obs,",
    sum(coupe$naiss01), "naissances en t\n")
cat("Echantillon du panel (observes en t et t+1) :", nrow(pan), "obs,",
    sum(pan$naiss01), "naissances en t,", sum(pan$naiss_t1), "naissances en t+1\n")
cat("Part de la coupe retrouvee en t+1 :", round(100 * nrow(pan) / nrow(coupe), 1), "%\n")

# ── Outils (identiques au script 23) ────────────────────────────────────────
des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
ame <- function(m, vars, ...) as_tibble(avg_slopes(m, variables = vars,
                                                   wts = m$prior.weights, ...))
en_points <- function(x) x %>% mutate(across(any_of(c("estimate", "std.error",
                                                      "conf.low", "conf.high")),
                                             ~ 100 * .x))

# Spécification de la COUPE (script 23), outcome en t puis en t+1
F_COUPE_T  <- naiss01  ~ surface_10 + cout_m2_reel + nv_10k + statut3 +
  age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee) +
  nb_enfants + taille_avant
F_COUPE_T1 <- naiss_t1 ~ surface_10 + cout_m2_reel + nv_10k + statut3 +
  age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee) +
  nb_enfants_t + taille_t
F_COUPE_T_R1  <- update(F_COUPE_T,  . ~ . - nb_enfants - taille_avant)
F_COUPE_T1_R1 <- update(F_COUPE_T1, . ~ . - nb_enfants_t - taille_t)
# Spécification du script 15 (panel) : coût total, revenu, diplôme, actifs occupés
F_15_T1 <- naiss_t1 ~ surface_10 + cout_100 + nb_enfants_t + age_c + I(age_c^2) +
  statut3 + revenu_10k + diplome + csp + nactocc + zeat + factor(annee)

estimer <- function(d, f, design, lib, link = "probit") {
  d <- droplevels(d); y <- all.vars(f)[1]
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = link))
  ame(m, "surface_10") %>% en_points() %>%
    transmute(design = design, echantillon = lib, outcome = y, lien = link,
              n = nrow(d), naissances = sum(d[[y]]),
              taux_base_pct = 100 * weighted.mean(d[[y]], d$poids),
              ame_pts = estimate, se = std.error, conf.low, conf.high, p.value)
}

inst <- function(d) filter(d, anciennete >= ANCIENNETE_MIN)

res <- bind_rows(
  # Référence : la coupe 2022-2024 complète (ce que l'étude publie, sur ces vagues)
  estimer(coupe,       F_COUPE_T,    "Coupe 2022-2024 complete, naissance en t", "Tous les couples"),
  estimer(inst(coupe), F_COUPE_T,    "Coupe 2022-2024 complete, naissance en t", "Installes 3 ans et plus"),
  estimer(inst(filter(coupe, rang_t == "1er enfant")), F_COUPE_T_R1,
          "Coupe 2022-2024 complete, naissance en t", "1er enfant, installes 3 ans et plus"),
  # (a) La même coupe, restreinte à l'échantillon du panel
  estimer(pan,         F_COUPE_T,    "(a) Echantillon du panel, naissance en t", "Tous les couples"),
  estimer(inst(pan),   F_COUPE_T,    "(a) Echantillon du panel, naissance en t", "Installes 3 ans et plus"),
  estimer(inst(filter(pan, rang_t == "1er enfant")), F_COUPE_T_R1,
          "(a) Echantillon du panel, naissance en t", "1er enfant, installes 3 ans et plus"),
  # (b) Le design du panel avec la spécification de la coupe
  estimer(pan,         F_COUPE_T1,   "(b) Echantillon du panel, naissance en t+1, specification de la coupe", "Tous les couples"),
  estimer(inst(pan),   F_COUPE_T1,   "(b) Echantillon du panel, naissance en t+1, specification de la coupe", "Installes 3 ans et plus"),
  estimer(inst(filter(pan, rang_t1 == "1er enfant")), F_COUPE_T1_R1,
          "(b) Echantillon du panel, naissance en t+1, specification de la coupe", "1er enfant, installes 3 ans et plus"),
  # (c) Pour mémoire : la spécification du script 15
  estimer(pan,         F_15_T1,      "(c) Echantillon du panel, naissance en t+1, specification du script 15", "Tous les couples"),
  estimer(inst(pan),   F_15_T1,      "(c) Echantillon du panel, naissance en t+1, specification du script 15", "Installes 3 ans et plus"),
  estimer(inst(pan),   F_15_T1,      "(c) Echantillon du panel, naissance en t+1, specification du script 15", "Installes 3 ans et plus", link = "logit"))

cat("\n=== Effet de la surface (+10 m2), points de % ===\n")
print(as.data.frame(res %>% mutate(across(where(is.numeric), ~ round(.x, 4)))), row.names = FALSE)

# ── Lecture automatique ─────────────────────────────────────────────────────
a <- res %>% filter(str_detect(design, "^\\(a\\)"), echantillon == "Installes 3 ans et plus")
b <- res %>% filter(str_detect(design, "^\\(b\\)"), echantillon == "Installes 3 ans et plus")
cat(sprintf("\nInstalles 3 ans et plus, echantillon du panel : naissance en t = %+.3f (p = %.3f) ; naissance en t+1 = %+.3f (p = %.3f)\n",
            a$ame_pts, a$p.value, b$ame_pts, b$p.value))
cat(if (a$p.value < 0.05 && b$p.value >= 0.05)
      "-> L'effet de la coupe est present sur l'echantillon du panel en t et disparait en t+1 : l'ecart tient au DESIGN (ordre temporel), pas a la specification ni a l'echantillon.\n"
    else if (a$p.value >= 0.05)
      "-> L'effet de la coupe disparait des qu'on se restreint a l'echantillon du panel, meme en t : l'ecart tient a l'ECHANTILLON (menages chaines), pas au design.\n"
    else
      "-> L'effet subsiste dans les deux designs sur cet echantillon : l'ecart avec le script 15 tient a la SPECIFICATION.\n")

ecrire(res, "Output/coupe_vs_panel.csv")
cat("\n=== 29 termine. ===\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L08 · Panel à horizon long : contrainte ou choix
#  Script d'origine : R/43_panel_horizon_long.R
#  Période SRCV : 2014 (vagues 2014-2025)
#  Rôle : Article : naissances des années suivantes sur les mêmes couples (tab:horizon).
#         Le fichier des couples (panel_horizon_long_couples) est relu par L09.
#  Écrit dans Output/ : panel_horizon_long.csv
# ════════════════════════════════════════════════════════════════════════════
section("L08", "Panel à horizon long : contrainte ou choix", periode = 2014, {
# ============================================================================
#  SRCV — 43. Le test « contrainte ou choix » sur un horizon long
# ----------------------------------------------------------------------------
#  Le panel annuel (06, 29) ne voit que la naissance de l'année suivante :
#  272 naissances chez les installés, effet minimal détectable du même ordre
#  que l'effet mesuré en coupe. Ici, chaque ménage est suivi de sa PREMIÈRE à
#  sa DERNIÈRE observation dans son groupe de panel, et l'on compte toutes les
#  naissances survenues entre les deux :
#   - groupe 2014-2018 : logement observé en 2014, naissances jusqu'en 2018
#     (quatre ans) ;
#   - groupe 2022-2025 : logement observé à la première vague (2022, 2023 ou
#     2024), naissances jusqu'à la dernière (un à trois ans).
#  Naissance = un enfant présent à la dernière vague, né après l'année de base,
#  ou né l'année de base sans figurer dans le ménage à la vague de base.
#  Même spécification que la coupe (script 23) avec la parité OBSERVÉE à la
#  vague de base, une indicatrice de naissance à cette vague et des effets
#  fixes de couple (vague de base × horizon). On compare, sur les mêmes
#  couples, l'effet de la surface sur la naissance CONTEMPORAINE (à la vague
#  de base) et sur les naissances SUIVANTES, en points et en % du taux.
#  Sortie : Output/panel_horizon_long.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()
IPC <- charger_ipc()
ANCIENNETE_MIN <- 3
GROUPES <- list(P1418 = c("2014", "2018"), P2225 = c("2022", "2023", "2024", "2025"))

# ── §1 Couples du champ, à chaque vague ─────────────────────────────────────
DONNEES <- millesimes_prepares(restreindre = TRUE)
coupe <- bind_rows(imap(DONNEES[intersect(names(DONNEES), unlist(GROUPES))],
                        ~ .x %>% select(any_of(c(VARS_INTERET, "datent"))))) %>%
  mutate(annee_num       = as.integer(annee),
         id_n            = normaliser_id(id),
         naiss01         = as.integer(naissance == "Oui"),
         cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
         niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
         surface_10 = surface / 10, nv_10k = niveau_vie_reel / 10000,
         sous60 = factor(if_else(surface < 60, "Moins de 60 m2", "60 m2 ou plus"),
                         levels = c("60 m2 ou plus", "Moins de 60 m2")),
         anciennete = annee_num - datent,
         nb_enfants_t = cut(nb_enf, breaks = c(-Inf, 0, 1, 2, Inf), labels = c("0", "1", "2", "3+")),
         sans_enfant_t = nb_enf == 0,
         across(where(is.factor), ~ factor(as.character(.))),
         statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                              "Proprietaire_non_accedant")),
         sous60 = factor(sous60, levels = c("60 m2 ou plus", "Moins de 60 m2"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0)

# ── §2 Première et dernière observation de chaque ménage, par groupe ───────
#  Présence d'un ménage à une vague : fichier ménages complet (pas seulement le
#  champ des couples), pour suivre aussi les couples dont la femme a passé 49
#  ans ou qui ont changé de situation.
presence <- imap_dfr(VAGUES[unlist(GROUPES)], function(cfg, an)
  tibble(annee = an, id_n = normaliser_id(lire_srcv(cfg$men)[[cfg$vars[["id"]]]])))
enfants_fin <- function(an) {
  i <- lire_srcv(VAGUES[[an]]$ind)
  tibble(id_n = cle_menage_ind(i), anais = as.integer(an) - ages_individus(i, an),
         lien = trimws(as.character(i$LIENPREF)))
}

panel <- imap_dfr(GROUPES, function(ans, g) {
  base <- coupe %>% filter(annee %in% ans) %>% group_by(id_n) %>%
    filter(annee_num == min(annee_num)) %>% ungroup() %>%
    filter(annee != tail(ans, 1))
  fin <- presence %>% filter(annee %in% ans) %>% group_by(id_n) %>%
    summarise(annee_fin = max(as.integer(annee)), .groups = "drop")
  base <- base %>% inner_join(fin, by = "id_n") %>% filter(annee_fin > annee_num)
  # Enfants nés à partir de l'année de base, présents à la dernière vague
  naiss <- map_dfr(unique(base$annee_fin), function(af)
    enfants_fin(as.character(af)) %>% mutate(annee_fin = af)) %>%
    inner_join(base %>% select(id_n, annee_num, annee_fin), by = c("id_n", "annee_fin")) %>%
    filter(anais >= annee_num) %>%
    group_by(id_n) %>%
    summarise(n_apres = sum(anais > annee_num), n_annee_base = sum(anais == annee_num),
              .groups = "drop")
  # Né l'année de base : ne compte que s'il n'était pas déjà là à la vague de base
  bebes_base <- map_dfr(unique(base$annee), function(ab)
    enfants_fin(ab) %>% filter(anais == as.integer(ab)) %>% count(id_n, name = "deja_la"))
  base %>% left_join(naiss, by = "id_n") %>% left_join(bebes_base, by = "id_n") %>%
    mutate(across(c(n_apres, n_annee_base, deja_la), ~ coalesce(.x, 0L)),
           naiss_suite = as.integer(n_apres + pmax(n_annee_base - deja_la, 0) > 0),
           horizon = annee_fin - annee_num,
           groupe = g, couple_vagues = paste0(annee, "-", annee_fin))
}) %>%
  # En facteurs, pour qu'elaguer() retire ces effets fixes sur un seul groupe
  mutate(annee_f = factor(annee), couple_vagues = factor(couple_vagues))

cat("Couples suivis :\n")
print(as.data.frame(panel %>% group_by(groupe, couple_vagues) %>%
  summarise(n = n(), naissances_suivantes = sum(naiss_suite),
            taux_pct = round(100 * mean(naiss_suite), 1), naissances_t = sum(naiss01),
            .groups = "drop")), row.names = FALSE)
cat("Total :", nrow(panel), "couples,", sum(panel$naiss_suite), "avec au moins une naissance",
    "suivante (contre 272 naissances dans le test annuel des installés)\n")

# ── §3 Modèles ──────────────────────────────────────────────────────────────
des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
CONTROLES <- ~ cout_m2_reel + nv_10k + statut3 + age_c + I(age_c^2) + demenage + csp +
  urbain + zeat
F_T     <- update(CONTROLES, naiss01 ~ surface_10 + . + annee_f + nb_enfants + taille_avant)
F_SUITE <- update(CONTROLES, naiss_suite ~ surface_10 + . + couple_vagues +
                    nb_enfants_t + taille + naiss01)
sans_parite <- function(f) update(f, . ~ . - nb_enfants - taille_avant - nb_enfants_t - taille - naiss01)
seuil <- function(f) update(f, . ~ . - surface_10 + sous60)

estimer <- function(d, f, var, lib_ech, lib_outcome) {
  d <- droplevels(d); y <- all.vars(f)[1]
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
  a <- as_tibble(avg_slopes(m, variables = var, wts = m$prior.weights))
  taux <- 100 * weighted.mean(d[[y]], d$poids)
  tibble(echantillon = lib_ech, naissance = lib_outcome, variable = var, n = nrow(d),
         naissances = sum(d[[y]]), taux_pct = taux,
         effet_pts = 100 * a$estimate, se = 100 * a$std.error,
         ic_bas = 100 * a$conf.low, ic_haut = 100 * a$conf.high, p = a$p.value,
         effet_pct_du_taux = 100 * 100 * a$estimate / taux,
         mde_pts = 2.8 * 100 * a$std.error)
}
inst <- function(d) filter(d, anciennete >= ANCIENNETE_MIN)
r1 <- function(d, base) if (base) filter(d, nb_enf_avant == 0) else filter(d, sans_enfant_t)

res <- bind_rows(
  # Surface linéaire : tous les couples, puis installés
  estimer(panel,       F_T,     "surface_10", "Tous les couples suivis", "A la vague de base"),
  estimer(panel,       F_SUITE, "surface_10", "Tous les couples suivis", "Suivantes, jusqu'a la derniere vague"),
  estimer(inst(panel), F_T,     "surface_10", "Installes 3 ans et plus", "A la vague de base"),
  estimer(inst(panel), F_SUITE, "surface_10", "Installes 3 ans et plus", "Suivantes, jusqu'a la derniere vague"),
  # Premier enfant : surface linéaire, puis seuil de 60 m2
  estimer(r1(panel, TRUE),  sans_parite(F_T),     "surface_10", "Sans enfant", "A la vague de base"),
  estimer(r1(panel, FALSE), sans_parite(F_SUITE), "surface_10", "Sans enfant", "Suivantes, jusqu'a la derniere vague"),
  estimer(r1(panel, TRUE),  seuil(sans_parite(F_T)),     "sous60", "Sans enfant", "A la vague de base"),
  estimer(r1(panel, FALSE), seuil(sans_parite(F_SUITE)), "sous60", "Sans enfant", "Suivantes, jusqu'a la derniere vague"),
  # Par groupe de panel (installés)
  estimer(inst(filter(panel, groupe == "P1418")), F_SUITE, "surface_10",
          "Installes, 2014 -> 2018", "Suivantes, jusqu'a la derniere vague"),
  estimer(inst(filter(panel, groupe == "P2225")), F_SUITE, "surface_10",
          "Installes, 2022 -> 2025", "Suivantes, jusqu'a la derniere vague")) %>%
  mutate(across(where(is.double), ~ round(.x, 3)))

cat("\nEffet de +10 m2 (ou d'un logement de moins de 60 m2), en points et en % du taux :\n")
print(as.data.frame(res), row.names = FALSE)
ecrire(res, "Output/panel_horizon_long.csv")

# Couples suivis, pour le test prospectif de la norme de peuplement (script 44)
write_csv(panel %>% select(id_n, annee, annee_fin, groupe, couple_vagues, naiss_suite),
          "Output/panel_horizon_long_couples.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L09 · Norme de peuplement : la place pour un enfant de plus
#  Script d'origine : R/44_norme_peuplement.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Article : place pour un enfant de plus (tab:pieces). Bilan 3.3-3.4. Après L08.
# ════════════════════════════════════════════════════════════════════════════
section("L09", "Norme de peuplement : la place pour un enfant de plus", periode = "SRCV", {
# ============================================================================
#  SRCV — 44. La contrainte mesurée en pièces : y a-t-il la place pour un
#             enfant de plus ?
# ----------------------------------------------------------------------------
#  Le seuil de 45-60 m² évoque une indivisibilité (« une chambre de plus »).
#  On la mesure directement avec la NORME DE PEUPLEMENT de l'Insee : une pièce
#  de séjour ; une pièce par couple ; une pièce par personne de 19 ans ou plus
#  hors du couple ; pour les moins de 19 ans, une pièce pour deux enfants s'ils
#  ont moins de 7 ans ou sont de même sexe, sinon une pièce par enfant.
#
#  Pour chaque couple, avant la naissance (le nouveau-né est retiré) :
#   - besoin = nombre de pièces requis par la norme ;
#   - supplément = pièce en plus qu'exigerait un enfant de plus (0 s'il peut
#     partager avec un enfant de moins de 7 ans seul dans sa chambre ; 1/2 s'il
#     ne peut partager qu'avec un aîné seul, selon le sexe ; 1 sinon) ;
#   - « place pour un enfant de plus » si nombre de pièces ≥ besoin +
#     supplément ; « il manque déjà une pièce » si pièces < besoin.
#  Pour un couple sans enfant : place si le logement a au moins 3 pièces.
#
#  Tests : taux de naissance par situation ; modèle de la coupe (script 23)
#  avec la situation à la place de la surface, puis les deux ensemble ; par
#  rang ; et test prospectif sur les couples suivis du script 43.
#  À lancer avec SRCV_DEBUT=2014 après le script 43.
#  Sorties : Output/norme_peuplement.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()
IPC <- charger_ipc()

# ── §1 Couples du champ ─────────────────────────────────────────────────────
df <- bind_rows(millesimes_prepares(restreindre = TRUE)) %>%
  select(any_of(c(VARS_INTERET, "datent", "naissance"))) %>%
  mutate(annee_num       = as.integer(annee),
         id_n            = normaliser_id(id),
         naiss01         = as.integer(naissance == "Oui"),
         cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
         niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
         surface_10 = surface / 10, nv_10k = niveau_vie_reel / 10000,
         sous60 = factor(if_else(surface < 60, "Moins de 60 m2", "60 m2 ou plus"),
                         levels = c("60 m2 ou plus", "Moins de 60 m2")),
         rang = if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+"),
         across(where(is.factor), ~ factor(as.character(.))),
         statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                              "Proprietaire_non_accedant")),
         sous60 = factor(sous60, levels = c("60 m2 ou plus", "Moins de 60 m2"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0, !is.na(pieces), pieces >= 1)

# ── §2 Composition des ménages (fichiers individus) ────────────────────────
#  Membres hors couple de référence : enfants du couple (LIENPREF 02) et
#  autres personnes. Le nouveau-né (le plus jeune enfant, si naissance) est
#  retiré. Moins de 19 ans : comptés comme enfants ; 19 ans ou plus : une pièce.
membres <- membres_hors_couple(unique(df$annee))

compo <- membres %>%
  inner_join(df %>% select(annee, id_n, naiss01), by = c("annee", "id_n")) %>%
  arrange(annee, id_n, age) %>% group_by(annee, id_n) %>%
  # le nouveau-né : le plus jeune membre de moins de 2 ans, s'il y a naissance
  mutate(nouveau_ne = row_number() == 1 & naiss01 == 1 & age <= 1) %>%
  ungroup() %>% filter(!nouveau_ne) %>% compter_membres()

df <- df %>% left_join(compo, by = c("annee", "id_n")) %>% ajouter_place()

# ── §3 Descriptif ──────────────────────────────────────────────────────────
VAGUES_TAUX <- setdiff(unique(df$annee), c("2022", "2023"))     # anomalie de pondération
desc <- df %>% filter(annee %in% VAGUES_TAUX) %>% group_by(rang, place) %>%
  summarise(n = n(), naissances = sum(naiss01),
            part_pct = sum(poids), taux_pct = 100 * weighted.mean(naiss01, poids),
            surface_mediane = wquantile(surface, poids, .5), pieces_moy = weighted.mean(pieces, poids),
            .groups = "drop") %>%
  group_by(rang) %>% mutate(part_pct = 100 * part_pct / sum(part_pct)) %>% ungroup()
cat("\nSituation au regard de la norme, par rang :\n")
print(as.data.frame(desc %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)
par_annee <- df %>% group_by(annee, rang, place) %>% summarise(n = n(), poids = sum(poids), .groups = "drop") %>%
  group_by(annee, rang) %>% mutate(part_pct = 100 * poids / sum(poids)) %>% ungroup() %>% select(-poids)
cat("\nPart des couples par situation, selon l'année :\n")
print(as.data.frame(par_annee %>% select(-n) %>% mutate(part_pct = round(part_pct, 1)) %>%
  tidyr::pivot_wider(names_from = annee, values_from = part_pct)), row.names = FALSE)
cat("\nCouples sans enfant : surface selon la place disponible (T3 = 3 pièces) :\n")
print(as.data.frame(df %>% filter(rang == "1er enfant") %>% count(pieces = pmin(pieces, 5), sous60) %>%
  tidyr::pivot_wider(names_from = sous60, values_from = n)), row.names = FALSE)

# ── §4 Modèles ─────────────────────────────────────────────────────────────
des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
CTRL <- ~ cout_m2_reel + nv_10k + statut3 + age_c + I(age_c^2) + demenage + csp + urbain +
  zeat + factor(annee)
PAR <- ~ . + nb_enfants + taille_avant
SPECS <- list("Place seule"            = update(CTRL, naiss01 ~ place + .),
              "Place et surface (+10 m2)" = update(CTRL, naiss01 ~ place + surface_10 + .),
              "Place et seuil de 60 m2"   = update(CTRL, naiss01 ~ place + sous60 + .))
CHAMPS <- list("1er enfant" = filter(df, rang == "1er enfant"),
               "Rang 2 et plus" = filter(df, rang == "Rang 2+"))
res <- imap_dfr(CHAMPS, function(d, ch) imap_dfr(SPECS, function(f, sp) {
  if (ch != "1er enfant") f <- update(f, PAR)
  d <- droplevels(d)
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
  vars <- intersect(c("place", "surface_10", "sous60"), all.vars(f))
  as_tibble(avg_slopes(m, variables = vars, wts = m$prior.weights)) %>%
    transmute(echantillon = ch, specification = sp, variable = term, contraste = contrast,
              effet_pts = 100 * estimate, ic_bas = 100 * conf.low, ic_haut = 100 * conf.high,
              p = p.value, taux_pct = 100 * weighted.mean(d$naiss01, d$poids),
              n = nrow(m$model), naissances = sum(m$y), deviance = deviance(m))
}))
cat("\nEffets marginaux (points) :\n")
print(as.data.frame(res %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §5 Test prospectif : la place manquante prédit-elle les naissances
#     suivantes ? (couples suivis du script 43) ─────────────────────────────
suivis <- read_csv("Output/panel_horizon_long_couples.csv", show_col_types = FALSE,
                   col_types = cols(id_n = col_character(), annee = col_character(),
                                    .default = col_guess()))
pan <- df %>% inner_join(suivis, by = c("annee", "id_n")) %>%
  mutate(couple_vagues = factor(couple_vagues), annee_f = factor(annee),
         sans_enfant_t = nb_enf == 0, nb_enfants_t = cut(nb_enf, c(-Inf, 0, 1, 2, Inf)))
# Place mesurée à la vague de base, avec la composition OBSERVÉE (nouveau-né
# compris) pour les naissances suivantes : on la recalcule sans retirer le bébé.
compo_obs <- compter_membres(membres)
pan <- pan %>% mutate(place_base = place) %>%
  select(-c(jg, jf, ag, af, adultes, besoin, supp, marge, place)) %>%
  left_join(compo_obs, by = c("annee", "id_n")) %>% ajouter_place() %>%
  rename(place_t = place, place = place_base)
F_T <- update(CTRL, naiss01 ~ place + . - factor(annee) + annee_f)
F_S <- update(CTRL, naiss_suite ~ place_t + . - factor(annee) + couple_vagues + nb_enfants_t + taille + naiss01)
prosp <- imap_dfr(list("1er enfant" = TRUE, "Rang 2 et plus" = FALSE), function(r1, ch) {
  bind_rows(
    { d <- droplevels(filter(pan, (nb_enf_avant == 0) == r1))
      f <- if (r1) F_T else update(F_T, PAR)
      m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
      as_tibble(avg_slopes(m, variables = "place", wts = m$prior.weights)) %>%
        mutate(naissance = "A la vague de base", taux = weighted.mean(d$naiss01, d$poids),
               n = nrow(d), naissances = sum(d$naiss01)) },
    { d <- droplevels(filter(pan, sans_enfant_t == r1))
      f <- if (r1) update(F_S, . ~ . - nb_enfants_t - taille - naiss01) else F_S
      m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
      as_tibble(avg_slopes(m, variables = "place_t", wts = m$prior.weights)) %>%
        mutate(naissance = "Suivantes, jusqu'a la derniere vague",
               taux = weighted.mean(d$naiss_suite, d$poids),
               n = nrow(d), naissances = sum(d$naiss_suite)) }) %>%
    transmute(echantillon = ch, naissance, n, naissances, contraste = contrast, effet_pts = 100 * estimate,
              ic_bas = 100 * conf.low, ic_haut = 100 * conf.high, p = p.value,
              effet_pct_du_taux = 100 * estimate / taux)
})
cat("\nTest prospectif (couples suivis, script 43) :\n")
print(as.data.frame(prosp %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

ecrire(bind_rows(desc %>% mutate(bloc = "Descriptif", .before = 1),
                 par_annee %>% mutate(bloc = "Part par annee", .before = 1),
                 res %>% mutate(bloc = "Modeles en coupe", .before = 1),
                 prosp %>% mutate(bloc = "Test prospectif", .before = 1)),
       "Output/norme_peuplement.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L10 · Intervalles de confiance de la décomposition (bootstrap)
#  Script d'origine : R/45_bootstrap_decomposition.R
#  Période SRCV : 2014 (vagues 2014-2025)
#  Rôle : Article : intervalles de la décomposition (tab:decompo). 500 tirages, ceux de l'article (le script
#         d'origine en prend 300 si SRCV_BOOT n'est pas posé) ; graines fixées, résultats identiques.
#         Exécutée dans l'environnement global (calcul parallèle), nettoyé ensuite.
#  Écrit dans Output/ : decomposition_bootstrap.csv
# ════════════════════════════════════════════════════════════════════════════
section("L10", "Intervalles de confiance de la décomposition (bootstrap)", periode = 2014, isole = FALSE, {
if (Sys.getenv("SRCV_BOOT") == "") Sys.setenv(SRCV_BOOT = "500")   # 500 tirages : ceux de l'article
# ============================================================================
#  SRCV — 45. Intervalles de confiance de la décomposition (bootstrap)
# ----------------------------------------------------------------------------
#  La décomposition des scripts 23 (§5) et 30 (d) donne des valeurs centrales
#  et des bornes selon la spécification, sans intervalle statistique. Ici, on
#  rééchantillonne les ménages (grappes id_cluster, tirées avec remise dans
#  chaque vague), on réestime les modèles « logement prédéterminé » (couples
#  installés depuis 3 ans ou plus) et on refait les contrefactuels :
#  surface, prix au m², statuts d'occupation, surface + prix, logement
#  complet ; en spécification linéaire, puis en tranches 50/70/90/120 et
#  60/90/120. Intervalles à 95 % par les centiles.
#  Les modèles sont estimés par glm pondéré (mêmes coefficients que svyglm ;
#  l'incertitude vient du rééchantillonnage).
#  Période : ANNEE_BASE -> 2025 (SRCV_DEBUT=2014 : 2014-2025 ; sinon 2010-2025).
#  Sortie : Output/decomposition_bootstrap.csv (suffixée selon SRCV_DEBUT)
# ============================================================================

activer_cache_prepa()
IPC <- charger_ipc()
set.seed(2026)
B <- as.integer(Sys.getenv("SRCV_BOOT", "300"))
ANCIENNETE_MIN <- 3
BAISSE <- (ICF_2025 - ICF_BASE) / ICF_BASE

df <- bind_rows(imap(millesimes_prepares(restreindre = TRUE),
                     ~ .x %>% select(any_of(c(VARS_INTERET, "datent"))))) %>%
  mutate(annee_num       = as.integer(annee),
         naiss01         = as.integer(naissance == "Oui"),
         cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
         niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
         surface_10 = surface / 10, nv_10k = niveau_vie_reel / 10000,
         anciennete = annee_num - datent,
         annee_f = factor(annee),
         across(where(is.factor) & !annee_f, ~ factor(as.character(.))),
         statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                              "Proprietaire_non_accedant"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0)
F_POOLE <- naiss01 ~ surface_10 + cout_m2_reel + nv_10k + statut3 + age_c + I(age_c^2) +
  demenage + csp + urbain + zeat + annee_f + nb_enfants + taille_avant
# Même échantillon que les scripts 23 et 30 : les observations incomplètes sont
# écartées de l'estimation (glm), pas des distributions de référence.

DECOUPAGES <- list("Lineaire" = NULL, "Tranches 50/70/90/120" = c(-Inf, 50, 70, 90, 120, Inf),
                   "Tranches 60/90/120" = c(-Inf, 60, 90, 120, Inf))
tranches <- function(d, s) if (is.null(s)) d else
  d %>% mutate(surf_tr = factor(cut(surface, s, labels = paste0("T", seq_len(length(s) - 1)),
                                    right = FALSE), levels = paste0("T", seq_len(length(s) - 1))))
formule <- function(s) if (is.null(s)) F_POOLE else update(F_POOLE, . ~ . - surface_10 + surf_tr)
# Chez les installés, certains facteurs n'ont qu'une modalité (demenage) : retirés.
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
predire <- function(m, d, w = d$poids)
  weighted.mean(predict(m, newdata = d, type = "response"), w, na.rm = TRUE)

decomposer <- function(d) {
  db <- filter(d, annee == ANNEE_BASE); d25 <- filter(d, annee == "2025")
  di <- filter(d, anciennete >= ANCIENNETE_MIN)
  part <- function(x) prop.table(tapply(x$poids, x$statut3, sum))
  w_statut <- d25$poids * unname((part(db) / part(d25))[as.character(d25$statut3)])
  cf_s <- d25 %>% mutate(surface = transposer(surface, poids, db$surface, db$poids),
                         surface_10 = surface / 10)
  cf_p <- d25 %>% mutate(cout_m2_reel = transposer(cout_m2_reel, poids, db$cout_m2_reel, db$poids))
  cf_sp <- cf_s %>% mutate(cout_m2_reel = cf_p$cout_m2_reel)
  imap_dfr(DECOUPAGES, function(s, lib) {
    dt <- droplevels(tranches(di, s))
    m <- suppressWarnings(glm(elaguer(formule(s), dt), data = dt, weights = poids / mean(poids),
                              family = quasibinomial(link = "probit")))
    p0 <- predire(m, tranches(d25, s))
    tibble(specification = lib,
           canal = c("Surface", "Prix au m2", "Statuts d'occupation",
                     "Surface + prix (borne haute, sans les statuts)", "Logement complet"),
           ecart = c(predire(m, tranches(cf_s, s)), predire(m, tranches(cf_p, s)),
                     predire(m, tranches(d25, s), w_statut), predire(m, tranches(cf_sp, s)),
                     predire(m, tranches(cf_sp, s), w_statut)) / p0 - 1) %>%
      mutate(part_de_la_baisse_pct = 100 * ecart / -BAISSE)
  })
}

centrale <- decomposer(df)
cat("Valeurs centrales (", ANNEE_BASE, "-2025) :\n"); print(as.data.frame(centrale))

# Bootstrap : grappes tirées avec remise dans chaque vague, tirages répartis
# sur les cœurs de la machine.
grappes <- df %>% distinct(annee, id_cluster)
tirer <- function(b) {
  g <- grappes %>% group_by(annee) %>% slice_sample(prop = 1, replace = TRUE) %>% ungroup()
  d <- g %>% inner_join(df, by = c("annee", "id_cluster"), relationship = "many-to-many")
  r <- tryCatch(decomposer(d), error = function(e) NULL)
  if (is.null(r)) NULL else mutate(r, tirage = b)
}
cl <- parallel::makeCluster(max(1, parallel::detectCores() - 1))
parallel::clusterEvalQ(cl, suppressPackageStartupMessages(library(tidyverse)))
parallel::clusterExport(cl, c("grappes", "df", "decomposer", "DECOUPAGES", "tranches", "formule",
                              "elaguer", "predire", "transposer", "rang_pondere", "wquantile",
                              "ANNEE_BASE", "BAISSE", "ANCIENNETE_MIN", "F_POOLE"))
parallel::clusterSetRNGStream(cl, 2026)
tirages <- bind_rows(parallel::parLapply(cl, seq_len(B), tirer))
parallel::stopCluster(cl)
ic <- tirages %>% group_by(specification, canal) %>%
  summarise(ic_bas = quantile(part_de_la_baisse_pct, .025),
            ic_haut = quantile(part_de_la_baisse_pct, .975),
            tirages = n(), .groups = "drop")
res <- centrale %>% select(-ecart) %>% left_join(ic, by = c("specification", "canal")) %>%
  mutate(across(where(is.double), ~ round(.x, 1)))
cat("\nPart de la baisse de l'ICF (%), valeur centrale et intervalle à 95 % :\n")
print(as.data.frame(res), row.names = FALSE)
ecrire(res, "Output/decomposition_bootstrap.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L11 · Qui vient en premier : le déménagement ou la naissance ?
#  Script d'origine : R/46_ordre_evenements.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Article et bilan 3.4 : contrainte ou choix (ordre des événements).
# ════════════════════════════════════════════════════════════════════════════
section("L11", "Qui vient en premier : le déménagement ou la naissance ?", periode = "SRCV", {
# ============================================================================
#  SRCV — 46. Qui vient en premier : le déménagement ou la naissance ?
# ----------------------------------------------------------------------------
#  Si le logement est choisi en vue d'un enfant, les couples s'agrandissent
#  AVANT la naissance ; s'il la contraint, la naissance n'arrive qu'une fois
#  la place trouvée, et les couples à l'étroit qui ont un enfant quand même
#  déménagent APRÈS. Deux mesures :
#
#  A. En coupe (toutes les vagues de la période) : pour les couples qui ont eu
#     un enfant, année d'emménagement dans le logement actuel comparée à
#     l'année de naissance ; pour les autres, année d'emménagement comparée à
#     l'année d'enquête. Rythme de déménagement l'année de la naissance, un
#     an et deux ans avant, rapporté à celui des couples sans naissance.
#  B. En panel (vagues 2022 à 2025, trois vagues successives t-1, t, t+1) :
#     - naissance entre t et t+1 après un agrandissement entre t-1 et t ;
#     - agrandissement entre t et t+1 après une naissance entre t-1 et t ;
#     comparés aux couples qui n'ont pas déménagé (resp. pas eu d'enfant).
#     Agrandissement = déménagement vers au moins 10 m² de plus ou une pièce
#     de plus. Naissance = nouvel enfant, né depuis la vague précédente.
#  Statistiques non pondérées (séquences d'événements), avec effectifs et
#  intervalles de Wilson.
#  Sortie : Output/ordre_evenements.csv
# ============================================================================

activer_cache_prepa()

wilson <- function(x, n) {
  p <- x / n; z <- 1.96; d <- 1 + z^2 / n
  c <- p + z^2 / (2 * n); e <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  tibble(pct = 100 * p, ic_bas = 100 * (c - e) / d, ic_haut = 100 * (c + e) / d)
}

df <- bind_rows(millesimes_prepares(restreindre = TRUE)) %>%
  select(any_of(c(VARS_INTERET, "datent"))) %>%
  mutate(annee_num = as.integer(annee), id_n = normaliser_id(id),
         naiss01 = as.integer(naissance == "Oui"),
         rang = if_else(nb_enf_avant == 0, "Premier enfant", "Rang 2 ou plus"),
         petit = if_else(surface < 60, "Moins de 60 m2", "60 m2 ou plus")) %>%
  filter(!is.na(datent), datent <= annee_num, !is.na(surface))

# Individus : année de naissance et identifiant personnel
individus <- imap_dfr(VAGUES[unique(df$annee)], function(cfg, an) {
  i <- lire_srcv(cfg$ind); names(i) <- toupper(names(i))
  anais <- if ("ANAIS" %in% names(i)) num(i$ANAIS) else as.integer(an) - ages_individus(i, an)
  tibble(annee = an, id_n = cle_menage_ind(i), pid = normaliser_id(i$RB030), anais = anais,
         lien = trimws(as.character(i$LIENPREF)))
})

# ── A. En coupe : déménagement l'année de la naissance, un et deux ans avant
naissances <- individus %>% filter(lien %in% c("02", "2")) %>%
  group_by(annee, id_n) %>% summarise(an_naiss = max(anais), .groups = "drop")
a <- df %>% left_join(naissances, by = c("annee", "id_n")) %>%
  mutate(reference = if_else(naiss01 == 1 & !is.na(an_naiss), an_naiss, annee_num),
         ecart = datent - reference,
         moment = case_when(ecart >= 1 ~ "Apres la naissance",
                            ecart == 0 ~ "L'annee meme",
                            ecart == -1 ~ "Un an avant",
                            ecart == -2 ~ "Deux ans avant",
                            TRUE ~ "Trois ans avant ou plus"),
         groupe = if_else(naiss01 == 1, "Couples avec naissance", "Couples sans naissance"))
#  Pour les couples sans naissance, « l'année même » est l'année d'enquête : on
#  ne garde que les femmes de 25 à 39 ans, l'âge des naissances.
a <- a %>% filter(age_femme >= 25, age_femme <= 39)
coupe <- a %>% group_by(groupe, rang, moment) %>% summarise(n = n(), .groups = "drop") %>%
  group_by(groupe, rang) %>% mutate(total = sum(n)) %>% ungroup() %>%
  bind_cols(wilson(.$n, .$total)) %>%
  mutate(moment = factor(moment, c("Trois ans avant ou plus", "Deux ans avant", "Un an avant",
                                   "L'annee meme", "Apres la naissance"))) %>% arrange(groupe, rang, moment)
cat("\nA. Année d'emménagement dans le logement actuel (femmes de 25 à 39 ans) :\n")
print(as.data.frame(coupe %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── B. En panel : trois vagues successives des fichiers 2022-2025 ──────────
FPR <- intersect(c("2022", "2023", "2024", "2025"), unique(df$annee))
vague <- df %>% filter(annee %in% FPR) %>%
  select(annee, annee_num, id_n, surface, pieces, datent, nb_enf, rang, petit, age_femme)
ind_fpr <- individus %>% filter(annee %in% FPR)
nouveaux <- function(t0, t1) {
  avant <- ind_fpr %>% filter(annee == t0) %>% select(id_n, pid)
  ind_fpr %>% filter(annee == t1, anais >= as.integer(t0)) %>%
    anti_join(avant, by = c("id_n", "pid")) %>% distinct(id_n) %>% mutate(naiss = 1L)
}
etape <- function(t0, t1) {
  x0 <- vague %>% filter(annee == t0); x1 <- vague %>% filter(annee == t1)
  x0 %>% inner_join(x1 %>% select(id_n, surface1 = surface, pieces1 = pieces, datent1 = datent),
                    by = "id_n") %>%
    left_join(nouveaux(t0, t1), by = "id_n") %>%
    transmute(id_n, t0 = t0, naiss = coalesce(naiss, 0L),
              demenage = datent1 > datent,
              agrandi = demenage & (surface1 >= surface + 10 | pieces1 > pieces),
              rang, petit)
}
triples <- map_dfr(seq_len(length(FPR) - 2), function(k) {
  e1 <- etape(FPR[k], FPR[k + 1]); e2 <- etape(FPR[k + 1], FPR[k + 2])
  inner_join(e1 %>% select(id_n, naiss1 = naiss, agrandi1 = agrandi, demenage1 = demenage, rang, petit),
             e2 %>% select(id_n, naiss2 = naiss, agrandi2 = agrandi),
             by = "id_n") %>% mutate(triple = paste(FPR[k], FPR[k + 2], sep = "-"))
})
cat("\nB. Couples présents trois vagues de suite :", nrow(triples), "\n")
proba <- function(d, cond, y, lib) d %>% group_by(rang, condition = {{ cond }}) %>%
  summarise(x = sum({{ y }}), n = n(), .groups = "drop") %>%
  bind_cols(wilson(.$x, .$n)) %>% mutate(mesure = lib, .before = 1)
panel <- bind_rows(
  proba(triples %>% mutate(c = if_else(agrandi1, "Agrandi entre t-1 et t",
                                       if_else(demenage1, "Autre demenagement", "Pas de demenagement"))),
        c, naiss2, "Naissance entre t et t+1, selon le logement entre t-1 et t"),
  proba(triples %>% mutate(c = if_else(naiss1 == 1, "Naissance entre t-1 et t", "Pas de naissance")),
        c, agrandi2, "Agrandissement entre t et t+1, selon la naissance entre t-1 et t"),
  proba(triples %>% mutate(c = if_else(naiss1 == 1, "Naissance entre t-1 et t", "Pas de naissance")),
        c, agrandi1, "Agrandissement entre t-1 et t, selon la naissance entre t-1 et t"))
cat("\nB. Séquences dans le panel (%, non pondéré) :\n")
print(as.data.frame(panel %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)
cat("\nB bis. Couples logés sous 60 m2 à la première vague :\n")
panel_petits <- bind_rows(
  proba(filter(triples, petit == "Moins de 60 m2") %>%
          mutate(c = if_else(naiss1 == 1, "Naissance entre t-1 et t", "Pas de naissance")),
        c, agrandi2, "Agrandissement entre t et t+1, selon la naissance entre t-1 et t (sous 60 m2)"),
  proba(filter(triples, petit == "Moins de 60 m2") %>%
          mutate(c = if_else(agrandi1, "Agrandi entre t-1 et t", "Pas agrandi")),
        c, naiss2, "Naissance entre t et t+1, selon l'agrandissement entre t-1 et t (sous 60 m2)"))
print(as.data.frame(panel_petits %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

ecrire(bind_rows(coupe %>% mutate(bloc = "A. Coupe : annee d'emmenagement", moment = as.character(moment),
                                  .before = 1),
                 panel %>% mutate(bloc = "B. Panel : sequences", .before = 1),
                 panel_petits %>% mutate(bloc = "B. Panel : sous 60 m2", .before = 1)),
       "Output/ordre_evenements.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L12 · Robustesse : urbanisation et âge du conjoint
#  Script d'origine : R/36_robustesse_urbain_age_conjoint.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Article : robustesse du modèle principal.
#  Écrit dans Output/ : robustesse_urbain_age_conjoint.csv
# ════════════════════════════════════════════════════════════════════════════
section("L12", "Robustesse : urbanisation et âge du conjoint", periode = "SRCV", {
# ============================================================================
#  SRCV — 36. Robustesse du modèle principal : degré d'urbanisation et âge
#             du conjoint
# ----------------------------------------------------------------------------
#  Le modèle de 23 (F_POOLE, F_RANG1, F_RANG2) est réestimé sous quatre
#  variantes, et l'effet marginal moyen de la surface comparé :
#   - Référence    : spécification de 23.
#   - Sans DB100   : `urbain` retiré. La nomenclature DEGURBA est révisée vers
#                    2011-2012 ; avec des effets fixes d'année, un contrôle dont
#                    les niveaux glissent n'est pas forcément neutre.
#   - DB100 x période : `urbain` croisé avec un indicateur 2014 et après, qui
#                    laisse la variable jouer différemment de part et d'autre
#                    de la révision (sans objet avec SRCV_DEBUT=2014).
#   - Âge du conjoint : âge de l'homme du couple (centré, + carré) ajouté à
#                    l'âge de la femme ; même champ que la référence, restreint
#                    aux couples où cet âge est connu.
#   - ZEAT 6 -> Sud-Ouest : le code « 6 » de 2014, absent de la nomenclature,
#                    est le Sud-Ouest (cf. 00_utils.R) ; on le fusionne.
#  Sortie : Output/robustesse_urbain_age_conjoint.csv (suffixée selon SRCV_DEBUT)
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()
IPC <- charger_ipc()

# ── Données : même préparation que 23 §0, plus l'âge du conjoint ────────────
df <- bind_rows(millesimes_prepares(restreindre = TRUE)) %>%
  mutate(
    annee_num       = as.integer(annee),
    naiss01         = as.integer(naissance == "Oui"),
    cout_m2_reel    = deflater(cout_m2,    annee_num,     IPC, base = 2025),
    niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
    surface_10      = surface / 10,
    nv_10k          = niveau_vie_reel / 10000,
    rang            = if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+"),
    age_homme       = case_when(trimws(as.character(sexe_pr)) == "1" ~ age_pr,
                                trimws(as.character(sexe_cj)) == "1" ~ age_cj,
                                TRUE ~ NA_real_),
    age_h_c         = (age_homme - 32) / 10,
    apres_2014      = factor(if_else(annee_num >= 2014, "Apres", "Avant")),
    zeat_corr       = factor(if_else(as.character(zeat) == "Code 6 (2014)", "Sud-Ouest",
                                     as.character(zeat))),
    across(where(is.factor), ~ factor(as.character(.))),
    statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                         "Proprietaire_non_accedant"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0)

cat("Champ :", nrow(df), "observations |", sum(df$naiss01), "naissances |",
    "age du conjoint connu :", sum(!is.na(df$age_homme)), "\n")

des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}

F_BASE  <- naiss01 ~ surface_10 + cout_m2_reel + nv_10k + statut3 +
  age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee)
F_POOLE <- update(F_BASE, . ~ . + nb_enfants + taille_avant)

variantes <- list(
  "Reference"         = function(f) f,
  "Sans DB100"        = function(f) update(f, . ~ . - urbain),
  "DB100 x periode"   = function(f) update(f, . ~ . + urbain:apres_2014),
  "Age du conjoint"   = function(f) update(f, . ~ . + age_h_c + I(age_h_c^2)),
  "ZEAT 6 -> Sud-Ouest" = function(f) update(f, . ~ . - zeat + zeat_corr))

champs <- list(
  "Ensemble"       = list(d = df,                               f = F_POOLE),
  "1er enfant"     = list(d = filter(df, rang == "1er enfant"), f = F_BASE),
  "Rang 2 et plus" = list(d = filter(df, rang == "Rang 2+"),    f = F_POOLE))

res <- list()
for (ch in names(champs)) for (v in names(variantes)) {
  if (v == "DB100 x periode" && ANNEE_DEBUT >= 2014) next
  d <- champs[[ch]]$d
  # La variante âge du conjoint et sa référence portent sur le même champ
  if (v == "Age du conjoint") d <- filter(d, !is.na(age_h_c))
  d <- droplevels(d)
  m <- svyglm(elaguer(variantes[[v]](champs[[ch]]$f), d), design = des(d),
              family = quasibinomial(link = "probit"))
  a <- as_tibble(avg_slopes(m, variables = "surface_10", wts = m$prior.weights))
  res[[length(res) + 1]] <- tibble(
    echantillon = ch, variante = v, n = nrow(d),
    ame_pts = 100 * a$estimate, se = 100 * a$std.error,
    conf.low = 100 * a$conf.low, conf.high = 100 * a$conf.high, p.value = a$p.value)
}

sortie <- bind_rows(res) %>% mutate(across(where(is.double), ~ round(.x, 4)))
print(as.data.frame(sortie), row.names = FALSE)
ecrire(sortie, "Output/robustesse_urbain_age_conjoint.csv")
cat("\nExporte : Output/robustesse_urbain_age_conjoint", SUFFIXE_PERIODE, ".csv\n", sep = "")
})

# ════════════════════════════════════════════════════════════════════════════
#  L13 · Tests des prédictions du modèle à générations imbriquées
#  Script d'origine : R/32_tests_modele_olg.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Article : niveau de vie sans puis avec la surface (tab:revenu), deux régions (tab:geo),
#         sensibilité par tercile (P5). Note de modélisation.
#  Écrit dans Output/ : tests_modele_olg.csv
# ════════════════════════════════════════════════════════════════════════════
section("L13", "Tests des prédictions du modèle à générations imbriquées", periode = "SRCV", {
# ============================================================================
#  SRCV — Tests des prédictions du modèle à générations imbriquées
#  (pdf/modele_olg/modele_olg.tex)
# ----------------------------------------------------------------------------
#  1. Le revenu n'agit qu'à travers la surface : effet du niveau de vie sans
#     puis avec la surface (variante E, et mesure Insee pour comparaison).
#  2. Sensibilité à la surface selon le revenu : effet de +10 m² par tercile
#     de niveau de vie (le modèle prédit des ménages modestes plus sensibles).
#  3. Deux régions : surfaces, coût au m², niveau de vie et taux de naissance
#     par tranche d'unité urbaine ; rapports observés et prédits
#     (κ = x_u/x_r = (w_u/w_r)^(-1/γ), p_u/p_r = (w_u/w_r)^((1+γ)/γ), γ = 0,43).
#  4. À surface donnée, la ville n'a pas d'effet : effet de la tranche d'unité
#     urbaine sans puis avec la surface.
#  Période : SRCV_DEBUT (00_config.R). Sortie : Output/tests_modele_olg[_2014].csv
# ============================================================================

library(survey); library(marginaleffects)
activer_cache_prepa()
IPC <- charger_ipc()
GAMMA <- 0.3 / 0.7

df <- bind_rows(imap(millesimes_prepares(restreindre = TRUE),
                     ~ .x %>% select(any_of(c(VARS_INTERET, "datent"))))) %>%
  mutate(annee_num = as.integer(annee), naiss01 = as.integer(naissance == "Oui"),
         cout_m2_reel = deflater(cout_m2, annee_num, IPC, base = 2025),
         nv_e     = deflater(niveau_vie,       annee_num - 1, IPC, base = 2025),
         nv_insee = deflater(niveau_vie_insee, annee_num - 1, IPC, base = 2025),
         surface_10 = surface / 10, nv_10k = nv_e / 1e4, nv_insee_10k = nv_insee / 1e4,
         rang = factor(if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+")),
         across(where(is.factor), ~ factor(as.character(.))),
         statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                              "Proprietaire_non_accedant"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel), !is.na(statut3),
         !is.na(age_femme), !is.na(nv_e), !is.na(poids), poids > 0)
cat("Vagues :", paste(sort(unique(df$annee)), collapse = ", "), "|", nrow(df), "obs,",
    sum(df$naiss01), "naissances\n")

des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) && is.factor(d[[v]]) &&
                        nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
probit <- function(f, d) { d <- droplevels(d)
  svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit")) }
ame <- function(m, v, ...) as_tibble(avg_slopes(m, variables = v, wts = m$prior.weights, ...)) %>%
  mutate(across(any_of(c("estimate", "std.error", "conf.low", "conf.high")), ~ 100 * .x))
CTRL <- "statut3 + age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee)"
spec <- function(rhs, rang1) as.formula(paste("naiss01 ~", rhs, "+", CTRL,
                                              if (!rang1) "+ nb_enfants + taille_avant" else ""))
champs <- list("Ensemble" = function(d) d, "1er enfant" = function(d) filter(d, rang == "1er enfant"))
res <- list()

# ── 1. Revenu, sans puis avec la surface ────────────────────────────────────
for (ch in names(champs)) {
  d <- champs[[ch]](df); r1 <- ch == "1er enfant"
  for (mes in c("nv_10k", "nv_insee_10k")) for (s in c(FALSE, TRUE)) {
    m <- probit(spec(paste(mes, "+ cout_m2_reel", if (s) "+ surface_10" else ""), r1), d)
    res[[length(res) + 1]] <- ame(m, c(mes, if (s) "surface_10")) %>%
      transmute(test = "1. Revenu et surface", champ = ch,
                specification = paste(if (mes == "nv_10k") "Niveau de vie E" else "Niveau de vie Insee",
                                      if (s) "avec surface" else "sans surface"),
                terme = term, estimate, std.error, p.value)
  }
}

# ── 2. Effet de la surface par tercile de niveau de vie ─────────────────────
df <- df %>% group_by(annee) %>%
  mutate(tercile = factor(cut(nv_e, c(-Inf, wquantile(nv_e, poids, c(1/3, 2/3)), Inf),
                              labels = c("T1 modeste", "T2", "T3 aise")))) %>% ungroup()
for (ch in names(champs)) {
  d <- champs[[ch]](df)
  m <- probit(spec("surface_10 * tercile + cout_m2_reel", ch == "1er enfant"), d)
  w <- regTermTest(m, ~ surface_10:tercile)$p[1]
  res[[length(res) + 1]] <- ame(m, "surface_10", by = "tercile") %>%
    transmute(test = "2. Surface par tercile", champ = ch, specification = as.character(tercile),
              terme = "surface_10", estimate, std.error, p.value, wald_p = w)
}

# ── 3. Deux régions : descriptif par tranche d'unité urbaine ────────────────
dd <- df %>% filter(!is.na(densite)) %>% mutate(densite = factor(densite, levels = DENSITE_LIB))
desc <- dd %>% filter(!annee %in% c("2022", "2023")) %>% group_by(densite) %>%
  summarise(n = n(), nv_e = weighted.mean(nv_e, poids) / 1e3,
            nv_insee = weighted.mean(nv_insee, poids) / 1e3,
            surface = weighted.mean(surface, poids), cout_m2 = weighted.mean(cout_m2_reel, poids),
            taux_tous = 100 * weighted.mean(naiss01, poids),
            taux_rang1 = 100 * weighted.mean(naiss01[rang == "1er enfant"], poids[rang == "1er enfant"]),
            .groups = "drop")
r <- filter(desc, densite == "Rural")
desc <- desc %>% mutate(ratio_revenu = nv_e / r$nv_e, ratio_surface = surface / r$surface,
                        ratio_prix = cout_m2 / r$cout_m2,
                        surface_predite = ratio_revenu^(-1 / GAMMA),
                        prix_predit = ratio_revenu^((1 + GAMMA) / GAMMA))
cat("\nDescriptif par tranche d'unité urbaine (hors 2022-2023) :\n")
print(as.data.frame(desc %>% mutate(across(where(is.numeric), ~ round(.x, 2)))))
res[[length(res) + 1]] <- desc %>%
  tidyr::pivot_longer(-densite, names_to = "terme", values_to = "estimate") %>%
  transmute(test = "3. Deux regions (descriptif)", champ = "Ensemble",
            specification = as.character(densite), terme, estimate)

# ── 4. Effet de la ville, sans puis avec la surface ─────────────────────────
for (ch in names(champs)) {
  d <- champs[[ch]](dd)
  for (s in c(FALSE, TRUE)) {
    m <- probit(update(spec(paste("densite + nv_10k", if (s) "+ surface_10 + cout_m2_reel" else ""),
                            ch == "1er enfant"), . ~ . - urbain), d)
    w <- regTermTest(m, ~ densite)$p[1]
    res[[length(res) + 1]] <- ame(m, "densite") %>%
      transmute(test = "4. Effet ville", champ = ch,
                specification = if (s) "avec surface" else "sans surface",
                terme = contrast, estimate, std.error, p.value, wald_p = w)
  }
}

sortie <- bind_rows(res) %>% mutate(across(where(is.numeric), ~ round(.x, 4)))
print(as.data.frame(sortie %>% filter(test != "3. Deux regions (descriptif)")), row.names = FALSE)
ecrire(sortie, "Output/tests_modele_olg.csv")
cat("\nExporté : Output/tests_modele_olg", SUFFIXE_PERIODE, ".csv\n", sep = "")
})

# ════════════════════════════════════════════════════════════════════════════
#  L14 · Un effet de composition géographique ?
#  Script d'origine : R/33_composition_geographique.R
#  Période SRCV : 2006, défaut de 00_config.R (8 vagues, base 2010)
#  Rôle : Bilan : le modèle et ses prédictions (composition géographique).
#  Écrit dans Output/ : composition_geographique.csv
# ════════════════════════════════════════════════════════════════════════════
section("L14", "Un effet de composition géographique ?", periode = 2006, {
# ============================================================================
#  SRCV — 33. Un effet de composition géographique ?
# ----------------------------------------------------------------------------
#  Hypothèse : les jeunes couples se déplacent vers les grandes villes, où
#  l'espace est plus contraint et la natalité plus faible ; la natalité
#  agrégée baisse alors par composition, sans que le désir d'enfant change.
#
#  1. Répartition pondérée des couples (femme 15-49 ans) et des couples sans
#     enfant par tranche d'unité urbaine, vagues 2014, 2018, 2024 et 2025.
#  2. Taux de naissance par tranche (toutes naissances ; premières naissances
#     chez les couples sans enfant), par période de mesure de la naissance.
#  3. Effet de composition (shift-share) : variation relative du taux agrégé
#     que produit, à taux par tranche fixés, le passage de la répartition
#     2014 à la répartition 2025 ; brut, puis à structure par âge donnée
#     (répartition géographique comparée à l'intérieur de chaque classe
#     d'âge de la femme). Rapportée à la baisse de l'ICF 2014-2025.
#
#  ⚠️ 2022 et 2023 écartées (anomalie de pondération). Zonage tuu10 (2014,
#     2018) puis TUU2017 (2024, 2025) : une partie du glissement vers
#     l'urbain peut tenir au reclassement de communes entre les deux.
#  Sortie : Output/composition_geographique.csv
# ============================================================================

activer_cache_prepa()

preparer <- function(x) x %>%
  filter(annee %in% c("2014", "2018", "2024", "2025"), !is.na(densite),
         !is.na(poids), poids > 0, !is.na(age_femme), age_femme >= 15, age_femme <= 49) %>%
  mutate(densite = factor(as.character(densite), levels = DENSITE_LIB),
         naiss01 = as.integer(naissance == "Oui"),
         sans_enfant = nb_enf_avant == 0,
         en_couple = couple == "En_couple",
         periode = if_else(annee %in% c("2014", "2018"), "2014-2018", "2024-2025"),
         age_cl = cut(age_femme, c(14, 24, 29, 34, 39, 49),
                      labels = c("15-24", "25-29", "30-34", "35-39", "40-49")))
d  <- preparer(bind_rows(millesimes_prepares(restreindre = TRUE)))    # couples
df <- preparer(bind_rows(millesimes_prepares(restreindre = FALSE)))   # toutes les femmes PR/CJ

# Le champ des couples ignore la mise en couple : si les grandes villes la
# retardent, l'effet de composition passe par là. Le troisième champ prend
# toutes les femmes de 15 à 49 ans personnes de référence ou conjointes, en
# couple ou non (les femmes vivant chez leurs parents restent hors champ).
champs <- list("Tous les couples, toutes naissances" = function() d,
               "Couples sans enfant, premieres naissances" = function() filter(d, sans_enfant),
               "Toutes les femmes PR ou conjointes, toutes naissances" = function() df)

part <- function(x, ...) x %>% group_by(...) %>% summarise(w = sum(poids), .groups = "drop")

res <- list()
res[[length(res) + 1]] <- df %>% group_by(annee, densite) %>%
  summarise(valeur = 100 * weighted.mean(en_couple, poids, na.rm = TRUE), .groups = "drop") %>%
  transmute(champ = "Toutes les femmes PR ou conjointes", bloc = "0. Part en couple (%)",
            cle = as.character(densite), colonne = annee, valeur)

for (ch in names(champs)) {
  x <- champs[[ch]]()

  # 1. Répartition par tranche, par vague
  rep_ <- part(x, annee, densite) %>% group_by(annee) %>%
    mutate(valeur = 100 * w / sum(w)) %>% ungroup()
  res[[length(res) + 1]] <- rep_ %>%
    transmute(champ = ch, bloc = "1. Repartition (%)", cle = as.character(densite),
              colonne = annee, valeur)

  # 2. Taux de naissance par tranche et période
  taux <- x %>% group_by(periode, densite) %>%
    summarise(valeur = 100 * weighted.mean(naiss01, poids), n = n(), .groups = "drop")
  res[[length(res) + 1]] <- taux %>%
    transmute(champ = ch, bloc = "2. Taux de naissance (%)", cle = as.character(densite),
              colonne = periode, valeur)

  # 3. Shift-share brut et à structure par âge donnée, taux de chaque période
  s14 <- rep_ %>% filter(annee == "2014") %>% select(densite, s14 = valeur)
  s25 <- rep_ %>% filter(annee == "2025") %>% select(densite, s25 = valeur)
  # Répartition géographique à l'intérieur de chaque classe d'âge
  sa <- part(x %>% filter(annee %in% c("2014", "2025")), annee, age_cl, densite) %>%
    group_by(annee, age_cl) %>% mutate(s = w / sum(w)) %>% ungroup() %>%
    select(-w) %>% tidyr::pivot_wider(names_from = annee, values_from = s, names_prefix = "s",
                                      values_fill = 0)
  poids_age <- part(x %>% filter(annee == "2025"), age_cl) %>% mutate(pa = w / sum(w)) %>%
    select(age_cl, pa)
  for (per in c("2014-2018", "2024-2025")) {
    r <- taux %>% filter(periode == per) %>% select(densite, r = valeur)
    b <- s14 %>% inner_join(s25, by = "densite") %>% inner_join(r, by = "densite")
    brut <- 100 * (sum(b$s25 * b$r) / sum(b$s14 * b$r) - 1)
    ra <- x %>% filter(periode == per) %>% group_by(age_cl, densite) %>%
      summarise(r = weighted.mean(naiss01, poids), .groups = "drop")
    a <- sa %>% inner_join(ra, by = c("age_cl", "densite")) %>%
      group_by(age_cl) %>% summarise(t25 = sum(s2025 * r), t14 = sum(s2014 * r), .groups = "drop") %>%
      inner_join(poids_age, by = "age_cl")
    age <- 100 * (sum(a$pa * a$t25) / sum(a$pa * a$t14) - 1)
    baisse_icf <- 100 * (ICF_2025 / ICF_2014 - 1)
    res[[length(res) + 1]] <- tibble(
      champ = ch, bloc = "3. Effet de composition 2014 -> 2025", colonne = paste("taux", per),
      cle = c("Variation relative du taux agrege, brute (%)",
              "Variation relative du taux agrege, a structure par age donnee (%)",
              "Part de la baisse de l'ICF, brute (%)",
              "Part de la baisse de l'ICF, a structure par age donnee (%)"),
      valeur = c(brut, age, 100 * brut / baisse_icf, 100 * age / baisse_icf))
  }
}

sortie <- bind_rows(res) %>% mutate(valeur = round(valeur, 2))
print(as.data.frame(sortie %>% tidyr::pivot_wider(names_from = colonne, values_from = valeur)),
      row.names = FALSE)
write_csv(sortie, "Output/composition_geographique.csv")
cat("\nExporte : Output/composition_geographique.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L15 · Le patrimoine financier comme contrôle
#  Script d'origine : R/24_patrimoine_financier_controle.R
#  Période SRCV : 2006, défaut de 00_config.R (8 vagues, base 2010)
#  Rôle : Robustesse du modèle (étude et article).
#  Écrit dans Output/ : patrimoine_couverture.csv, controle_patrimoine_surface.csv, controle_patrimoine_statut.csv
# ════════════════════════════════════════════════════════════════════════════
section("L15", "Le patrimoine financier comme contrôle", periode = 2006, {
# ============================================================================
#  SRCV — 24. LE PATRIMOINE FINANCIER COMME CONTRÔLE
# ----------------------------------------------------------------------------
#  Question : les effets de la surface et du statut d'occupation sur la
#  naissance (script 23) survivent-ils quand on contrôle le COUSSIN FINANCIER
#  du ménage, en plus du niveau de vie (flux de revenu) ? Un ménage accédant
#  peut être plus enclin à avoir un enfant non pas grâce à son logement, mais
#  parce qu'il a aussi plus d'épargne de précaution — un canal que le revenu
#  courant ne capte pas.
#
#  SOURCE — module MRF* du fichier ménages (déclaratif, en tranches), présent
#  sur les 8 vagues : MRFEXO (livrets exonérés), MRFLIV (livrets imposables),
#  MRFASV (assurance-vie), MRFAUT (autres placements), MRFLOG (épargne
#  logement), MRFVAL (valeurs mobilières). MRFPEA n'existe qu'à partir de 2022
#  -> exclu du score pour rester comparable sur les 8 vagues. Les variantes
#  "B" (MRFVALB...) ne sont qu'un RAFFINEMENT de la tranche la plus haute du
#  produit correspondant (vérifié : MRFVALB n'est renseigné QUE quand MRFVAL
#  est à son code maximal) : elles ne comptent pas comme un produit distinct.
#
#  Le flag compagnon _DRAP (nom en minuscule en 2018 seulement) vaut
#  0 = ne détient pas ce produit (filtre, pas une non-réponse),
#  1 = détient, montant renseigné en tranche, -1/-2 = ne sait pas / refus.
#  Les tranches NE SONT PAS les mêmes d'une vague à l'autre (vérifié 2006 vs
#  2025 sur MRFLIV) : on ne peut donc pas sommer les codes bruts pour obtenir
#  un montant comparable. Le score utilisé ici normalise chaque produit par
#  son code maximal DANS LA VAGUE avant de sommer, ce qui reste un score
#  ordinal WAVE-COMPARABLE, pas un montant — suffisant pour un contrôle
#  (les effets fixes d'année absorbent le reste).
#
#  À LANCER DEPUIS LA RACINE DU PROJET :
#     source("R/24_patrimoine_financier_controle.R")
#
#  Sorties : patrimoine_couverture.csv, controle_patrimoine.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()

IPC <- charger_ipc()
if (!dir.exists("Output")) dir.create("Output")

# ── Extraction du patrimoine financier, une vague à la fois ────────────────
PRODUITS <- c("MRFEXO", "MRFLIV", "MRFASV", "MRFAUT", "MRFLOG", "MRFVAL")

col_ci <- function(d, motif) {
  # Colonnes 2018 en "_drap" minuscule -> recherche insensible a la casse.
  hit <- names(d)[toupper(names(d)) == toupper(motif)]
  if (length(hit) == 0) return(NULL)
  hit[1]
}

extraire_patrimoine <- function(annee) {
  d <- lire_srcv(chemin_men(annee))
  id <- trimws(as.character(d[[col_ci(d, "DB030")]]))

  par_produit <- map(PRODUITS, function(p) {
    c_val  <- col_ci(d, p)
    c_drap <- col_ci(d, paste0(p, "_DRAP"))
    val  <- num(d[[c_val]])
    drap <- num(d[[c_drap]])
    detient <- drap == 1
    refus   <- drap %in% c(-1, -2)
    max_code <- suppressWarnings(max(val[detient], na.rm = TRUE))
    score <- if_else(detient, val / max_code, if_else(refus, NA_real_, 0))
    tibble(detient = as.integer(detient), refus = as.integer(refus), score)
  })
  names(par_produit) <- PRODUITS

  tibble(
    annee = as.character(annee), id = id,
    nb_produits    = reduce(map(par_produit, "detient"), `+`),
    nb_refus       = reduce(map(par_produit, "refus"), `+`),
    patrimoine_score = reduce(map(par_produit, "score"), `+`, .init = 0) /
      length(PRODUITS)  # ramené à [0 ; 1], moyenne des scores normalisés
  ) %>%
    mutate(aucun_produit = as.integer(nb_produits == 0 & nb_refus == 0))
}

patrimoine <- map_dfr(names(VAGUES), extraire_patrimoine)

cat("Couverture du module patrimoine, par vague :\n")
couverture <- patrimoine %>% group_by(annee) %>%
  summarise(n = n(),
            nb_produits_moy = round(mean(nb_produits), 2),
            part_aucun_produit_pct = round(100 * mean(aucun_produit), 1),
            part_au_moins_1_refus_pct = round(100 * mean(nb_refus > 0), 1),
            .groups = "drop")
print(as.data.frame(couverture), row.names = FALSE)
write_csv(couverture, "Output/patrimoine_couverture.csv")

# ============================================================================
#  §1 — JOINTURE SUR LE CHAMP DE L'ÉTUDE (couples, femme 15-49 ans)
# ============================================================================
cat("\n\n########## §1 — JOINTURE SUR LE CHAMP DE L'ETUDE ##########\n")

SEUILS <- c(-Inf, 50, 70, 90, 120, Inf)
LIB_SEUILS <- c("Moins de 50 m2", "50 a 69 m2", "70 a 89 m2 (ref.)",
                "90 a 119 m2", "120 m2 et plus")

DONNEES_FEC <- millesimes_prepares(restreindre = TRUE)
df <- bind_rows(imap(DONNEES_FEC, ~ .x %>% select(any_of(VARS_INTERET)))) %>%
  mutate(annee_num = as.integer(annee),
         naiss01 = as.integer(naissance == "Oui"),
         cout_m2_reel = deflater(cout_m2, annee_num, IPC, base = 2025),
         niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
         surface_10 = surface / 10, nv_10k = niveau_vie_reel / 10000,
         rang = factor(if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+"),
                       levels = c("1er enfant", "Rang 2+")),
         across(where(is.factor), ~ factor(as.character(.))),
         statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                              "Proprietaire_non_accedant")),
         rang = factor(rang, levels = c("1er enfant", "Rang 2+"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0) %>%
  mutate(surf_tr = relevel(factor(cut(surface, SEUILS, labels = LIB_SEUILS,
                                      right = FALSE), levels = LIB_SEUILS),
                           ref = "70 a 89 m2 (ref.)")) %>%
  left_join(patrimoine, by = c("annee", "id"))

taux_jointure <- 100 * mean(!is.na(df$patrimoine_score))
cat("Taux de jointure sur le champ de l'etude :", round(taux_jointure, 1), "%\n")
cat("(", sum(is.na(df$patrimoine_score)), "menages non apparies sur",
    nrow(df), ")\n")

# Sanity check : le score de patrimoine croit-il avec le niveau de vie et le
# statut, comme attendu si la variable mesure bien quelque chose ?
cat("\nScore de patrimoine moyen par statut et niveau de vie (sanity check) :\n")
print(as.data.frame(df %>% filter(!is.na(patrimoine_score)) %>%
  group_by(statut3) %>%
  summarise(n = n(), score_moy = round(weighted.mean(patrimoine_score, poids), 3),
            nb_produits_moy = round(weighted.mean(nb_produits, poids), 2),
            aucun_produit_pct = round(100 * weighted.mean(aucun_produit, poids), 1),
            nv_k = round(weighted.mean(niveau_vie_reel, poids) / 1000, 1),
            .groups = "drop")), row.names = FALSE)

cat("\nCorrelation (non ponderee) score de patrimoine / niveau de vie reel :",
    round(cor(df$patrimoine_score, df$niveau_vie_reel, use = "complete.obs"), 3), "\n")

df_p <- df %>% filter(!is.na(patrimoine_score)) %>% droplevels()
cat("\nChamp retenu pour les modeles avec controle patrimoine :", nrow(df_p),
    "menages,", sum(df_p$naiss01), "naissances (", round(100 * nrow(df_p) / nrow(df), 1),
    "% du champ complet)\n")

des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
ame <- function(m, vars, ...) as_tibble(avg_slopes(m, variables = vars,
                                                   wts = m$prior.weights, ...))
en_points <- function(x) x %>% mutate(across(any_of(c("estimate", "std.error",
                                                      "conf.low", "conf.high")),
                                             ~ 100 * .x))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}

# ============================================================================
#  §2 — LE PATRIMOINE, EN CONTRÔLE DU MODÈLE SURFACE (linéaire ET en tranches)
# ----------------------------------------------------------------------------
#  Même champ (df_p) dans les deux colonnes "sans" / "avec" patrimoine, pour
#  que la comparaison ne soit pas polluée par le changement d'échantillon.
# ============================================================================
cat("\n\n########## §2 — SURFACE, AVEC ET SANS CONTROLE DE PATRIMOINE ##########\n")

F_LIN_SANS <- naiss01 ~ surface_10 + cout_m2_reel + nv_10k + statut3 +
  age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee) +
  nb_enfants + taille_avant
F_LIN_AVEC <- update(F_LIN_SANS, . ~ . + patrimoine_score)

F_TR_SANS <- update(F_LIN_SANS, . ~ . - surface_10 + surf_tr)
F_TR_AVEC <- update(F_TR_SANS, . ~ . + patrimoine_score)

estimer <- function(d, f, lib, var) {
  d <- droplevels(d)
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
  ame(m, var) %>% en_points() %>%
    transmute(specification = lib, n = nrow(d), naissances = sum(d$naiss01),
              variable = coalesce(term, contrast), ame_pts = estimate,
              se = std.error, conf.low, conf.high, p.value)
}

res_lin <- bind_rows(
  estimer(df_p, F_LIN_SANS, "Lineaire, sans patrimoine", "surface_10"),
  estimer(df_p, F_LIN_AVEC, "Lineaire, avec patrimoine", "surface_10"),
  estimer(filter(df_p, rang == "1er enfant"), F_LIN_SANS,
          "Lineaire, 1er enfant, sans patrimoine", "surface_10"),
  estimer(filter(df_p, rang == "1er enfant"), F_LIN_AVEC,
          "Lineaire, 1er enfant, avec patrimoine", "surface_10"))
cat("\nEffet de la surface, +10 m2 (specification lineaire) :\n")
print(as.data.frame(res_lin %>% mutate(across(where(is.numeric), ~ round(.x, 4)))),
      row.names = FALSE)

res_tr <- bind_rows(
  estimer(filter(df_p, rang == "1er enfant"), F_TR_SANS,
          "1er enfant, sans patrimoine", "surf_tr"),
  estimer(filter(df_p, rang == "1er enfant"), F_TR_AVEC,
          "1er enfant, avec patrimoine", "surf_tr"))
cat("\nEcart de probabilite par tranche de surface, 1er enfant :\n")
print(as.data.frame(res_tr %>% mutate(across(where(is.numeric), ~ round(.x, 3)))),
      row.names = FALSE)

# Effet propre du patrimoine lui-meme
m_patr <- svyglm(elaguer(F_TR_AVEC, filter(df_p, rang == "1er enfant")),
                 design = des(filter(df_p, rang == "1er enfant")),
                 family = quasibinomial(link = "probit"))
cat("\nEffet propre du score de patrimoine (1er enfant, +1 ecart-type de score) :\n")
print(ame(m_patr, "patrimoine_score") %>% en_points() %>%
        mutate(across(where(is.numeric), ~ round(.x, 3))) %>% as.data.frame(),
      row.names = FALSE)

write_csv(bind_rows(res_lin, res_tr), "Output/controle_patrimoine_surface.csv")

# ============================================================================
#  §3 — LE PATRIMOINE DANS L'ESCALIER DE CONTRÔLES DU STATUT D'OCCUPATION
# ----------------------------------------------------------------------------
#  Reprend l'escalier du script 23 (§3) et ajoute une marche M6 : le
#  patrimoine financier, après le niveau de vie. Si l'ecart accedant vs
#  locataire tenait a un coussin d'epargne plutot qu'au logement lui-meme, il
#  devrait s'effondrer ici comme il ne l'a pas fait avec le seul revenu.
# ============================================================================
cat("\n\n########## §3 — ESCALIER DE CONTROLES, MARCHE PATRIMOINE ##########\n")

ESCALIER_P <- list(
  "M3 : + niveau de vie"                 = naiss01 ~ statut3 + age_c + I(age_c^2) +
    nb_enfants + taille_avant + nv_10k + factor(annee),
  "M3b : + patrimoine (sans niveau de vie)" = naiss01 ~ statut3 + age_c + I(age_c^2) +
    nb_enfants + taille_avant + patrimoine_score + factor(annee),
  "M6 : + niveau de vie ET patrimoine"   = naiss01 ~ statut3 + age_c + I(age_c^2) +
    nb_enfants + taille_avant + nv_10k + patrimoine_score + factor(annee),
  "M7 : + tout (CSP, geo, logement, patrimoine)" = naiss01 ~ statut3 + age_c + I(age_c^2) +
    nb_enfants + taille_avant + nv_10k + csp + urbain + zeat +
    surface_10 + cout_m2_reel + patrimoine_score + factor(annee))

escalier_sur <- function(d, lib) {
  d <- droplevels(d)
  imap_dfr(ESCALIER_P, function(f, nom) {
    m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
    ame(m, "statut3") %>% en_points() %>%
      transmute(echantillon = lib, modele = nom, contraste = contrast,
                ame_pts = estimate, conf.low, conf.high, p.value)
  })
}
res_escalier_p <- bind_rows(
  escalier_sur(df_p, "Ensemble"),
  escalier_sur(filter(df_p, rang == "1er enfant"), "1er enfant"),
  escalier_sur(filter(df_p, rang == "Rang 2+"), "Rang 2 et plus"))
cat("\nEcart de probabilite de naissance vs LOCATAIRE, avec le patrimoine (points) :\n")
print(as.data.frame(res_escalier_p %>% mutate(across(where(is.numeric), ~ round(.x, 3)))),
      row.names = FALSE)
write_csv(res_escalier_p, "Output/controle_patrimoine_statut.csv")

cat("\n\n=== 24 termine. ===\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L16 · Indice de prix DVF+ par ZEAT
#  Script d'origine : R/26_dvf_zeat.R
#  Période SRCV : sans objet
#  Rôle : Signal de marché relu par L17, L24 et L25. ⚠️ Ne garde que les ventes à un seul lot :
#         écarte presque toutes les maisons et les appartements vendus avec cave ou parking (à reprendre).
#  Écrit dans Output/ : dvf_zeat_annee_pieces.csv, dvf_zeat_annee.csv, dvf_gradient_taille_zeat.csv
# ════════════════════════════════════════════════════════════════════════════
section("L16", "Indice de prix DVF+ par ZEAT", {
# ============================================================================
#  SRCV — 26. INDICE DE PRIX DVF+ PAR ZEAT, ANNÉE, TYPE ET NOMBRE DE PIÈCES
# ----------------------------------------------------------------------------
#  Construit un indice de prix au m² à partir des transactions réelles DVF+
#  (Cerema), agrégé à la maille ZEAT — la plus fine que SRCV permette sur les
#  8 vagues — pour servir de signal de MARCHÉ, indépendant du logement que
#  chaque ménage SRCV occupe réellement (contrairement à cout_m2, déclaratif
#  et donc en partie endogène au choix du ménage). Sert de CONTRÔLE DE
#  ROBUSTESSE, pas de variable centrale : DVF+ ne couvre que 2014-2025 (6 des
#  8 vagues), et ne porte que sur le marché de l'ACHAT (pas les loyers).
#
#  SOURCE : livraison DVF+ complète, 97 fichiers départementaux, pipe-délimité,
#  `Immobilier/données Immo fécondité/1_DONNEES_LIVRAISON/dvf_plus_dNN.csv`.
#  Format validé sur Paris (75) et la Lozère (48) : en-têtes identiques sur
#  les 97 fichiers, cohérence parfaite des champs nbaptXpp/nbmaiXpp (leur
#  somme vaut toujours 1 sur les mutations d'un seul bien), niveaux de prix
#  conformes à l'historique connu du marché parisien (pic 2020 à ~10 900 €/m²).
#
#  MÉTHODE :
#   1. Champ : mutations d'UN SEUL logement, codtypbien 111 (UNE MAISON) ou
#      121 (UN APPARTEMENT), sur une seule commune (nbcomm=1) -- exclut les
#      ventes de plusieurs logements, terrains, locaux d'activité, où le prix
#      ne s'attribue pas proprement à une surface/un nombre de pièces.
#      ⚠️ Corrigé le 10/12/2026 : le filtre nblot == 1 retiré. Une maison
#      seule n'a en général aucun lot (nblot = 0) et un appartement vendu
#      avec sa cave ou son parking en a deux ou plus : le filtre écartait
#      4,9 M ventes de maisons sur 5,1 et 2,9 M d'appartements sur 3,8. Le
#      type 111/121 suffit à garantir un seul logement (comme R/71).
#   2. Pièces et surface lues dans nbapt1pp..5pp/sapt1pp..5pp (appartements)
#      ou nbmai1pp..5pp/smai1pp..5pp (maisons) -- la catégorie à 1 dans
#      nbXXXpp donne le nombre de pièces, sXXXpp la surface correspondante.
#   3. Agrégation à (ZEAT, année, type de bien, tranche de pièces) : médiane
#      du prix au m², nombre de transactions.
#   4. Département -> ZEAT via la même table que SRCV (ancienne région ->
#      ZEAT, 00_utils.R), en passant par une table statique département ->
#      ancienne région (nomenclature stable, antérieure à la réforme
#      régionale de 2016 -- la même contrainte qui explique pourquoi SRCV
#      n'expose que la ZEAT).
#
#  ⚠️ LIMITES ASSUMÉES :
#   - Couvre 2014-2025 seulement (pas 2006/2010) : inutilisable pour la
#     décomposition 2010-2025 du script 23 telle quelle.
#   - Prix d'ACHAT, pas de loyer : pertinent pour le canal accession, proxy
#     imparfait pour les locataires (marchés corrélés localement, pas
#     identiques).
#   - Granularité écrasée à la ZEAT (9 zones) pour être joignable à SRCV,
#     alors que DVF+ descend à la parcelle -- l'essentiel de la richesse
#     géographique de la donnée n'est pas exploité ici.
#
#  À LANCER DEPUIS LA RACINE DU PROJET (long : ~97 fichiers, 8,3 Go) :
#     source("R/26_dvf_zeat.R")
#
#  Sortie : Output/dvf_zeat_annee.csv
# ============================================================================

library(readr)
if (!dir.exists("Output")) dir.create("Output")


# ── Table statique : département -> ancienne région (pré-2016) ─────────────
#  Nomenclature stable, INSEE. Réutilise REGION_VERS_ZEAT (00_utils.R) pour
#  le dernier pas ancienne région -> ZEAT, exactement la table qui répare
#  ZEAT en 2006 dans le pipeline SRCV.
DEPT_VERS_REGION <- c(
  "01"="82","02"="22","03"="83","04"="93","05"="93","06"="93","07"="82",
  "08"="21","09"="73","10"="21","11"="91","12"="73","13"="93","14"="25",
  "15"="83","16"="54","17"="54","18"="24","19"="74","2A"="94","2B"="94",
  "21"="26","22"="53","23"="74","24"="72","25"="43","26"="82","27"="23",
  "28"="24","29"="53","30"="91","31"="73","32"="73","33"="72","34"="91",
  "35"="53","36"="24","37"="24","38"="82","39"="43","40"="72","41"="24",
  "42"="82","43"="83","44"="52","45"="24","46"="73","47"="72","48"="91",
  "49"="52","50"="25","51"="21","52"="21","53"="52","54"="41","55"="41",
  "56"="53","57"="41","58"="26","59"="31","60"="22","61"="25","62"="31",
  "63"="83","64"="72","65"="73","66"="91","67"="42","68"="42","69"="82",
  "70"="43","71"="26","72"="52","73"="82","74"="82","75"="11","76"="23",
  "77"="11","78"="11","79"="54","80"="22","81"="73","82"="73","83"="93",
  "84"="93","85"="52","86"="54","87"="74","88"="41","89"="26","90"="43",
  "91"="11","92"="11","93"="11","94"="11","95"="11",
  "971"="0","972"="0","973"="0","974"="0","976"="0")

dept_vers_zeat <- function(dept) {
  dept <- toupper(trimws(dept))
  reg <- unname(DEPT_VERS_REGION[dept])
  unname(REGION_VERS_ZEAT[reg])
}

# ── Traitement d'un département ─────────────────────────────────────────────
COLS_DVF <- cols_only(
  anneemut = col_integer(), coddep = col_character(),
  valeurfonc = col_double(), nblot = col_double(), nbcomm = col_double(),
  nbapt1pp = col_double(), nbapt2pp = col_double(), nbapt3pp = col_double(),
  nbapt4pp = col_double(), nbapt5pp = col_double(),
  sapt1pp = col_double(), sapt2pp = col_double(), sapt3pp = col_double(),
  sapt4pp = col_double(), sapt5pp = col_double(),
  nbmai1pp = col_double(), nbmai2pp = col_double(), nbmai3pp = col_double(),
  nbmai4pp = col_double(), nbmai5pp = col_double(),
  smai1pp = col_double(), smai2pp = col_double(), smai3pp = col_double(),
  smai4pp = col_double(), smai5pp = col_double(),
  codtypbien = col_character())

traiter_dept <- function(fichier) {
  d <- read_delim(fichier, delim = "|", col_types = COLS_DVF,
                  locale = locale(decimal_mark = "."), progress = FALSE)

  appart <- d %>% filter(codtypbien == "121", nbcomm == 1) %>%
    mutate(
      pieces = case_when(nbapt1pp == 1 ~ 1L, nbapt2pp == 1 ~ 2L,
                         nbapt3pp == 1 ~ 3L, nbapt4pp == 1 ~ 4L,
                         nbapt5pp == 1 ~ 5L, TRUE ~ NA_integer_),
      surface = case_when(pieces == 1 ~ sapt1pp, pieces == 2 ~ sapt2pp,
                          pieces == 3 ~ sapt3pp, pieces == 4 ~ sapt4pp,
                          pieces == 5 ~ sapt5pp, TRUE ~ NA_real_),
      type_bien = "Appartement")

  maison <- d %>% filter(codtypbien == "111", nbcomm == 1) %>%
    mutate(
      pieces = case_when(nbmai1pp == 1 ~ 1L, nbmai2pp == 1 ~ 2L,
                         nbmai3pp == 1 ~ 3L, nbmai4pp == 1 ~ 4L,
                         nbmai5pp == 1 ~ 5L, TRUE ~ NA_integer_),
      surface = case_when(pieces == 1 ~ smai1pp, pieces == 2 ~ smai2pp,
                          pieces == 3 ~ smai3pp, pieces == 4 ~ smai4pp,
                          pieces == 5 ~ smai5pp, TRUE ~ NA_real_),
      type_bien = "Maison")

  bind_rows(appart, maison) %>%
    filter(!is.na(pieces), !is.na(surface), surface >= 9, surface <= 300,
          !is.na(valeurfonc), valeurfonc > 1000, anneemut >= 2014) %>%
    transmute(coddep = coddep, zeat = dept_vers_zeat(coddep),
             annee = as.character(anneemut), type_bien, pieces,
             prix_m2 = valeurfonc / surface)
}

fichiers <- list.files(DIR_DVF, pattern = "^dvf_plus_d.*\\.csv$", full.names = TRUE)
cat("Fichiers departementaux DVF+ trouves :", length(fichiers), "\n")

t0 <- Sys.time()
transactions <- map_dfr(fichiers, function(f) {
  res <- tryCatch(traiter_dept(f), error = function(e) {
    message("  echec sur ", basename(f), " : ", conditionMessage(e)); NULL
  })
  cat(".")
  res
})
cat("\nTemps de traitement :", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
cat("Transactions exploitables (maison + appartement, mutation simple) :", nrow(transactions), "\n")

cat("\nRepartition par ZEAT (verification du passage departement -> ZEAT) :\n")
print(table(transactions$zeat, useNA = "ifany"))

# ── Agrégation ZEAT x annee x type x pieces ─────────────────────────────────
dvf_zeat <- transactions %>%
  filter(!is.na(zeat)) %>%
  group_by(zeat, annee, type_bien, pieces) %>%
  summarise(n = n(), prix_m2_median = median(prix_m2), .groups = "drop")

cat("\nAperçu (Region parisienne, appartements) :\n")
print(as.data.frame(dvf_zeat %>%
  filter(zeat == "1", type_bien == "Appartement") %>%
  arrange(pieces, annee) %>%
  mutate(prix_m2_median = round(prix_m2_median))), row.names = FALSE)

# ── Indice complémentaire : ZEAT x annee x type, tous nombres de pièces ─────
#  Utile pour un contrôle contextuel simple (sans distinguer par pièces).
dvf_zeat_global <- transactions %>%
  filter(!is.na(zeat)) %>%
  group_by(zeat, annee, type_bien) %>%
  summarise(n = n(), prix_m2_median = median(prix_m2), .groups = "drop")

# ── Indice "grand vs petit logement" : ratio 4-5 pieces / 1-2 pieces ───────
gradient_taille <- transactions %>%
  filter(!is.na(zeat), pieces != 3) %>%
  mutate(grp = if_else(pieces <= 2, "1-2p", "4-5p")) %>%
  group_by(zeat, annee, grp) %>%
  summarise(prix_m2_median = median(prix_m2), n = n(), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = grp, values_from = c(prix_m2_median, n)) %>%
  mutate(ratio_grand_petit = `prix_m2_median_4-5p` / `prix_m2_median_1-2p`)

cat("\nGradient taille (ratio prix/m2 4-5p / 1-2p), 2025, par ZEAT :\n")
print(as.data.frame(gradient_taille %>% filter(annee == "2025") %>%
  select(zeat, ratio_grand_petit) %>%
  mutate(ratio_grand_petit = round(ratio_grand_petit, 2))), row.names = FALSE)

write_csv(dvf_zeat, "Output/dvf_zeat_annee_pieces.csv")
write_csv(dvf_zeat_global, "Output/dvf_zeat_annee.csv")
write_csv(gradient_taille, "Output/dvf_gradient_taille_zeat.csv")

cat("\n\n=== 26 termine. ===\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L17 · Robustesse : maison ou appartement, indice DVF+
#  Script d'origine : R/27_robustesse_typlog_dvf.R
#  Période SRCV : selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)
#  Rôle : Robustesse du modèle (type de logement, prix de marché).
#  Écrit dans Output/ : robustesse_dvf.csv
# ════════════════════════════════════════════════════════════════════════════
section("L17", "Robustesse : maison ou appartement, indice DVF+", periode = "SRCV", {
# ============================================================================
#  SRCV — 27. ROBUSTESSE : TYPE DE LOGEMENT (MAISON/APPARTEMENT) ET INDICE DVF+
# ----------------------------------------------------------------------------
#  Reprend les spécifications DÉJÀ PUBLIÉES du script 23 (tableaux
#  « effet_surface », « seuil » et « escalier » de l'étude) et vérifie qu'elles
#  tiennent quand on ajoute :
#   (a) le type de logement (maison vs appartement, `maison_appart`) ;
#   (b) l'indice de prix DVF+ par ZEAT x année (script 26), un signal de
#       marché indépendant du choix du ménage.
#  Chaque comparaison est faite sur le MÊME échantillon (avec/sans le nouveau
#  contrôle), pour que l'écart ne soit imputable qu'au contrôle ajouté.
#
#  À LANCER DEPUIS LA RACINE DU PROJET, APRÈS 26 :
#     source("R/27_robustesse_typlog_dvf.R")
#
#  Sorties : Output/robustesse_typlog.csv, Output/robustesse_dvf.csv
# ============================================================================

library(survey); library(broom); library(marginaleffects)
activer_cache_prepa()

IPC <- charger_ipc()
if (!dir.exists("Output")) dir.create("Output")

SEUILS <- c(-Inf, 50, 70, 90, 120, Inf)
LIB_SEUILS <- c("Moins de 50 m2", "50 a 69 m2", "70 a 89 m2 (ref.)",
                "90 a 119 m2", "120 m2 et plus")

DONNEES_FEC <- millesimes_prepares(restreindre = TRUE)
df <- bind_rows(imap(DONNEES_FEC, ~ .x %>% select(any_of(c(VARS_INTERET, "datent"))))) %>%
  mutate(annee_num = as.integer(annee),
         naiss01 = as.integer(naissance == "Oui"),
         cout_m2_reel = deflater(cout_m2, annee_num, IPC, base = 2025),
         niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
         surface_10 = surface / 10, nv_10k = niveau_vie_reel / 10000,
         anciennete = annee_num - datent,
         rang = factor(if_else(nb_enf_avant == 0, "1er enfant", "Rang 2+"),
                       levels = c("1er enfant", "Rang 2+")),
         across(where(is.factor), ~ factor(as.character(.))),
         statut3 = factor(statut3, levels = c("Locataire", "Proprietaire_accedant",
                                              "Proprietaire_non_accedant")),
         rang = factor(rang, levels = c("1er enfant", "Rang 2+")),
         maison_appart = factor(maison_appart, levels = c("Maison", "Appartement"))) %>%
  filter(!is.na(surface), !is.na(cout_m2_reel), is.finite(cout_m2_reel),
         !is.na(statut3), !is.na(age_femme), !is.na(niveau_vie_reel),
         !is.na(poids), poids > 0) %>%
  mutate(surf_tr = relevel(factor(cut(surface, SEUILS, labels = LIB_SEUILS,
                                      right = FALSE), levels = LIB_SEUILS),
                           ref = "70 a 89 m2 (ref.)"))

des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
ame <- function(m, vars, ...) as_tibble(avg_slopes(m, variables = vars,
                                                   wts = m$prior.weights, ...))
en_points <- function(x) x %>% mutate(across(any_of(c("estimate", "std.error",
                                                      "conf.low", "conf.high")),
                                             ~ 100 * .x))
elaguer <- function(f, d) {
  vars <- setdiff(all.vars(f), all.vars(f[[2]]))
  mono <- vars[vapply(vars, function(v) v %in% names(d) &&
                        is.factor(d[[v]]) && nlevels(droplevels(d[[v]])) < 2, logical(1))]
  if (length(mono)) f <- update(f, paste(". ~ . -", paste(mono, collapse = " - ")))
  f
}
ANCIENNETE_MIN <- 3

cat("Champ :", nrow(df), "menages, dont", sum(is.na(df$maison_appart)),
    "sans type de logement renseigne\n")

df_t <- df %>% filter(!is.na(maison_appart)) %>% droplevels()
cat("Champ retenu pour la comparaison (type de logement renseigne) :",
    nrow(df_t), "menages (", round(100*nrow(df_t)/nrow(df), 1), "% du total)\n")

# ============================================================================
#  §1 — TABLEAU 5 (surface_10, association vs logement predetermine)
# ============================================================================
cat("\n\n########## §1 — SURFACE : AVEC/SANS TYPE DE LOGEMENT ##########\n")

#  MÊMES formules que le script 23 : F_BASE (poolée) pour l'ensemble, F_RANG1
#  (sans parité ni taille, constantes ou quasi chez les couples sans enfant)
#  pour le premier enfant. Une version antérieure appliquait la formule poolée
#  au premier enfant, d'où un 0,74 « de référence » là où le tableau publié
#  dit 0,73 : la référence doit être exactement le chiffre publié.
F_BASE  <- naiss01 ~ surface_10 + cout_m2_reel + nv_10k + statut3 +
  age_c + I(age_c^2) + demenage + csp + urbain + zeat + factor(annee) +
  nb_enfants + taille_avant
F_RANG1 <- update(F_BASE, . ~ . - nb_enfants - taille_avant)
F_AVEC_TYPE  <- update(F_BASE,  . ~ . + maison_appart)
F_RANG1_TYPE <- update(F_RANG1, . ~ . + maison_appart)

estimer <- function(d, f, lib) {
  d <- droplevels(d)
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
  ame(m, "surface_10") %>% en_points() %>%
    transmute(specification = lib, n = nrow(d), naissances = sum(d$naiss01),
              ame_pts = estimate, se = std.error, conf.low, conf.high, p.value)
}

res1 <- bind_rows(
  estimer(df_t, F_BASE, "Ensemble, SANS type de logement (reference PDF)"),
  estimer(df_t, F_AVEC_TYPE, "Ensemble, AVEC type de logement"),
  estimer(filter(df_t, rang == "1er enfant"), F_RANG1,
          "1er enfant, SANS type de logement (reference PDF)"),
  estimer(filter(df_t, rang == "1er enfant"), F_RANG1_TYPE,
          "1er enfant, AVEC type de logement"),
  estimer(filter(df_t, rang == "1er enfant", anciennete >= ANCIENNETE_MIN), F_RANG1,
          "1er enfant, installes>=3ans, SANS type (reference PDF)"),
  estimer(filter(df_t, rang == "1er enfant", anciennete >= ANCIENNETE_MIN), F_RANG1_TYPE,
          "1er enfant, installes>=3ans, AVEC type"))
cat("\nEffet de la surface, +10 m2 :\n")
print(as.data.frame(res1 %>% mutate(across(where(is.numeric), ~ round(.x, 4)))), row.names = FALSE)

# Effet propre du type de logement
m_type <- svyglm(elaguer(F_RANG1_TYPE, filter(df_t, rang == "1er enfant")),
                 design = des(filter(df_t, rang == "1er enfant")),
                 family = quasibinomial(link = "probit"))
cat("\nEffet propre 'Appartement vs Maison' (1er enfant, a surface egale) :\n")
print(ame(m_type, "maison_appart") %>% en_points() %>%
        mutate(across(where(is.numeric), ~ round(.x, 3))) %>% as.data.frame(), row.names = FALSE)

# ============================================================================
#  §2 — TABLEAU 12 (surface en tranches, seuil a 50 m2)
# ============================================================================
cat("\n\n########## §2 — SEUIL A 50 M2 : AVEC/SANS TYPE DE LOGEMENT ##########\n")

F_TR      <- update(F_RANG1, . ~ . - surface_10 + surf_tr)   # 1er enfant : F_TR_1 du script 23
F_TR_TYPE <- update(F_TR, . ~ . + maison_appart)

estimer_tr <- function(d, f, lib) {
  d <- droplevels(d)
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
  ame(m, "surf_tr") %>% en_points() %>%
    transmute(specification = lib, n = nrow(d), contraste = contrast,
              ame_pts = estimate, conf.low, conf.high, p.value)
}
res2 <- bind_rows(
  estimer_tr(filter(df_t, rang == "1er enfant"), F_TR,
             "1er enfant, SANS type (reference PDF)"),
  estimer_tr(filter(df_t, rang == "1er enfant"), F_TR_TYPE,
             "1er enfant, AVEC type"))
cat("\nEcart de probabilite par tranche de surface :\n")
print(as.data.frame(res2 %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

# ============================================================================
#  §3 — TABLEAU 6 (escalier de controles du statut d'occupation)
# ============================================================================
cat("\n\n########## §3 — ESCALIER DU STATUT : AVEC/SANS TYPE DE LOGEMENT ##########\n")

F_M5 <- naiss01 ~ statut3 + age_c + I(age_c^2) + nb_enfants + taille_avant +
  nv_10k + csp + urbain + zeat + surface_10 + cout_m2_reel + factor(annee)
F_M5_TYPE <- update(F_M5, . ~ . + maison_appart)

escalier <- function(d, f, lib) {
  d <- droplevels(d)
  m <- svyglm(elaguer(f, d), design = des(d), family = quasibinomial(link = "probit"))
  ame(m, "statut3") %>% en_points() %>%
    transmute(specification = lib, contraste = contrast, ame_pts = estimate,
              conf.low, conf.high, p.value)
}
res3 <- bind_rows(
  escalier(df_t, F_M5, "Ensemble, SANS type (reference PDF, M5)"),
  escalier(df_t, F_M5_TYPE, "Ensemble, AVEC type"),
  escalier(filter(df_t, rang == "1er enfant"), F_M5,
           "1er enfant, SANS type (reference PDF, M5)"),
  escalier(filter(df_t, rang == "1er enfant"), F_M5_TYPE,
           "1er enfant, AVEC type"))
cat("\nEcart vs Locataire :\n")
print(as.data.frame(res3 %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

ecrire(bind_rows(res1 %>% mutate(bloc = "Table5_surface"),
                    res2 %>% rename(ame_pts_ = ame_pts) %>% mutate(bloc = "Table12_seuil") %>%
                      rename(ame_pts = ame_pts_),
                    res3 %>% mutate(bloc = "Table6_escalier")),
          "Output/robustesse_typlog.csv")

# ============================================================================
#  §4 — CONTRÔLE DVF+ : L'EFFET DE SURFACE TIENT-IL AVEC LE SIGNAL DE MARCHÉ ?
# ----------------------------------------------------------------------------
#  DVF+ ne couvre que 2014-2025 : comparaison sur ce sous-champ uniquement,
#  avec sa PROPRE reference (pas celle du PDF, qui pool les 8 vagues).
# ============================================================================
cat("\n\n########## §4 — CONTROLE DVF+ (2014-2025 uniquement) ##########\n")

if (file.exists("Output/dvf_zeat_annee.csv")) {
  # Indice apparié par TYPE DE BIEN : le prix médian au m2 d'une maison et d'un
  # appartement n'ont rien à voir (Région parisienne 2014 : 3 158 contre
  # 6 111 EUR) ; un indice mélangé serait dominé par la part d'appartements de
  # la ZEAT. `maison_appart` (socle) permet désormais l'appariement.
  dvf <- read_csv("Output/dvf_zeat_annee.csv", show_col_types = FALSE) %>%
    transmute(zeat = as.character(zeat), annee = as.character(annee),
              maison_appart = type_bien, dvf_prix_m2 = prix_m2_median)

  df_dvf <- df_t %>% filter(annee_num >= 2014) %>%
    mutate(zeat_code = recode(as.character(zeat),
      "Region parisienne"="1","Bassin parisien"="2","Nord"="3","Est"="4",
      "Ouest"="5","Sud-Ouest"="7","Centre-Est"="8","Mediterranee"="9",
      "DOM"="0", .default = NA_character_),
      maison_appart = as.character(maison_appart)) %>%
    left_join(dvf, by = c("zeat_code" = "zeat", "annee" = "annee",
                          "maison_appart" = "maison_appart")) %>%
    mutate(dvf_prix_m2_k = dvf_prix_m2 / 1000,        # par +1 000 EUR/m2
           maison_appart = factor(maison_appart, levels = c("Maison", "Appartement")),
           cellule = paste(zeat_code, annee, maison_appart))

  cat("Taux de jointure DVF+ (2014-2025, par ZEAT x annee x type) :",
      round(100 * mean(!is.na(df_dvf$dvf_prix_m2)), 1), "%\n")

  df_dvf_ok <- df_dvf %>% filter(!is.na(dvf_prix_m2)) %>% droplevels()
  F_DVF_AVEC  <- update(F_BASE,  . ~ . + dvf_prix_m2_k)
  F_DVF_AVEC1 <- update(F_RANG1, . ~ . + dvf_prix_m2_k)

  res4 <- bind_rows(
    estimer(df_dvf_ok, F_BASE,     "2014-2025, SANS indice DVF+"),
    estimer(df_dvf_ok, F_DVF_AVEC, "2014-2025, AVEC indice DVF+ (ZEAT x annee x type)"),
    estimer(filter(df_dvf_ok, rang == "1er enfant"), F_RANG1,
            "1er enfant, 2014-2025, SANS indice DVF+"),
    estimer(filter(df_dvf_ok, rang == "1er enfant"), F_DVF_AVEC1,
            "1er enfant, 2014-2025, AVEC indice DVF+"))
  cat("\nEffet de la surface, +10 m2, sous-champ 2014-2025 :\n")
  print(as.data.frame(res4 %>% mutate(across(where(is.numeric), ~ round(.x, 4)))), row.names = FALSE)

  # ── Effet propre de l'indice : un test FAIBLE PAR CONSTRUCTION ─────────────
  #  L'indice ne varie qu'au niveau ZEAT x annee x type ; une fois les effets
  #  fixes ZEAT et annee retirés, il n'est identifié que sur la déformation
  #  différentielle de quelques dizaines de cellules. Les erreurs-types
  #  regroupées au niveau ménage traitent chaque ménage comme une observation
  #  indépendante de l'indice : elles sont très sous-estimées. On les recalcule
  #  en regroupant à la maille de variation de l'indice (ZEAT x annee x type).
  #  Ce qui reste valide, c'est l'effet de la surface INDIVIDUELLE, inchangé
  #  avec ou sans l'indice (res4) ; le coefficient de l'indice lui-même n'est
  #  pas informatif.
  d1 <- filter(df_dvf_ok, rang == "1er enfant") %>% droplevels()
  cat("\nCellules ZEAT x annee x type sur lesquelles l'indice varie (1er enfant) :",
      n_distinct(d1$cellule), "\n")
  m_dvf_men  <- svyglm(elaguer(F_DVF_AVEC1, d1), design = des(d1),
                       family = quasibinomial(link = "probit"))
  m_dvf_cell <- svyglm(elaguer(F_DVF_AVEC1, d1),
                       design = svydesign(ids = ~cellule, weights = ~poids, data = d1),
                       family = quasibinomial(link = "probit"))
  effet_dvf <- bind_rows(
    ame(m_dvf_men,  "dvf_prix_m2_k") %>% en_points() %>%
      mutate(specification = "Effet propre indice DVF+ (+1 000 EUR/m2), ET regroupees menage"),
    ame(m_dvf_cell, "dvf_prix_m2_k") %>% en_points() %>%
      mutate(specification = "Effet propre indice DVF+ (+1 000 EUR/m2), ET regroupees ZEAT x annee x type")) %>%
    transmute(specification, n = nrow(d1), naissances = sum(d1$naiss01),
              ame_pts = estimate, se = std.error, conf.low, conf.high, p.value)
  cat("\nEffet propre de l'indice DVF+ (1er enfant), selon le niveau de regroupement :\n")
  print(as.data.frame(effet_dvf %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

  ecrire(bind_rows(res4, effet_dvf), "Output/robustesse_dvf.csv")
} else {
  cat("Output/dvf_zeat_annee.csv absent -- lancer 26 d'abord.\n")
}

cat("\n\n=== 27 termine. ===\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L18 · Graphiques des conditions de logement par âge
#  Script d'origine : R/31_graphiques_logement_par_age.R
#  Période SRCV : sans objet
#  Rôle : Article : évolution des surfaces par âge et par taille d'unité urbaine (fig:age, fig:age_densite).
#         Bilan 3.2.
#  Écrit dans Output/ : graph_age_donnees.csv, graph_age_surface.png, graph_age_cout.png, graph_age_effort.png, graph_age_ecarts_2014_2025.csv, graph_age_ecart_surface.png, graph_age_ecart_cout.png, graph_age_ecart_effort.png …
# ════════════════════════════════════════════════════════════════════════════
section("L18", "Graphiques des conditions de logement par âge", {
# ============================================================================
#  SRCV — Graphiques des conditions de logement par classe d'âge (2014-2025)
# ----------------------------------------------------------------------------
#  Trois figures, une par indicateur (surface, coût mensuel, taux d'effort),
#  quatre panneaux par classe d'âge de la personne de référence (20-39 ans).
#  Trait : moyenne pondérée ; bande : moyenne ± 1 écart-type pondéré, soit la
#  dispersion entre ménages (et non l'incertitude sur la moyenne).
#  Locataires et propriétaires accédants ; cellules de moins de 30 ménages
#  masquées, comme dans 09 et 11.
#
#  Mêmes conventions que 09 (déflateur IPC) : coût = charges + mensualité, en
#  euros constants de 2025 ; taux d'effort borné à [0 ; 100] points.
#  Sorties : Output/graph_age_{surface,cout,effort}.png
# ============================================================================

library(ggplot2)

ANNEES <- c("2014", "2018", "2022", "2023", "2024", "2025")
N_MIN  <- 30
IPC    <- charger_ipc()

d <- imap_dfr(VAGUES[ANNEES], function(cfg, annee) {
  charger_menages(annee, cfg) %>%
    mutate(classe = cut(age_pr, breaks = c(19, 24, 29, 34, 39),
                        labels = c("20-24 ans", "25-29 ans", "30-34 ans", "35-39 ans"))) %>%
    filter(!is.na(classe), statut3 %in% c("Locataire", "Proprietaire_accedant"),
           !is.na(cout), cout >= 0)
}) %>%
  mutate(cout_defl = deflater(cout, as.integer(annee), IPC, base = 2025),
         effort    = if_else(!is.na(revenu) & revenu > 0,
                             pmin(pmax(100 * (cout * 12) / revenu, 0), 100), NA_real_)) %>%
  # Même champ que 09, dont svymean(na.rm = TRUE) ne garde que les ménages
  # renseignés sur toutes les variables à la fois.
  filter(!is.na(surface), surface > 0, !is.na(effort))

# Mensualités invraisemblables (> MENSUALITE_MAX) : supprimées en amont par
# charger_menages() (00_utils.R), comme dans tout le projet depuis le 2026-10-01.
# Sur ce champ, quatre accédants de 35-39 ans (13 667 à 91 000 €/mois).

wsd_ <- function(x, w) { ok <- !is.na(x) & !is.na(w); m <- weighted.mean(x[ok], w[ok])
  sqrt(sum(w[ok] * (x[ok] - m)^2) / sum(w[ok])) }

stats <- d %>%
  group_by(annee, classe, statut3) %>%
  summarise(n = n(),
            across(c(surface, cout_defl, effort),
                   list(moy = ~ weighted.mean(.x, poids, na.rm = TRUE),
                        et  = ~ wsd_(.x, poids))),
            .groups = "drop") %>%
  filter(n >= N_MIN) %>%
  mutate(an = as.integer(annee),
         statut = factor(statut3, c("Locataire", "Proprietaire_accedant"),
                         c("Locataires", "Propriétaires accédants")))

# Contrôle : les moyennes doivent être celles de 09 (Output/logement_par_classe_age_ipc.csv)
ref <- read_csv("Output/logement_par_classe_age_ipc.csv", show_col_types = FALSE) %>%
  mutate(annee = as.character(annee))
ecart <- stats %>% inner_join(ref, by = c("annee", "classe", "statut3")) %>%
  summarise(surface = max(abs(surface_moy - surface)), cout = max(abs(cout_defl_moy - cout_defl)),
            effort = max(abs(effort_moy - effort)))
cat("Écart maximal avec les moyennes de 09 (non nul si des ménages ont été écartés) :\n")
print(as.data.frame(ecart))
cat("\nCellules dont le coût moyen diffère de 09 de plus de 1 € :\n")
print(as.data.frame(stats %>% inner_join(ref, by = c("annee", "classe", "statut3")) %>%
  filter(abs(cout_defl_moy - cout_defl) > 1) %>%
  transmute(annee, classe, statut3, cout_09 = round(cout_defl), cout_ici = round(cout_defl_moy))))
write_csv(stats %>% select(-an, -statut), "Output/graph_age_donnees.csv")

COULEURS <- c("Locataires" = "#1F4E79", "Propriétaires accédants" = "#B9770E")

graphe <- function(var, titre_y, borne = c(-Inf, Inf), format_y = waiver()) {
  s <- stats %>% transmute(an, classe, statut, moy = .data[[paste0(var, "_moy")]],
                           bas = pmax(moy - .data[[paste0(var, "_et")]], borne[1]),
                           haut = pmin(moy + .data[[paste0(var, "_et")]], borne[2]))
  ggplot(s, aes(an, moy, colour = statut, fill = statut)) +
    geom_ribbon(aes(ymin = bas, ymax = haut), alpha = 0.15, colour = NA) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    facet_wrap(~ classe, nrow = 2) +
    scale_colour_manual(values = COULEURS, name = NULL) +
    scale_fill_manual(values = COULEURS, name = NULL) +
    scale_x_continuous(breaks = c(2014, 2018, 2022, 2025)) +
    scale_y_continuous(labels = format_y) +
    labs(x = NULL, y = titre_y,
         caption = paste0("Trait : moyenne pondérée. Bande : moyenne ± 1 écart-type pondéré.\n",
                          "Accédants de 20-24 ans non représentés (moins de 30 ménages par vague).")) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "top", panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold"),
          plot.caption = element_text(colour = "grey35", size = 8.5))
}

milliers <- function(x) format(x, big.mark = " ", decimal.mark = ",", trim = TRUE)
virgule  <- function(x) format(x, decimal.mark = ",", trim = TRUE)

ggsave("Output/graph_age_surface.png", graphe("surface", "Surface du logement (m²)", c(0, Inf), virgule),
       width = 7.5, height = 5.5, dpi = 200, bg = "white")
ggsave("Output/graph_age_cout.png", graphe("cout_defl", "Coût mensuel (€ constants de 2025)", c(0, Inf), milliers),
       width = 7.5, height = 5.5, dpi = 200, bg = "white")
ggsave("Output/graph_age_effort.png", graphe("effort", "Taux d'effort (%)", c(0, 100), virgule),
       width = 7.5, height = 5.5, dpi = 200, bg = "white")
cat("Exporté : Output/graph_age_{surface,cout,effort}.png + graph_age_donnees.csv\n")

# ── Écarts 2014 → 2025 par classe d'âge (version graphique du tableau 2) ─────
#  Barre : écart des moyennes pondérées entre 2014 et 2025. Trait : ± 1
#  écart-type de cet écart. Les vagues 2014 et 2025 appartiennent à deux
#  groupes de panel distincts (00_config.R) : échantillons indépendants, donc
#  écart-type de la différence = racine de la somme des variances des moyennes
#  (erreurs-types calculées comme dans 09, plan pondéré sans grappes).
library(survey)
d2  <- d %>% filter(annee %in% c("2014", "2025")) %>% droplevels()
des <- svydesign(ids = ~1, weights = ~poids, data = d2)
moy <- svyby(~surface + cout_defl + effort, ~annee + classe + statut3, des, svymean, na.rm = TRUE) %>%
  as_tibble() %>%
  left_join(count(d2, annee, classe, statut3), by = c("annee", "classe", "statut3"))

VARS <- c("surface", "cout_defl", "effort")
ecarts <- bind_rows(lapply(VARS, function(v) moy %>%
  transmute(annee, classe, statut3, n, var = v, m = .data[[v]], se = .data[[paste0("se.", v)]]))) %>%
  tidyr::pivot_wider(names_from = annee, values_from = c(m, se, n)) %>%
  mutate(masque = n_2014 < N_MIN | n_2025 < N_MIN,
         ecart = if_else(masque, NA_real_, m_2025 - m_2014),
         se_ecart = if_else(masque, NA_real_, sqrt(se_2014^2 + se_2025^2)),
         statut = factor(statut3, c("Locataire", "Proprietaire_accedant"),
                         c("Locataires", "Propriétaires accédants")))
write_csv(ecarts %>% select(-statut), "Output/graph_age_ecarts_2014_2025.csv")
cat("\nÉcarts 2014 → 2025 (moyenne et écart-type de l'écart) :\n")
print(as.data.frame(ecarts %>% transmute(var, classe, statut3, ecart = round(ecart, 1),
                                         se_ecart = round(se_ecart, 1), n_2014, n_2025)))

graphe_ecart <- function(e, titre_y, chiffres, x = "classe") {
  e <- e %>% mutate(x = .data[[x]]) %>%
    mutate(lab = if_else(is.na(ecart), "n < 30",
                         paste0(if_else(ecart > 0, "+", ""),
                                formatC(ecart, format = "f", digits = chiffres, decimal.mark = ","))),
           y_lab = case_when(is.na(ecart) ~ 0, ecart >= 0 ~ ecart + se_ecart, TRUE ~ ecart - se_ecart),
           vj = if_else(!is.na(ecart) & ecart < 0, 1.6, -0.6))
  pos <- position_dodge(width = 0.5)
  ggplot(e, aes(x, ecart, colour = statut)) +
    geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey30") +
    geom_pointrange(aes(ymin = ecart - se_ecart, ymax = ecart + se_ecart), position = pos,
                    size = 0.45, linewidth = 0.8, na.rm = TRUE) +
    geom_text(aes(y = y_lab, label = lab, vjust = vj, group = statut), position = pos,
              size = 3.3, show.legend = FALSE) +
    scale_colour_manual(values = COULEURS, name = NULL, drop = FALSE) +
    scale_y_continuous(labels = function(x) format(x, decimal.mark = ",", big.mark = " ", trim = TRUE),
                       expand = expansion(mult = 0.15)) +
    labs(x = NULL, y = titre_y,
         caption = paste0("Point : écart des moyennes pondérées entre 2014 et 2025. ",
                          "Trait : ± 1 écart-type de l'écart.")) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "top", panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          plot.caption = element_text(colour = "grey35", size = 8.5))
}

ggsave("Output/graph_age_ecart_surface.png",
       graphe_ecart(filter(ecarts, var == "surface"), "Écart de surface 2014 → 2025 (m²)", 1),
       width = 7, height = 4.3, dpi = 200, bg = "white")
ggsave("Output/graph_age_ecart_cout.png",
       graphe_ecart(filter(ecarts, var == "cout_defl"), "Écart de coût mensuel 2014 → 2025 (€ de 2025)", 0),
       width = 7, height = 4.3, dpi = 200, bg = "white")
ggsave("Output/graph_age_ecart_effort.png",
       graphe_ecart(filter(ecarts, var == "effort"), "Écart de taux d'effort 2014 → 2025 (points)", 1),
       width = 7, height = 4.3, dpi = 200, bg = "white")
cat("Exporté : Output/graph_age_ecart_{surface,cout,effort}.png + graph_age_ecarts_2014_2025.csv\n")

# ── Écart de surface 2014 → 2025 par tranche d'unité urbaine (PR de 20-39 ans) ─
#  Tranche d'unité urbaine de la commune : tuu10 en 2014, TUU2017 en 2025 (même
#  concept, zonage mis à jour entre les deux : quelques communes passent du
#  rural à l'urbain). Cinq tranches si toutes les cellules comptent au moins
#  N_MIN ménages dans chaque vague, deux sinon (200 000 habitants et plus,
#  agglomération parisienne comprise / moins de 200 000 habitants).
dens <- imap_dfr(VAGUES[c("2014", "2025")], function(cfg, annee) {
  raw <- lire_srcv(cfg$men)
  tibble(annee = annee, id = trimws(as.character(raw[[cfg$vars[["id"]]]])),
         densite = recode_densite(raw[[cfg$vars[["tuu"]]]], cfg$tuu_type))
}) %>% distinct(annee, id, .keep_all = TRUE)
d3 <- d2 %>% left_join(dens, by = c("annee", "id")) %>% filter(!is.na(densite))
eff <- count(d3, annee, densite, statut3, .drop = FALSE)
cat("\nEffectifs par tranche d'unité urbaine, statut et vague :\n"); print(as.data.frame(eff))
LIB_DENS <- c("Rural", "Moins de\n20 000 hab.", "20 000 à\n199 999 hab.", "200 000 hab.\nà 2 millions",
              "Agglomération\nde Paris")
if (all(eff$n >= N_MIN)) {
  d3 <- d3 %>% mutate(zone = factor(densite, DENSITE_LIB, LIB_DENS))
} else {
  cat("Au moins une cellule sous", N_MIN, "ménages : regroupement en deux tranches.\n")
  d3 <- d3 %>% mutate(zone = factor(if_else(densite %in% DENSITE_LIB[4:5],
                                            "200 000 hab. et plus\n(dont Paris)", "Moins de\n200 000 hab."),
                                    c("Moins de\n200 000 hab.", "200 000 hab. et plus\n(dont Paris)")))
}
des3 <- svydesign(ids = ~1, weights = ~poids, data = d3)
ecarts_dens <- svyby(~surface, ~annee + zone + statut3, des3, svymean, na.rm = TRUE) %>% as_tibble() %>%
  left_join(count(d3, annee, zone, statut3), by = c("annee", "zone", "statut3")) %>%
  transmute(annee, zone, statut3, n, m = surface, se = se) %>%
  tidyr::pivot_wider(names_from = annee, values_from = c(m, se, n)) %>%
  mutate(masque = n_2014 < N_MIN | n_2025 < N_MIN,
         ecart = if_else(masque, NA_real_, m_2025 - m_2014),
         se_ecart = if_else(masque, NA_real_, sqrt(se_2014^2 + se_2025^2)),
         statut = factor(statut3, c("Locataire", "Proprietaire_accedant"),
                         c("Locataires", "Propriétaires accédants")))
write_csv(ecarts_dens %>% select(-statut), "Output/graph_densite_ecart_surface.csv")
cat("\nÉcart de surface 2014 → 2025 par tranche d'unité urbaine :\n")
print(as.data.frame(ecarts_dens %>% transmute(zone = gsub("\n", " ", zone), statut3,
  m_2014 = round(m_2014, 1), m_2025 = round(m_2025, 1), ecart = round(ecart, 1),
  se_ecart = round(se_ecart, 1), n_2014, n_2025)))
ggsave("Output/graph_densite_ecart_surface.png",
       graphe_ecart(ecarts_dens, "Écart de surface 2014 → 2025 (m²)", 1, x = "zone") +
         labs(caption = paste0("Personne de référence de 20 à 39 ans. Point : écart des moyennes ",
                               "pondérées entre 2014 et 2025. Trait : ± 1 écart-type de l'écart.")),
       width = 7.5, height = 4.5, dpi = 200, bg = "white")
cat("Exporté : Output/graph_densite_ecart_surface.png + .csv\n")

# ── Même écart, par classe d'âge ─────────────────────────────────────────────
#  Croisées avec les classes d'âge, les cinq tranches laissent trop de cellules
#  sous N_MIN (13 locataires de 20-24 ans dans l'agglomération parisienne, 13 à
#  26 accédants de 25-29 ans selon la tranche) : deux groupes, moins de 200 000
#  habitants / 200 000 et plus (agglomération parisienne comprise).
G2 <- c("Moins de\n200 000 hab.", "200 000 hab. et plus\n(dont Paris)")
d4 <- d2 %>% left_join(dens, by = c("annee", "id")) %>% filter(!is.na(densite)) %>%
  mutate(zone = factor(if_else(densite %in% DENSITE_LIB[4:5], G2[2], G2[1]), G2))
des4 <- svydesign(ids = ~1, weights = ~poids, data = d4)
ecarts_age_dens <- svyby(~surface, ~annee + classe + zone + statut3, des4, svymean, na.rm = TRUE) %>%
  as_tibble() %>%
  left_join(count(d4, annee, classe, zone, statut3), by = c("annee", "classe", "zone", "statut3")) %>%
  transmute(annee, classe, zone, statut3, n, m = surface, se = se) %>%
  tidyr::pivot_wider(names_from = annee, values_from = c(m, se, n)) %>%
  tidyr::complete(classe, zone, statut3) %>%
  mutate(masque = is.na(n_2014) | is.na(n_2025) | n_2014 < N_MIN | n_2025 < N_MIN,
         ecart = if_else(masque, NA_real_, m_2025 - m_2014),
         se_ecart = if_else(masque, NA_real_, sqrt(se_2014^2 + se_2025^2)),
         statut = factor(statut3, c("Locataire", "Proprietaire_accedant"),
                         c("Locataires", "Propriétaires accédants")))
write_csv(ecarts_age_dens %>% select(-statut), "Output/graph_age_densite_ecart_surface.csv")
cat("\nÉcart de surface 2014 → 2025 par classe d'âge et taille d'agglomération :\n")
print(as.data.frame(ecarts_age_dens %>% transmute(classe, zone = gsub("\n", " ", zone), statut3,
  ecart = round(ecart, 1), se_ecart = round(se_ecart, 1), n_2014, n_2025)))

lim <- with(ecarts_age_dens, range(c(ecart - se_ecart, ecart + se_ecart, 0), na.rm = TRUE))
lim <- lim + c(-0.12, 0.12) * diff(lim)
LEGENDE <- paste0("Point : écart des moyennes pondérées entre 2014 et 2025. ",
                  "Trait : ± 1 écart-type de l'écart.")
for (cl in levels(ecarts_age_dens$classe)) {
  g <- graphe_ecart(filter(ecarts_age_dens, classe == cl), "Écart de surface 2014 → 2025 (m²)", 1,
                    x = "zone") +
    coord_cartesian(ylim = lim) +
    labs(title = paste("Personne de référence de", cl), caption = LEGENDE) +
    theme(plot.title = element_text(size = 11, face = "bold"))
  ggsave(paste0("Output/graph_age_densite_ecart_surface_", sub(" ans", "", cl), ".png"), g,
         width = 6, height = 4.2, dpi = 200, bg = "white")
}
ggsave("Output/graph_age_densite_ecart_surface.png",
       graphe_ecart(ecarts_age_dens, "Écart de surface 2014 → 2025 (m²)", 1, x = "zone") +
         facet_wrap(~ classe, nrow = 2) +
         labs(caption = LEGENDE) +
         theme(strip.text = element_text(face = "bold")),
       width = 8, height = 6.5, dpi = 200, bg = "white")
cat("Exporté : Output/graph_age_densite_ecart_surface[_classe].png + .csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L19 · Ménages logés dans moins de 60 m²
#  Script d'origine : R/37_fig_sous60_tous_menages.R
#  Période SRCV : sans objet
#  Rôle : Figure de la note de synthèse.
# ════════════════════════════════════════════════════════════════════════════
section("L19", "Ménages logés dans moins de 60 m²", {
# ============================================================================
#  SRCV — 37. Figure de la note de synthèse : part des ménages logés dans
#             moins de 60 m², par statut d'occupation et âge de la PR
# ----------------------------------------------------------------------------
#  Champ : ménages dont la personne de référence a 15 à 49 ans, en couple ou
#  non, avec ou sans enfant ; huit vagues. Moyennes pondérées (DB090 et
#  équivalents) ; point creux si la cellule compte moins de 30 ménages.
#  Surfaces hors [9 ; 400] m² et mensualités > MENSUALITE_MAX écartées par
#  charger_menages(), comme dans tout le projet.
#
#  La figure d'origine (24/09/2026) n'avait pas de script ; celui-ci la
#  reproduit, filtres d'octobre compris.
#  Sorties : Output/fig_sous60_tous_menages.{csv,png}, et une copie du PNG
#            dans pdf/latex_template_2026/ pour la note (note_logement_2026.tex).
# ============================================================================

library(ggplot2)

N_MIN <- 30

d <- imap_dfr(VAGUES, function(cfg, annee) {
  charger_menages(annee, cfg) %>%
    mutate(classe = cut(age_pr, breaks = c(14, 29, 39, 49),
                        labels = c("15-29 ans", "30-39 ans", "40-49 ans"))) %>%
    filter(!is.na(classe), !is.na(statut3), !is.na(surface))
})

stats <- d %>%
  group_by(annee, statut3, classe) %>%
  summarise(n = n(), part_sous60 = 100 * weighted.mean(surface < 60, poids),
            .groups = "drop") %>%
  mutate(an = as.integer(annee),
         statut = factor(statut3, c("Locataire", "Proprietaire_accedant",
                                    "Proprietaire_non_accedant"),
                         c("Locataires", "Propriétaires accédants",
                           "Propriétaires non accédants")),
         petit_n = n < N_MIN)
write_csv(stats %>% select(annee, statut3, classe, n, part_sous60),
          "Output/fig_sous60_tous_menages.csv")
print(as.data.frame(stats %>% filter(statut3 == "Locataire") %>%
  select(annee, classe, n, part_sous60) %>% mutate(part_sous60 = round(part_sous60, 1))),
  row.names = FALSE)

COULEURS <- c("15-29 ans" = "#C0392B", "30-39 ans" = "#243443", "40-49 ans" = "#B9770E")

g <- ggplot(stats, aes(an, part_sous60, colour = classe)) +
  geom_line(linewidth = 0.9) +
  geom_point(data = filter(stats, !petit_n), size = 2) +
  geom_point(data = filter(stats, petit_n), size = 2, shape = 21, fill = "white",
             show.legend = FALSE) +
  facet_wrap(~ statut, nrow = 1) +
  scale_colour_manual(values = COULEURS, name = "Âge de la personne de référence") +
  scale_x_continuous(breaks = c(2006, 2010, 2014, 2018, 2022, 2025)) +
  scale_y_continuous(limits = c(0, NA), breaks = seq(0, 100, 10)) +
  labs(x = NULL, y = "Part (%)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1))

for (f in c("Output/fig_sous60_tous_menages.png",
            "pdf/latex_template_2026/fig_sous60_tous_menages.png"))
  ggsave(f, g, width = 9, height = 3.6, dpi = 200, bg = "white")
cat("Exporte : Output/fig_sous60_tous_menages.{csv,png} et copie pour la note\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L20 · Le logement retarde-t-il les naissances ?
#  Script d'origine : R/35_age_acces_logement.R
#  Période SRCV : 2006, défaut de 00_config.R (8 vagues, base 2010)
#  Rôle : Bilan : âge d'accès au logement et report des naissances.
#  Écrit dans Output/ : age_acces_logement.csv
# ════════════════════════════════════════════════════════════════════════════
section("L20", "Le logement retarde-t-il les naissances ?", periode = 2006, {
# ============================================================================
#  SRCV — 35. Le logement retarde-t-il les naissances ?
# ----------------------------------------------------------------------------
#  Hypothèse : les logements étant plus petits, les couples accèdent plus tard
#  à un logement assez grand pour un enfant, et repoussent les naissances ;
#  l'ICF baisse alors par le calendrier (effet de tempo).
#
#  1. Âge d'accès à un logement familial : part des couples (femme de 20 à 44
#     ans, personne de référence ou conjointe) logés dans au moins 60, 70 ou
#     80 m², par classe d'âge de la femme ; âge auquel la moitié des couples
#     franchit le seuil (logit pondéré en âge et âge au carré, intervalle par
#     rééchantillonnage des ménages).
#  2. Âge de la mère à la naissance : enfants nés l'année d'enquête ou la
#     précédente, reliés à leur mère par RB230 (fichiers individus ; absent en
#     2018). Première naissance : la mère n'a aucun autre enfant dans le
#     ménage (approximation : des aînés partis du foyer feraient compter une
#     naissance de rang 2 comme une première).
#  2022 et 2023 écartées des statistiques pondérées (anomalie de pondération).
#  Sortie : Output/age_acces_logement.csv
# ============================================================================

activer_cache_prepa()
set.seed(2026)

ANS   <- c("2006", "2010", "2014", "2018", "2024", "2025")
SEUILS <- c(60, 70, 80)
res <- list()
ajouter <- function(x, bloc) res[[length(res) + 1]] <<- mutate(x, bloc = bloc, .before = 1)

# ── 1. Âge d'accès à un logement familial ───────────────────────────────────
cpl <- bind_rows(millesimes_prepares(restreindre = TRUE)) %>%
  filter(annee %in% ANS, !is.na(surface), !is.na(age_femme), age_femme >= 20,
         age_femme <= 44, !is.na(poids), poids > 0) %>%
  mutate(age_cl = cut(age_femme, c(19, 24, 27, 30, 33, 36, 39, 44),
                      labels = c("20-24", "25-27", "28-30", "31-33", "34-36", "37-39", "40-44")))

for (s in SEUILS) {
  ajouter(cpl %>% group_by(colonne = annee, cle = as.character(age_cl)) %>%
            summarise(valeur = 100 * weighted.mean(surface >= s, poids), .groups = "drop") %>%
            mutate(indicateur = paste0("Part des couples dans ", s, " m2 ou plus (%)")),
          "1. Part par age")
}

age_median <- function(d, s) {
  m <- suppressWarnings(glm(I(surface >= s) ~ age_femme + I(age_femme^2), data = d,
                            weights = poids / mean(poids), family = quasibinomial()))
  f <- function(a) predict(m, data.frame(age_femme = a), type = "response") - 0.5
  if (f(20) * f(44) > 0) return(NA_real_)
  uniroot(f, c(20, 44))$root
}
for (an in ANS) for (s in SEUILS) {
  d <- filter(cpl, annee == an)
  est <- age_median(d, s)
  boot <- replicate(200, age_median(d[sample(nrow(d), replace = TRUE), ], s))
  ajouter(tibble(cle = paste0(s, " m2 ou plus"), colonne = an,
                 indicateur = c("Age auquel la moitie des couples franchit le seuil",
                                "IC 95 % bas", "IC 95 % haut"),
                 valeur = c(est, quantile(boot, c(0.025, 0.975), na.rm = TRUE))),
          "1. Age median d'acces")
}

# ── 2. Âge de la mère à la naissance ────────────────────────────────────────
naissances <- map_dfr(c("2014", "2022", "2023", "2024", "2025"), function(an) {
  cfg <- VAGUES[[an]]
  m <- lire_srcv(cfg$men)
  men <- tibble(id_men = normaliser_id(m[[cfg$vars[["id"]]]]), poids = num(m[[cfg$vars[["poids"]]]]),
                remb = coalesce(num(m[[cfg$vars[["rembours"]]]]), 0)) %>%
    filter(!is.na(poids), poids > 0, remb <= MENSUALITE_MAX)
  i <- lire_srcv(cfg$ind); names(i) <- toupper(names(i))
  i <- i %>% mutate(id_men = cle_menage_ind(i), rb030 = trimws(as.character(RB030)),
                    anais = num(ANAIS), mere = trimws(as.character(RB230)))
  enfants <- i %>% filter(!is.na(RB230), mere != "")
  fratrie <- enfants %>% count(mere, name = "n_enfants")
  bebes <- enfants %>% filter(anais >= as.integer(an) - 1) %>% count(mere, anais_bebe = anais, name = "n_bebes")
  bebes %>%
    inner_join(i %>% select(mere = rb030, anais_mere = anais, id_men), by = "mere") %>%
    inner_join(fratrie, by = "mere") %>% inner_join(men, by = "id_men") %>%
    transmute(annee = an, age_mere = anais_bebe - anais_mere,
              premier = n_enfants == n_bebes, poids)
}) %>% filter(age_mere >= 15, age_mere <= 49)

stat_age <- function(d) {
  b <- replicate(500, { k <- sample(nrow(d), replace = TRUE); weighted.mean(d$age_mere[k], d$poids[k]) })
  tibble(n = nrow(d), moyenne = weighted.mean(d$age_mere, d$poids),
         ic_bas = quantile(b, 0.025), ic_haut = quantile(b, 0.975))
}
groupes <- naissances %>%
  mutate(periode = case_when(annee == "2014" ~ "2014",
                             annee %in% c("2024", "2025") ~ "2024-2025",
                             TRUE ~ NA_character_)) %>% filter(!is.na(periode))
for (rang in c("Toutes les naissances", "Premieres naissances")) {
  g <- if (rang == "Premieres naissances") filter(groupes, premier) else groupes
  ajouter(g %>% group_by(colonne = periode) %>% group_modify(~ stat_age(.x)) %>% ungroup() %>%
            pivot_longer(-colonne, names_to = "indicateur", values_to = "valeur") %>%
            mutate(cle = rang), "2. Age de la mere a la naissance (ans)")
}
# Contrôle non pondéré, vague par vague (y compris 2022-2023)
ajouter(naissances %>% group_by(colonne = annee) %>%
          summarise(toutes = mean(age_mere), premieres = mean(age_mere[premier]),
                    n_premieres = sum(premier), .groups = "drop") %>%
          pivot_longer(-colonne, names_to = "indicateur", values_to = "valeur") %>%
          mutate(cle = "Non pondere"), "2. Controle par vague")

sortie <- bind_rows(res) %>% mutate(valeur = round(valeur, 2)) %>%
  select(bloc, cle, indicateur, colonne, valeur)
write_csv(sortie, "Output/age_acces_logement.csv")
cat("Exporte : Output/age_acces_logement.csv\n")
})

# ════════════════════════════════════════════════════════════════════════════
#  L21 · Recensement : extraction des couples féconds
#  Script d'origine : R/48_recensement_extraction.R
#  Période SRCV : sans objet
#  Rôle : Caches Data/recensement/_extrait/couples_RP2014|2019|2023.rds, utilisés aussi par les
#         fichiers 2 (offre d'accueil) et 3 (vie en couple, décomposition).
# ════════════════════════════════════════════════════════════════════════════
section("L21", "Recensement : extraction des couples féconds", {
# ============================================================================
#  SRCV — 48. Recensement 2014, 2019 et 2023 : extraction des couples féconds
# ----------------------------------------------------------------------------
#  Fichiers détail Insee « individus localisés au canton-ou-ville » (INDCVI) :
#  RP 2014 (collectes 2012 à 2016), RP 2019 (2016 à 2020) et RP 2023 (2020 et 2022 à 2025 :
#  pas de collecte en 2021 en métropole, crise sanitaire), environ
#  18 à 20 millions de lignes chacun. On en tire, pour chaque ménage ordinaire dont
#  la famille principale est un couple où la femme a de 15 à 49 ans :
#   - la naissance : un enfant de la famille âgé de moins d'un an (AGEREV = 0),
#     né dans les douze mois précédant la collecte ;
#   - le logement : pièces (NBPI), surface en tranches (SURF), statut (STOCD),
#     type (TYPL), ancienneté d'emménagement (ANEMR), logement de la femme au
#     1er janvier de l'année précédente (IRAN) ;
#   - la composition du ménage AVANT la naissance (un nouveau-né retiré), pour
#     la norme de peuplement (R/00_norme_peuplement.R) ;
#   - la population de la commune, calculée sur le recensement lui-même : les
#     communes découpées en IRIS sont identifiées ; les autres (moins de 5 000
#     habitants environ) forment une classe à part.
#  Couples de même sexe écartés (la femme du couple n'est pas définie).
#  Sorties (dans Data/, non versionné) :
#    Data/recensement/_extrait/couples_RP2014.rds, couples_RP2019.rds, couples_RP2023.rds
# ============================================================================

suppressPackageStartupMessages(library(data.table))

FICHIERS <- c("2014" = "FD_INDCVI_2014.txt", "2019" = "FD_INDCVI_2019.csv", "2023" = "FD_INDCVI_2023.csv")
CS       <- c("2014" = "CS1", "2019" = "CS1", "2023" = "GS")   # catégorie sociale : 8 postes en 2014-2019, 6 en 2023
DIPLV    <- c("2014" = "DIPL_15", "2019" = "DIPL", "2023" = "DIPL")
COLS <- c("CANTVILLE", "NUMMI", "AGEREV", "SEXE", "LPRF", "NUMF", "TYPFC", "CATL", "NBPI",
          "SURF", "STOCD", "TYPL", "ANEMR", "IRAN", "IPONDI", "TACT", "DEPT",
          "METRODOM", "IRIS", "STAT_CONJ", "HLML", "INPER")
DIR_EXTRAIT <- file.path(DIR_RP, "_extrait")
dir.create(DIR_EXTRAIT, showWarnings = FALSE)

# Diplôme en 5 postes : codes 01-19 en 2019, 101-111 en 2023 (pas de recouvrement) ;
# non disponible en 2014 (DIPL_15 n'a que 4 postes).
diplome5 <- function(x) {
  x <- suppressWarnings(as.integer(x))
  factor(case_when(x %in% c(1:3, 11, 12, 101:103) ~ "Infra CAP", x %in% c(13, 104) ~ "CAP-BEP",
                   x %in% c(14, 15, 105, 106) ~ "Bac", x %in% c(16, 108) ~ "Bac+2",
                   x %in% c(17:19, 109:111) ~ "Bac+3 et plus"),
         levels = c("Bac", "Infra CAP", "CAP-BEP", "Bac+2", "Bac+3 et plus"))
}
# Diplôme en 4 postes, commun aux trois millésimes (DIPL_15 de 2014 : A à D)
diplome4 <- function(x) {
  x <- trimws(as.character(x)); n <- suppressWarnings(as.integer(x))
  factor(case_when(x == "A" | n %in% c(1:3, 11, 12, 101:103) ~ "Infra CAP",
                   x == "B" | n %in% c(13, 104) ~ "CAP-BEP",
                   x == "C" | n %in% c(14, 15, 105, 106) ~ "Bac",
                   x == "D" | n %in% c(16:19, 108:111) ~ "Superieur"),
         levels = c("Bac", "Infra CAP", "CAP-BEP", "Superieur"))
}

extraire <- function(an) {
  t0 <- Sys.time()
  x <- fread(file.path(DIR_RP, FICHIERS[[an]]), sep = ";", select = c(COLS, CS[[an]], DIPLV[[an]]),
             colClasses = "character", showProgress = FALSE)
  setnames(x, c(CS[[an]], DIPLV[[an]]), c("cs", "DIPL"))
  x[, IPONDI := as.numeric(IPONDI)]
  cat(an, ":", nrow(x), "individus lus en", round(difftime(Sys.time(), t0, units = "secs")), "s\n")

  # Population des communes découpées en IRIS (Paris, Lyon, Marseille : villes entières)
  x[, commune := fifelse(substr(IRIS, 1, 1) == "Z", NA_character_, substr(IRIS, 1, 5))]
  x[startsWith(commune, "751"), commune := "75056"]
  x[startsWith(commune, "6938"), commune := "69123"]
  x[startsWith(commune, "132"), commune := "13055"]
  pop <- x[!is.na(commune), .(pop_commune = sum(IPONDI)), by = commune]

  # Ménages ordinaires
  x <- x[CATL == "1"]
  x[, `:=`(hh = paste(CANTVILLE, NUMMI), age = as.integer(AGEREV))]
  couple1 <- x[NUMF == "1" & LPRF %in% c("1", "2") & TYPFC == "2"]
  sexes <- couple1[, .(n_femmes = sum(SEXE == "2"), n_hommes = sum(SEXE == "1")), by = hh]
  hh_ok <- sexes[n_femmes == 1 & n_hommes == 1, hh]
  femmes <- couple1[SEXE == "2" & hh %in% hh_ok & age >= 15 & age <= 49]
  conj <- couple1[SEXE == "1" & hh %in% femmes$hh, .(hh, age_conj = age, tact_conj = TACT)]
  m <- x[hh %in% femmes$hh]

  # Naissance et enfants de la famille principale
  enf <- m[NUMF == "1" & LPRF == "3",
           .(naiss01 = as.integer(any(age == 0)), n_enf = .N, n_age1 = sum(age == 1)), by = hh]

  # Composition hors couple, un nouveau-né retiré
  autres <- m[!(NUMF == "1" & LPRF %in% c("1", "2"))]
  autres[, nn := NUMF == "1" & LPRF == "3" & age == 0]
  autres[, k := cumsum(nn), by = hh]
  autres <- autres[!(nn & k == 1)]
  compo <- autres[, .(jg = sum(age < 7 & SEXE == "1"), jf = sum(age < 7 & SEXE == "2"),
                      ag = sum(age >= 7 & age < 19 & SEXE == "1"),
                      af = sum(age >= 7 & age < 19 & SEXE == "2"),
                      adultes = sum(age >= 19)), by = hh]

  d <- femmes[, .(hh, annee = an, poids = IPONDI, age_femme = age, diplome = diplome5(DIPL),
                  diplome4 = diplome4(DIPL),
                  tact = TACT, cs, stat_conj = STAT_CONJ, iran = IRAN, pieces = as.integer(NBPI),
                  surf = SURF, stocd = STOCD, typl = TYPL, anemr = ANEMR, hlml = HLML,
                  dept = DEPT, metrodom = METRODOM, commune, inper = as.integer(INPER))]
  d <- merge(d, conj, by = "hh", all.x = TRUE)
  d <- merge(d, enf, by = "hh", all.x = TRUE)
  d <- merge(d, compo, by = "hh", all.x = TRUE)
  d <- merge(d, pop, by = "commune", all.x = TRUE)
  d[, `:=`(naiss01 = coalesce(naiss01, 0L), n_enf = coalesce(n_enf, 0L),
           n_age1 = coalesce(n_age1, 0L))]
  d[, nb_enf_avant := n_enf - naiss01]
  d <- as_tibble(d) %>% ajouter_place()

  cat(an, ":", nrow(d), "couples,", sum(d$naiss01), "naissances ;",
      round(difftime(Sys.time(), t0, units = "secs")), "s au total\n")
  saveRDS(d, file.path(DIR_EXTRAIT, paste0("couples_RP", an, ".rds")))
  rm(x, m, autres); gc(verbose = FALSE)
  invisible(d)
}

for (an in names(FICHIERS)) extraire(an)
})

# ════════════════════════════════════════════════════════════════════════════
#  L22 · Recensement : les résultats SRCV à l'épreuve (2019, 2023)
#  Script d'origine : R/49_recensement_tests.R
#  Période SRCV : sans objet
#  Rôle : Article, annexe C : place pour un enfant, surface, ancienneté, taille de commune.
# ════════════════════════════════════════════════════════════════════════════
section("L22", "Recensement : les résultats SRCV à l'épreuve (2019, 2023)", {
# ============================================================================
#  SRCV — 49. Les résultats SRCV à l'épreuve du recensement (2019 et 2023)
# ----------------------------------------------------------------------------
#  Sur les couples extraits par le script 48 (femme de 15 à 49 ans, famille
#  principale d'un ménage ordinaire), on refait les tests de l'article qui ne
#  demandent pas de panel :
#   §1 Place pour un enfant de plus (norme de peuplement) : répartition et
#      taux de naissance par rang (article, tableau « pièces », panneau A).
#   §2 Modèles en coupe : place seule, place et surface, surface seule (en
#      tranches du recensement) ; par rang (article, tableaux « pièces » et
#      « seuil »).
#   §3 Anticipation : mêmes modèles chez les couples installés depuis 2 ans
#      ou plus, 5 ans ou plus, et chez les arrivés depuis moins de 2 ans
#      (article, tableau « surface », panneaux B et C).
#   §4 Géographie : taille de la commune avec et sans la place (P6).
#   §5 Évolution 2019 -> 2023 : situations de logement et part de la baisse
#      du taux de naissance des couples imputable à leur recomposition.
#  Naissance : enfant de la famille de moins d'un an (12 derniers mois).
#  Modèles : probabilité linéaire pondérée (fixest), effets en points ;
#  effets fixes d'âge détaillé de la femme et de département ; erreurs-types
#  regroupées par canton-ou-ville. Contrôles : diplôme, activité de la femme
#  et du conjoint, catégorie sociale, statut d'occupation, déménagement depuis
#  le 1er janvier N-1, taille de la commune ; rangs 2+ : nombre d'enfants et
#  taille du ménage avant la naissance.
#  Sortie : Output/recensement_tests.csv
# ============================================================================

suppressPackageStartupMessages(library(fixest))
setFixest_notes(FALSE)

SURF_LIB <- c("1" = "Moins de 30 m2", "2" = "30 a 39 m2", "3" = "40 a 59 m2", "4" = "60 a 79 m2",
              "5" = "80 a 99 m2", "6" = "100 a 119 m2", "7" = "120 m2 ou plus")
COM_NIV <- c("Commune non decoupee en IRIS", "Moins de 20 000 hab.", "20 000 a 99 999 hab.",
             "100 000 hab. ou plus", "Petite couronne", "Paris")

d <- map_dfr(c("2019", "2023"), ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", !is.na(pieces), surf %in% names(SURF_LIB)) %>%
  mutate(cantville = sub(" .*", "", hh),
         rang = if_else(nb_enf_avant == 0, "1er enfant", "Rang 2 et plus"),
         surf_cl = factor(SURF_LIB[surf], levels = SURF_LIB),
         sous60 = surf %in% c("1", "2", "3"),
         statut = factor(case_when(stocd == "10" ~ "Proprietaire", stocd == "22" ~ "Locataire HLM",
                                   stocd %in% c("21", "23") ~ "Locataire prive",
                                   TRUE ~ "Loge gratuitement"),
                         levels = c("Locataire prive", "Locataire HLM", "Proprietaire", "Loge gratuitement")),
         cs6 = if_else(cs %in% as.character(1:6), cs, "Sans"),
         demenage = iran != "1",
         anciennete = case_when(anemr == "00" ~ "Moins de 2 ans", anemr == "01" ~ "2 a 4 ans",
                                TRUE ~ "5 ans ou plus"),
         com_cl = factor(case_when(commune == "75056" ~ "Paris",
                                   dept %in% c("92", "93", "94") ~ "Petite couronne",
                                   is.na(pop_commune) ~ "Commune non decoupee en IRIS",
                                   pop_commune < 20000 ~ "Moins de 20 000 hab.",
                                   pop_commune < 100000 ~ "20 000 a 99 999 hab.",
                                   TRUE ~ "100 000 hab. ou plus"), levels = COM_NIV),
         nb_enf_cl = factor(pmin(nb_enf_avant, 4)), taille_avant = pmin(inper - naiss01, 10),
         tact_conj = coalesce(tact_conj, "Inconnu"))
cat("Couples (France métropolitaine) :\n"); print(count(d, annee, rang, wt = NULL))

pond <- function(x, w) 100 * sum(x * w) / sum(w)

# ── §1 Place pour un enfant de plus : répartition et taux ───────────────────
desc_place <- d %>% group_by(annee, rang, place) %>%
  summarise(n = n(), naissances = sum(naiss01), taux_pct = pond(naiss01, poids),
            part_sous60_pct = pond(sous60, poids), poids = sum(poids), .groups = "drop") %>%
  group_by(annee, rang) %>% mutate(part_pct = 100 * poids / sum(poids)) %>% ungroup() %>% select(-poids)
desc_surf <- d %>% group_by(annee, rang, surf_cl) %>%
  summarise(n = n(), naissances = sum(naiss01), taux_pct = pond(naiss01, poids), poids = sum(poids),
            .groups = "drop") %>%
  group_by(annee, rang) %>% mutate(part_pct = 100 * poids / sum(poids)) %>% ungroup() %>% select(-poids)
cat("\n§1 Place pour un enfant de plus :\n")
print(as.data.frame(desc_place %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)
cat("\nTaux de naissance par tranche de surface :\n")
print(as.data.frame(desc_surf %>% select(annee, rang, surf_cl, part_pct, taux_pct) %>%
  mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── Modèles ─────────────────────────────────────────────────────────────────
CTRL <- "diplome + tact + tact_conj + cs6 + statut + demenage + com_cl"
CTRL_R2 <- paste(CTRL, "+ nb_enf_cl + taille_avant")
SPECS <- list("Place seule"               = "place",
              "Place et surface"          = "place + i(surf_cl, ref = '80 a 99 m2')",
              "Surface seule"             = "i(surf_cl, ref = '80 a 99 m2')")
estimer <- function(donnees, rhs, rang, ctrl = NULL) {
  ctrl <- ctrl %||% (if (rang == "1er enfant") CTRL else CTRL_R2)
  f <- as.formula(paste("naiss01 ~", rhs, "+", ctrl, "| age_femme + dept"))
  m <- feols(f, data = donnees, weights = ~poids, cluster = ~cantville)
  ct <- as.data.frame(coeftable(m))
  tibble(terme = rownames(ct), effet_pts = 100 * ct[, 1], se = 100 * ct[, 2], p = ct[, 4]) %>%
    filter(str_detect(terme, "^place|surf_cl|^statut|^com_cl")) %>%
    mutate(n = nobs(m), naissances = sum(donnees$naiss01),
           taux_pct = pond(donnees$naiss01, donnees$poids))
}
modeles <- function(donnees, specs = SPECS, ctrl = NULL) {
  imap_dfr(split(donnees, list(donnees$annee, donnees$rang), sep = "|"), function(x, cle) {
    k <- str_split_1(cle, "\\|")
    imap_dfr(specs, function(rhs, lib)
      estimer(x, rhs, k[2], ctrl) %>% mutate(annee = k[1], echantillon = k[2],
                                             specification = lib, .before = 1))
  })
}

# ── §2 Coupe : place et surface ────────────────────────────────────────────
coupe <- modeles(d) %>% mutate(bloc = "Coupe", .before = 1)
cat("\n§2 Coupe (points) :\n")
print(as.data.frame(coupe %>% filter(!str_detect(terme, "statut|com_cl")) %>%
  select(annee, echantillon, specification, terme, effet_pts, se, n, taux_pct) %>%
  mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §3 Anticipation : installés et arrivés récents ─────────────────────────
SOUS <- list("Installes 2 ans et plus" = quote(anemr != "00"),
             "Installes 5 ans et plus" = quote(!anemr %in% c("00", "01")),
             "Arrives depuis moins de 2 ans" = quote(anemr == "00"))
anticipation <- imap_dfr(SOUS, function(cond, lib)
  modeles(filter(d, !!cond), specs = SPECS[c("Place seule", "Surface seule")]) %>%
    mutate(sous_champ = lib, .before = 1)) %>%
  mutate(bloc = "Anticipation", .before = 1)
cat("\n§3 Anticipation (points) :\n")
print(as.data.frame(anticipation %>% filter(str_detect(terme, "^place|Moins de 30|30 a 39|40 a 59|60 a 79")) %>%
  select(sous_champ, annee, echantillon, specification, terme, effet_pts, se, n, taux_pct) %>%
  mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)
part_recents <- d %>% group_by(annee, rang, naiss01) %>%
  summarise(part_arrives_moins_2ans = pond(anemr == "00", poids),
            part_demenage_depuis_n1 = pond(demenage, poids), .groups = "drop")
cat("\nPart des couples arrivés depuis moins de deux ans, selon la naissance :\n")
print(as.data.frame(part_recents %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §4 Géographie : taille de la commune, avec et sans la place ─────────────
GEO <- list("Commune, sans logement" = "1", "Commune, avec la place" = "place")
CTRL_GEO <- "diplome + tact + tact_conj + cs6 + statut + demenage + com_cl"
geo_desc <- d %>% group_by(annee, com_cl) %>%
  summarise(n = n(), taux_pct = pond(naiss01, poids),
            taux_1er_pct = pond(naiss01[rang == "1er enfant"], poids[rang == "1er enfant"]),
            part_sans_place_1er_pct = pond((place != PLACE[1])[rang == "1er enfant"], poids[rang == "1er enfant"]),
            part_sous60_pct = pond(sous60, poids), .groups = "drop")
geo <- imap_dfr(GEO, function(rhs, lib) {
  imap_dfr(split(d, list(d$annee, d$rang), sep = "|"), function(x, cle) {
    k <- str_split_1(cle, "\\|")
    ctrl <- if (k[2] == "1er enfant") CTRL_GEO else paste(CTRL_GEO, "+ nb_enf_cl + taille_avant")
    # pas d'effet fixe de département ici : il absorberait le contraste entre communes
    m <- feols(as.formula(paste("naiss01 ~", rhs, "+", ctrl, "| age_femme")), data = x,
               weights = ~poids, cluster = ~cantville)
    ct <- as.data.frame(coeftable(m))
    w <- wald(m, keep = "^com_cl", print = FALSE)
    tibble(terme = rownames(ct), effet_pts = 100 * ct[, 1], se = 100 * ct[, 2], p = ct[, 4]) %>%
      filter(str_detect(terme, "^com_cl|^place")) %>%
      mutate(annee = k[1], echantillon = k[2], specification = lib, p_joint_commune = w$p,
             n = nobs(m), taux_pct = pond(x$naiss01, x$poids), .before = 1)
  })
}) %>% mutate(bloc = "Geographie", .before = 1)
cat("\n§4 Géographie : taux par taille de commune\n")
print(as.data.frame(geo_desc %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)
cat("\nEffets de la taille de commune (réf. : communes non découpées), points :\n")
print(as.data.frame(geo %>% select(annee, echantillon, specification, terme, effet_pts, se, p_joint_commune) %>%
  mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §5 Évolution 2019 -> 2023 : recomposition des situations de logement ────
#  Taux de naissance des couples de 2023 si, à l'intérieur de chaque rang, les
#  situations (place, ou tranche de surface) avaient gardé leurs parts de 2019,
#  aux taux de naissance de 2023 et à la structure par rang de 2023. Comme dans
#  la décomposition SRCV : écart relatif au taux observé, rapporté à la baisse.
recomposer <- function(var) {
  t <- d %>% group_by(annee, rang, cle = .data[[var]]) %>%
    summarise(w = sum(poids), taux = pond(naiss01, poids), .groups = "drop") %>%
    group_by(annee, rang) %>% mutate(s = w / sum(w)) %>% ungroup()
  s_rang <- d %>% filter(annee == "2023") %>% count(rang, wt = poids, name = "S") %>% mutate(S = S / sum(S))
  j <- t %>% select(annee, rang, cle, s, taux) %>%
    pivot_wider(names_from = annee, values_from = c(s, taux), values_fill = 0) %>%
    left_join(s_rang, by = "rang")
  obs <- sum(j$S * j$s_2023 * j$taux_2023); cf <- sum(j$S * j$s_2019 * j$taux_2023)
  t19 <- pond(d$naiss01[d$annee == "2019"], d$poids[d$annee == "2019"])
  tibble(variable = var, taux_2019 = t19, taux_2023 = obs, baisse_pct = 100 * (obs / t19 - 1),
         taux_2023_situations_2019 = cf, ecart_pct = 100 * (cf / obs - 1),
         part_de_la_baisse_pct = 100 * (cf / obs - 1) / (1 - obs / t19))
}
evolution <- bind_rows(recomposer("place"), recomposer("surf_cl"))
cat("\n§5 Évolution 2019 -> 2023 :\n"); print(as.data.frame(evolution %>% mutate(across(where(is.double), ~ round(.x, 2)))))

ecrire(bind_rows(desc_place %>% mutate(bloc = "Descriptif place", .before = 1),
                 desc_surf %>% mutate(bloc = "Descriptif surface", surf_cl = as.character(surf_cl), .before = 1),
                 coupe, anticipation,
                 part_recents %>% mutate(bloc = "Part des arrives recents", .before = 1),
                 geo_desc %>% mutate(bloc = "Descriptif geographie", com_cl = as.character(com_cl), .before = 1),
                 geo, evolution %>% mutate(bloc = "Evolution 2019-2023", .before = 1)),
       "Output/recensement_tests.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L23 · Recensement sur trois millésimes (2014, 2019, 2023)
#  Script d'origine : R/53_recensement_trois_vagues.R
#  Période SRCV : sans objet
#  Rôle : Article : annexe C sur trois millésimes ; bilan 3.5. Relu par L25 et L26.
# ════════════════════════════════════════════════════════════════════════════
section("L23", "Recensement sur trois millésimes (2014, 2019, 2023)", {
# ============================================================================
#  SRCV — 53. Recensement sur trois millésimes (2014, 2019, 2023) : robustesse
#             des résultats et mobilité résidentielle
# ----------------------------------------------------------------------------
#  Extraits du script 48 (couples de la famille principale, femme 15-49 ans,
#  France métropolitaine). RP 2014 = enquêtes 2012-2016 ; RP 2019 = 2016-2020 ;
#  RP 2023 = 2020 et 2022-2025 (pas de collecte en 2021 : 2014 et 2023 n'ont
#  aucune enquête en commun ; 2019 en partage une avec chacun).
#  Partie A — les tests de l'annexe C de l'article (script 49), étendus à
#  2014, avec un diplôme en quatre postes commun aux trois millésimes (le
#  script 49, à cinq postes, reste celui de l'article) :
#   A1 place pour un enfant de plus et surface : répartition, taux ;
#   A2 modèles en coupe (place, place et surface, surface) ;
#   A3 anticipation (installés depuis 2 ou 5 ans, arrivés depuis moins de 2 ans) ;
#   A4 taille de la commune, sans puis avec la place ;
#   A5 évolution 2014 -> 2019 -> 2023 : recomposition des situations.
#  Partie B — mobilité résidentielle (la femme habitait-elle un autre logement
#  au 1er janvier de l'année précédente ?) :
#   B1 taux par millésime, statut d'occupation (locatif privé, HLM,
#      propriétaires), âge, diplôme, place disponible ;
#   B2 écart avec 2014 à caractéristiques données, par sous-population ;
#   B3 où vont les couples mobiles : place pour un enfant, propriété ;
#   B4 rotation du parc locatif : part des locataires arrivés dans l'année.
#  Modèles : probabilité linéaire pondérée (fixest), effets fixes d'âge
#  détaillé et de département, erreurs-types par canton-ou-ville.
#  Sortie : Output/recensement_trois_vagues.csv
# ============================================================================

suppressPackageStartupMessages(library(fixest))
setFixest_notes(FALSE)

ANS <- c("2014", "2019", "2023")
SURF_LIB <- c("1" = "Moins de 30 m2", "2" = "30 a 39 m2", "3" = "40 a 59 m2", "4" = "60 a 79 m2",
              "5" = "80 a 99 m2", "6" = "100 a 119 m2", "7" = "120 m2 ou plus")
COM_NIV <- c("Commune non decoupee en IRIS", "Moins de 20 000 hab.", "20 000 a 99 999 hab.",
             "100 000 hab. ou plus", "Petite couronne", "Paris")

d <- map_dfr(ANS, ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", !is.na(pieces), surf %in% names(SURF_LIB), !is.na(diplome4)) %>%
  mutate(cantville = sub(" .*", "", hh),
         rang = if_else(nb_enf_avant == 0, "1er enfant", "Rang 2 et plus"),
         surf_cl = factor(SURF_LIB[surf], levels = SURF_LIB),
         sous60 = surf %in% c("1", "2", "3"),
         statut = factor(case_when(stocd == "10" ~ "Proprietaire", stocd == "22" ~ "Locataire HLM",
                                   stocd %in% c("21", "23") ~ "Locataire prive", TRUE ~ "Loge gratuitement"),
                         levels = c("Locataire prive", "Locataire HLM", "Proprietaire", "Loge gratuitement")),
         cs6 = if_else(cs %in% as.character(1:6), cs, "Sans"),
         demenage = iran != "1",
         mobile_an = as.integer(iran %in% as.character(c(0, 2:9))),
         com_cl = factor(case_when(commune == "75056" ~ "Paris",
                                   dept %in% c("92", "93", "94") ~ "Petite couronne",
                                   is.na(pop_commune) ~ "Commune non decoupee en IRIS",
                                   pop_commune < 20000 ~ "Moins de 20 000 hab.",
                                   pop_commune < 100000 ~ "20 000 a 99 999 hab.",
                                   TRUE ~ "100 000 hab. ou plus"), levels = COM_NIV),
         age_cl = cut(age_femme, c(14, 29, 34, 39, 49), labels = c("15-29", "30-34", "35-39", "40-49")),
         enfants = factor(pmin(nb_enf_avant, 3)), nb_enf_cl = enfants,
         taille_avant = pmin(inper - naiss01, 10), tact_conj = coalesce(tact_conj, "Inconnu"))
cat("Couples (France métropolitaine) :\n"); print(count(d, annee, rang))
pond <- function(x, w) 100 * sum(x * w) / sum(w)
coefs <- function(m, motif) {
  ct <- as.data.frame(coeftable(m))
  tibble(terme = rownames(ct), effet_pts = 100 * ct[, 1], se = 100 * ct[, 2], p = ct[, 4]) %>%
    filter(grepl(motif, terme))
}

# ── A1 Répartition et taux ──────────────────────────────────────────────────
desc_place <- d %>% group_by(annee, rang, place) %>%
  summarise(n = n(), naissances = sum(naiss01), taux_pct = pond(naiss01, poids),
            part_sous60_pct = pond(sous60, poids), poids = sum(poids), .groups = "drop") %>%
  group_by(annee, rang) %>% mutate(part_pct = 100 * poids / sum(poids)) %>% ungroup() %>% select(-poids)
desc_surf <- d %>% group_by(annee, rang, surf_cl) %>%
  summarise(n = n(), taux_pct = pond(naiss01, poids), poids = sum(poids), .groups = "drop") %>%
  group_by(annee, rang) %>% mutate(part_pct = 100 * poids / sum(poids)) %>% ungroup() %>% select(-poids)
cat("\nA1 Place pour un enfant de plus (part et taux, %) :\n")
print(as.data.frame(desc_place %>% transmute(annee, rang, place, part = round(part_pct, 1), taux = round(taux_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = c(part, taux))), row.names = FALSE)
cat("\nA1 Taux de première naissance par tranche de surface (%) :\n")
print(as.data.frame(desc_surf %>% filter(rang == "1er enfant") %>% transmute(annee, surf_cl, taux = round(taux_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = taux)), row.names = FALSE)

# ── A2-A3 Modèles en coupe et anticipation ─────────────────────────────────
CTRL <- "diplome4 + tact + tact_conj + cs6 + statut + demenage + com_cl"
CTRL_R2 <- paste(CTRL, "+ nb_enf_cl + taille_avant")
SPECS <- list("Place seule" = "place", "Place et surface" = "place + i(surf_cl, ref = '80 a 99 m2')",
              "Surface seule" = "i(surf_cl, ref = '80 a 99 m2')")
estimer <- function(x, rhs, rang) {
  ctrl <- if (rang == "1er enfant") CTRL else CTRL_R2
  m <- feols(as.formula(paste("naiss01 ~", rhs, "+", ctrl, "| age_femme + dept")), data = x,
             weights = ~poids, cluster = ~cantville)
  coefs(m, "^place|surf_cl|^statut|^com_cl") %>%
    mutate(n = nobs(m), naissances = sum(x$naiss01), taux_pct = pond(x$naiss01, x$poids))
}
SOUS <- list("Tous les couples" = function(x) x,
             "Installes 2 ans et plus" = function(x) filter(x, anemr != "00"),
             "Installes 5 ans et plus" = function(x) filter(x, !anemr %in% c("00", "01")),
             "Arrives depuis moins de 2 ans" = function(x) filter(x, anemr == "00"))
coupe <- map_dfr(ANS, function(an) map_dfr(c("1er enfant", "Rang 2 et plus"), function(rg) {
  x <- filter(d, annee == an, rang == rg)
  bind_rows(
    imap_dfr(SPECS, ~ estimer(x, .x, rg) %>% mutate(sous_champ = "Tous les couples", specification = .y)),
    imap_dfr(SOUS[-1], function(f, sc) imap_dfr(SPECS[c("Place seule", "Surface seule")],
      ~ estimer(f(x), .x, rg) %>% mutate(sous_champ = sc, specification = .y)))) %>%
    mutate(annee = an, rang = rg, .before = 1)
}))
cat("\nA2-A3 Absence de place et logement de 40 à 59 m² (points ; en % du taux) :\n")
print(as.data.frame(coupe %>%
  filter((specification == "Place seule" & grepl("Pas de place", terme)) |
         (specification == "Surface seule" & grepl("40 a 59", terme))) %>%
  transmute(rang, sous_champ, mesure = if_else(grepl("place", terme), "Pas de place", "40-59 m2"), annee,
            lib = sprintf("%.1f (%.0f %%)", effet_pts, 100 * effet_pts / taux_pct)) %>%
  pivot_wider(names_from = annee, values_from = lib)), row.names = FALSE)

# ── A4 Taille de la commune ────────────────────────────────────────────────
geo <- map_dfr(ANS, function(an) map_dfr(c("1er enfant", "Rang 2 et plus"), function(rg) {
  x <- filter(d, annee == an, rang == rg)
  ctrl <- if (rg == "1er enfant") CTRL else CTRL_R2
  map_dfr(c("Sans la place" = "1", "Avec la place" = "place"), function(rhs) {
    m <- feols(as.formula(paste("naiss01 ~", rhs, "+", ctrl, "| age_femme")), data = x,
               weights = ~poids, cluster = ~cantville)
    coefs(m, "^com_cl|^place") %>% mutate(specification = if_else(rhs == "1", "Sans la place", "Avec la place"))
  }) %>% mutate(annee = an, rang = rg, .before = 1)
}))
geo_desc <- d %>% group_by(annee, com_cl) %>%
  summarise(taux_pct = pond(naiss01, poids),
            taux_1er_pct = pond(naiss01[rang == "1er enfant"], poids[rang == "1er enfant"]),
            sans_place_1er_pct = pond((place != PLACE[1])[rang == "1er enfant"], poids[rang == "1er enfant"]),
            .groups = "drop")
cat("\nA4 Premier enfant à Paris et dans les villes de 100 000 hab. ou plus (points) :\n")
print(as.data.frame(geo %>% filter(rang == "1er enfant", grepl("Paris|100 000", terme)) %>%
  transmute(terme, specification, annee, effet = round(effet_pts, 2)) %>%
  pivot_wider(names_from = annee, values_from = effet)), row.names = FALSE)

# ── A5 Recomposition des situations ────────────────────────────────────────
recomposer <- function(var, a0, a1) {
  t <- d %>% filter(annee %in% c(a0, a1)) %>% group_by(annee, rang, cle = .data[[var]]) %>%
    summarise(w = sum(poids), taux = pond(naiss01, poids), .groups = "drop") %>%
    group_by(annee, rang) %>% mutate(s = w / sum(w)) %>% ungroup()
  S <- d %>% filter(annee == a1) %>% count(rang, wt = poids, name = "S") %>% mutate(S = S / sum(S))
  j <- t %>% select(annee, rang, cle, s, taux) %>%
    pivot_wider(names_from = annee, values_from = c(s, taux), values_fill = 0) %>% left_join(S, by = "rang")
  obs <- sum(j$S * j[[paste0("s_", a1)]] * j[[paste0("taux_", a1)]])
  cf <- sum(j$S * j[[paste0("s_", a0)]] * j[[paste0("taux_", a1)]])
  t0 <- pond(d$naiss01[d$annee == a0], d$poids[d$annee == a0])
  tibble(variable = var, periode = paste(a0, a1, sep = "-"), taux_debut = t0, taux_fin = obs,
         baisse_pct = 100 * (obs / t0 - 1), taux_fin_situations_debut = cf,
         part_de_la_baisse_pct = 100 * (cf / obs - 1) / (1 - obs / t0))
}
evolution <- bind_rows(map_dfr(c("place", "surf_cl"), ~ bind_rows(recomposer(.x, "2014", "2019"),
                                                                  recomposer(.x, "2019", "2023"),
                                                                  recomposer(.x, "2014", "2023"))))
cat("\nA5 Recomposition des situations de logement :\n")
print(as.data.frame(evolution %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── B1 Mobilité : taux ─────────────────────────────────────────────────────
mob <- function(x, ...) x %>% group_by(annee, ...) %>%
  summarise(n = n(), mobiles_an_pct = pond(mobile_an, poids), .groups = "drop")
mobilite <- bind_rows(
  mob(d) %>% mutate(groupe = "Ensemble"),
  mob(d, g = statut) %>% mutate(groupe = paste("Statut actuel :", g)) %>% select(-g),
  mob(d, g = age_cl) %>% mutate(groupe = paste("Femme", g, "ans")) %>% select(-g),
  mob(d, g = diplome4) %>% mutate(groupe = paste("Diplome :", g)) %>% select(-g),
  mob(filter(d, rang == "1er enfant"), g = place) %>% mutate(groupe = paste("Sans enfant :", g)) %>% select(-g),
  mob(filter(d, rang != "1er enfant"), g = place) %>% mutate(groupe = paste("Parents :", g)) %>% select(-g))
cat("\nB1 Couples ayant changé de logement depuis le 1er janvier de l'année précédente (%) :\n")
print(as.data.frame(mobilite %>% transmute(groupe, annee, v = round(mobiles_an_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = v)), row.names = FALSE)

# ── B2 Écart avec 2014 à caractéristiques données ──────────────────────────
f_mob <- function(enfants = TRUE) as.formula(paste(
  "mobile_an ~ i(annee, ref = '2014') + diplome4 + tact + tact_conj + cs6 +",
  if (enfants) "enfants +" else "", "naiss01 | age_femme + dept"))
SOUS_MOB <- list("Ensemble" = d, "Couples sans enfant" = filter(d, rang == "1er enfant"),
                 "Sans enfant, pas de place" = filter(d, rang == "1er enfant", place != PLACE[1]),
                 "Parents" = filter(d, rang != "1er enfant"),
                 "Parents a qui il manque une piece" = filter(d, rang != "1er enfant", place == PLACE[3]))
ecart_mob <- imap_dfr(SOUS_MOB, function(x, lib) {
  m <- feols(f_mob(!grepl("sans enfant", lib, ignore.case = TRUE)), data = x, weights = ~poids, cluster = ~cantville)
  coefs(m, "annee") %>% mutate(groupe = lib, taux_2014_pct = pond(x$mobile_an[x$annee == "2014"], x$poids[x$annee == "2014"]),
                               n = nobs(m), .before = 1)
})
cat("\nB2 Écart de mobilité avec 2014, à caractéristiques données (points) :\n")
print(as.data.frame(ecart_mob %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── B3 Où vont les couples mobiles ─────────────────────────────────────────
destination <- d %>% filter(mobile_an == 1) %>% group_by(annee, rang) %>%
  summarise(n = n(), avec_place_pct = pond(place == PLACE[1], poids),
            proprietaires_pct = pond(statut == "Proprietaire", poids),
            hlm_pct = pond(statut == "Locataire HLM", poids),
            meme_commune_pct = pond(iran == "2", poids), .groups = "drop")
cat("\nB3 Couples mobiles : situation dans le nouveau logement (%) :\n")
print(as.data.frame(destination %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── B4 Rotation du parc locatif ────────────────────────────────────────────
rotation <- d %>% filter(statut %in% c("Locataire prive", "Locataire HLM", "Proprietaire")) %>%
  group_by(annee, statut, age_cl) %>%
  summarise(n = n(), arrives_dans_l_annee_pct = pond(mobile_an, poids), .groups = "drop")
cat("\nB4 Part des couples arrivés dans l'année, par statut d'occupation actuel et âge (%) :\n")
print(as.data.frame(rotation %>% transmute(statut, age_cl, annee, v = round(arrives_dans_l_annee_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = v)), row.names = FALSE)

ecrire(bind_rows(desc_place %>% mutate(bloc = "A1 Place", place = as.character(place), .before = 1),
                 desc_surf %>% mutate(bloc = "A1 Surface", surf_cl = as.character(surf_cl), .before = 1),
                 coupe %>% mutate(bloc = "A2-A3 Coupe et anticipation", .before = 1),
                 geo %>% mutate(bloc = "A4 Commune", .before = 1),
                 geo_desc %>% mutate(bloc = "A4 Commune, descriptif", com_cl = as.character(com_cl), .before = 1),
                 evolution %>% mutate(bloc = "A5 Recomposition", .before = 1),
                 mobilite %>% mutate(bloc = "B1 Mobilite", .before = 1),
                 ecart_mob %>% mutate(bloc = "B2 Ecart avec 2014", .before = 1),
                 destination %>% mutate(bloc = "B3 Destination des mobiles", .before = 1),
                 rotation %>% mutate(bloc = "B4 Rotation", statut = as.character(statut),
                                     age_cl = as.character(age_cl), .before = 1)),
       "Output/recensement_trois_vagues.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L24 · Fluidité résidentielle
#  Script d'origine : R/51_fluidite_residentielle.R
#  Période SRCV : 2006, défaut de 00_config.R (8 vagues, base 2010)
#  Rôle : Bilan 3.6, diaporama (fluidité résidentielle).
# ════════════════════════════════════════════════════════════════════════════
section("L24", "Fluidité résidentielle", periode = 2006, {
# ============================================================================
#  SRCV — 51. Fluidité résidentielle : à revenu donné, la capacité de changer
#             de logement a-t-elle reculé ?
# ----------------------------------------------------------------------------
#  Hypothèse : c'est l'espace qui compte pour la fécondité (article), et
#  l'enfant passe souvent par un déménagement préalable (script 46 : après un
#  agrandissement, deux fois plus de premières naissances). Si déménager est
#  devenu plus coûteux, le prix au m² agirait indirectement, en ralentissant
#  le parcours résidentiel. Indicateurs, couples du champ (femme 15-49 ans) :
#   §1 Mobilité : part des couples installés depuis moins de deux ans (année
#      d'enquête ou précédente), par vague ; à revenu donné (quartiles de
#      niveau de vie aux seuils FIXES de 2014, euros de 2025) ; effet de la
#      vague à caractéristiques données (modèle linéaire de probabilité).
#   §2 Prime de mobilité des locataires : surloyer au m² des locataires
#      arrivés depuis moins de deux ans, à logement comparable, par vague.
#   §3 Accédants récents : m² obtenus pour 10 000 € de revenu, taux d'effort ;
#      part des couples devenus accédants récemment, à revenu donné.
#   §4 Marché : transactions DVF+ (mutations d'un seul bien) et prix au m²,
#      2014-2025, indice 2014 = 100.
#   §5 Prix local et mobilité, 2014-2025 : coefficient du prix au m² de la
#      ZEAT (DVF+), sans puis avec effets fixes de ZEAT.
#   §6 Recensement 2019 et 2023 (extraits du script 48) : couples ayant
#      changé de logement depuis le 1er janvier de l'année précédente, à âge,
#      diplôme, activité et département donnés. Le RP 2014 s'ajoutera ici.
#  Poids 2022-2023 recalés (script 47). ⚠️ SRCV change de méthode en 2022 :
#  l'écart 2018-2022 peut tenir en partie à la mesure ; comparer les vagues
#  2022-2025 entre elles et au recensement.
#  Sortie : Output/fluidite_residentielle.csv
# ============================================================================

library(survey)
suppressPackageStartupMessages(library(fixest))
setFixest_notes(FALSE)
activer_cache_prepa()
IPC <- charger_ipc()

pc <- read_csv("Output/poids_corriges_2022_2023.csv", show_col_types = FALSE,
               col_types = cols(annee = col_character(), id = col_character(), .default = col_double())) %>%
  select(annee, id_n = id, poids_corrige)
df <- bind_rows(millesimes_prepares(restreindre = TRUE)) %>%
  mutate(annee_num = as.integer(annee), id_n = normaliser_id(id),
         anc = annee_num - datent, mobile = as.integer(anc <= 1),
         niveau_vie_reel = deflater(niveau_vie, annee_num - 1, IPC, base = 2025),
         revenu_reel = deflater(revenu_hp, annee_num - 1, IPC, base = 2025),
         cout_m2_reel = deflater(cout_m2, annee_num, IPC, base = 2025)) %>%
  left_join(pc, by = c("annee", "id_n")) %>%
  mutate(poids = coalesce(poids_corrige, poids)) %>%
  filter(!is.na(anc), anc >= 0, !is.na(niveau_vie_reel), !is.na(poids), poids > 0)
seuils <- with(filter(df, annee == "2014"), wquantile(niveau_vie_reel, poids, c(.25, .5, .75)))
df <- df %>% mutate(q_fixe = cut(niveau_vie_reel, c(-Inf, seuils, Inf), labels = paste0("Q", 1:4)),
                    age_cl = cut(age_femme, c(14, 29, 34, 39, 49), labels = c("15-29", "30-34", "35-39", "40-49")),
                    enfants = factor(pmin(nb_enf_avant, 3)), annee_f = relevel(factor(annee), "2014"))
cat("Couples :", nrow(df), "| seuils de quartile fixes (niveau de vie 2014, € de 2025) :",
    paste(round(seuils), collapse = " / "), "\n")
des <- function(d) svydesign(ids = ~id_cluster, weights = ~poids, data = droplevels(d))
coef_vagues <- function(m, motif = "^annee_f") {
  co <- as.data.frame(summary(m)$coefficients) %>% rownames_to_column("terme") %>%
    filter(grepl(motif, terme))
  tibble(vague = sub(motif, "", co$terme), effet_pts = 100 * co[[2]], se = 100 * co[[3]], p = co[[5]])
}

# ── §1 Mobilité ─────────────────────────────────────────────────────────────
taux <- function(d, ...) d %>% group_by(annee, ...) %>%
  summarise(n = n(), mobiles_pct = 100 * weighted.mean(mobile, poids), .groups = "drop")
mobilite <- bind_rows(taux(df) %>% mutate(groupe = "Ensemble"),
                      taux(df, q_fixe) %>% mutate(groupe = paste("Niveau de vie", q_fixe)) %>% select(-q_fixe),
                      taux(df, age_cl) %>% mutate(groupe = paste("Femme", age_cl, "ans")) %>% select(-age_cl),
                      taux(df, statut3) %>% mutate(groupe = paste("Statut actuel :", statut3)) %>% select(-statut3),
                      taux(filter(df, nb_enf_avant == 0)) %>% mutate(groupe = "Couples sans enfant"))
cat("\n§1 Part des couples installés depuis moins de deux ans (%) :\n")
print(as.data.frame(mobilite %>% select(groupe, annee, mobiles_pct) %>% mutate(mobiles_pct = round(mobiles_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = mobiles_pct)), row.names = FALSE)

#  Ni ZEAT ni degré d'urbanisation : en 2010 et 2014, la ZEAT manque surtout
#  pour les ménages qui viennent d'emménager (42 % de mobiles contre 4 %), et
#  le degré d'urbanisation n'est pas comparable d'une vague à l'autre.
F_MOB <- mobile ~ annee_f + q_fixe + age_femme + I(age_femme^2) + enfants + naiss01
effet_vague <- bind_rows(
  coef_vagues(svyglm(F_MOB, design = des(df))) %>% mutate(groupe = "Ensemble"),
  map_dfr(levels(df$q_fixe), function(q) {
    d <- filter(df, q_fixe == q)
    coef_vagues(svyglm(update(F_MOB, . ~ . - q_fixe), design = des(d))) %>% mutate(groupe = paste("Niveau de vie", q))
  }),
  coef_vagues(svyglm(update(F_MOB, . ~ . - enfants - naiss01), design = des(filter(df, nb_enf_avant == 0)))) %>%
    mutate(groupe = "Couples sans enfant"))
cat("\n§1 Écart de mobilité avec 2014, à revenu et caractéristiques donnés (points) :\n")
print(as.data.frame(effet_vague %>% mutate(lib = sprintf("%+.1f (%.1f)", effet_pts, se)) %>%
  select(groupe, vague, lib) %>% pivot_wider(names_from = vague, values_from = lib)), row.names = FALSE)

# ── §2 Prime de mobilité des locataires ─────────────────────────────────────
loc <- df %>% filter(statut3 == "Locataire", cout_m2_reel > 0, !is.na(surface), !is.na(pieces),
                     !is.na(maison_appart)) %>% mutate(lc = log(cout_m2_reel), ls = log(surface))
prime <- map_dfr(sort(unique(loc$annee)), function(an) {
  d <- filter(loc, annee == an)
  m <- svyglm(lc ~ mobile + ls + factor(pmin(pieces, 5)) + zeat + urbain + maison_appart, design = des(d))
  b <- coef(summary(m))["mobile", ]
  tibble(annee = an, n = nrow(d), arrives_recents = sum(d$mobile),
         prime_pct = 100 * (exp(b[1]) - 1),
         ic_bas = 100 * (exp(b[1] - 1.96 * b[2]) - 1), ic_haut = 100 * (exp(b[1] + 1.96 * b[2]) - 1))
})
cat("\n§2 Surloyer au m² des locataires arrivés depuis moins de deux ans, à logement comparable (%) :\n")
print(as.data.frame(prime %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)
# Loyer au m² (euros de 2025) et taux d'effort des nouveaux locataires et des locataires en place
loyers <- loc %>% filter(revenu_reel > 0) %>%
  mutate(arrivee = if_else(mobile == 1, "Arrives depuis moins de 2 ans", "En place depuis 2 ans ou plus")) %>%
  group_by(annee, arrivee) %>%
  summarise(n = n(), loyer_m2_median = wquantile(cout_m2_reel, poids, .5),
            surface_mediane = wquantile(surface, poids, .5),
            effort_median_pct = wquantile(100 * cout_m2_reel * surface * 12 / revenu_reel, poids, .5), .groups = "drop")
cat("\n§2 bis Locataires : loyer au m² (€ de 2025 par mois), surface, taux d'effort médians :\n")
print(as.data.frame(loyers %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §3 Accédants récents ────────────────────────────────────────────────────
acc <- df %>% filter(statut3 == "Proprietaire_accedant", mobile == 1, revenu_reel > 0, !is.na(surface))
accedants <- acc %>% group_by(annee) %>%
  summarise(n = n(), revenu_median = wquantile(revenu_reel, poids, .5),
            surface_mediane = wquantile(surface, poids, .5),
            m2_pour_10k_euros = wquantile(surface / (revenu_reel / 10000), poids, .5),
            taux_effort_median_pct = wquantile(taux_effort_pct, poids, .5), .groups = "drop")
accession <- df %>% group_by(annee, q_fixe) %>%
  summarise(accession_recente_pct = 100 * weighted.mean(mobile == 1 & statut3 == "Proprietaire_accedant", poids),
            .groups = "drop")
cat("\n§3 Accédants arrivés depuis moins de deux ans :\n")
print(as.data.frame(accedants %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)
cat("\nPart des couples devenus accédants depuis moins de deux ans, par quartile fixe (%) :\n")
print(as.data.frame(accession %>% mutate(accession_recente_pct = round(accession_recente_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = accession_recente_pct)), row.names = FALSE)

# ── §4 Marché : DVF+ ────────────────────────────────────────────────────────
dvf <- read_csv("Output/dvf_zeat_annee.csv", show_col_types = FALSE)
marche <- dvf %>% group_by(annee, type_bien) %>%
  summarise(transactions = sum(n), prix_m2 = weighted.mean(prix_m2_median, n), .groups = "drop") %>%
  group_by(type_bien) %>%
  mutate(indice_transactions = 100 * transactions / transactions[annee == 2014],
         indice_prix_m2 = 100 * prix_m2 / prix_m2[annee == 2014]) %>% ungroup()
cat("\n§4 Marché (DVF+, mutations d'un seul bien, hors Alsace-Moselle) :\n")
print(as.data.frame(marche %>% mutate(across(where(is.double), ~ round(.x)))), row.names = FALSE)

# ── §5 Prix local et mobilité ───────────────────────────────────────────────
prix_zeat <- dvf %>% group_by(zeat = as.character(zeat), annee = as.character(annee)) %>%
  summarise(prix_k = weighted.mean(prix_m2_median, n) / 1000, .groups = "drop")
#  2014 exclu : la ZEAT y manque surtout pour les ménages mobiles (voir §1).
d5 <- df %>% filter(annee_num >= 2018) %>%
  mutate(zeat_code = recode(as.character(zeat), "Region parisienne" = "1", "Bassin parisien" = "2", "Nord" = "3",
                            "Est" = "4", "Ouest" = "5", "Sud-Ouest" = "7", "Centre-Est" = "8",
                            "Mediterranee" = "9", .default = NA_character_)) %>%
  inner_join(prix_zeat, by = c("zeat_code" = "zeat", "annee"))
F5 <- mobile ~ prix_k + q_fixe + age_femme + I(age_femme^2) + enfants + naiss01 + urbain + annee_f
prix_mobilite <- imap_dfr(list("Tous les couples" = d5,
                               "Couples sans enfant" = filter(d5, nb_enf_avant == 0),
                               "Locataires" = filter(d5, statut3 == "Locataire")), function(d, lib) {
  f <- if (lib == "Couples sans enfant") update(F5, . ~ . - enfants - naiss01) else F5
  bind_rows(coef_vagues(svyglm(f, design = des(d)), "^prix_k") %>% mutate(specification = "Sans effets fixes de ZEAT"),
            coef_vagues(svyglm(update(f, . ~ . + zeat_code), design = des(d)), "^prix_k") %>%
              mutate(specification = "Avec effets fixes de ZEAT")) %>%
    mutate(echantillon = lib, n = nrow(d), .before = 1) %>% select(-vague)
})
cat("\n§5 Effet de +1 000 €/m² du prix local sur la mobilité (points) :\n")
print(as.data.frame(prix_mobilite %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# ── §6 Recensement : mobilité sur un an ─────────────────────────────────────
rp <- map_dfr(c("2019", "2023"), ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", iran %in% as.character(1:9)) %>%
  mutate(mobile_an = as.integer(iran != "1"), cantville = sub(" .*", "", hh),
         cs6 = if_else(cs %in% as.character(1:6), cs, "Sans"), enfants = factor(pmin(nb_enf_avant, 3)))
rp_desc <- rp %>% group_by(annee, diplome) %>%
  summarise(n = n(), mobiles_an_pct = 100 * weighted.mean(mobile_an, poids), .groups = "drop")
m_rp <- feols(mobile_an ~ i(annee, ref = "2019") + diplome + tact + tact_conj + cs6 + enfants + naiss01 |
                age_femme + dept, data = rp, weights = ~poids, cluster = ~cantville)
rp_effet <- as.data.frame(coeftable(m_rp)) %>% rownames_to_column("terme") %>% filter(grepl("annee", terme)) %>%
  transmute(terme, effet_pts = 100 * Estimate, se = 100 * `Std. Error`, n = nobs(m_rp))
cat("\n§6 Recensement : couples ayant changé de logement depuis le 1er janvier N-1 (%), par diplôme :\n")
print(as.data.frame(rp_desc %>% select(-n) %>% mutate(mobiles_an_pct = round(mobiles_an_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = mobiles_an_pct)), row.names = FALSE)
cat("Écart 2023 - 2019 à caractéristiques données (points) :\n"); print(rp_effet)

ecrire(bind_rows(mobilite %>% mutate(bloc = "Mobilite (installes < 2 ans)", q_fixe = NULL, .before = 1),
                 effet_vague %>% mutate(bloc = "Ecart avec 2014 a caracteristiques donnees", .before = 1),
                 prime %>% mutate(bloc = "Prime de mobilite des locataires", .before = 1),
                 loyers %>% mutate(bloc = "Loyers et effort des locataires", .before = 1),
                 accedants %>% mutate(bloc = "Accedants recents", .before = 1),
                 accession %>% mutate(bloc = "Accession recente par quartile fixe", q_fixe = as.character(q_fixe), .before = 1),
                 marche %>% mutate(bloc = "Marche DVF+", annee = as.character(annee), .before = 1),
                 prix_mobilite %>% mutate(bloc = "Prix local et mobilite", .before = 1),
                 rp_desc %>% mutate(bloc = "Recensement : mobilite sur un an", diplome = as.character(diplome), .before = 1),
                 rp_effet %>% mutate(bloc = "Recensement : ecart 2023-2019", .before = 1)),
       "Output/fluidite_residentielle.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L25 · Crédit, marché et capacité d'achat
#  Script d'origine : R/54_credit_marche_fluidite.R
#  Période SRCV : 2006, défaut de 00_config.R (8 vagues, base 2010)
#  Rôle : Bilan 3.6, diaporama.
# ════════════════════════════════════════════════════════════════════════════
section("L25", "Crédit, marché et capacité d'achat", periode = 2006, {
# ============================================================================
#  SRCV — 54. Crédit, marché et capacité d'achat : la fluidité résidentielle
#             à revenu donné, 2014-2025
# ----------------------------------------------------------------------------
#  Données Banque de France (Webstat, jeu MIR1, dans « Data/banque de france ») :
#   - taux des crédits nouveaux à l'habitat des particuliers (A22, mensuel ;
#     la série hors renégociations n'existe pas pour le taux) ;
#   - montants de crédits nouveaux à l'habitat hors renégociations (A22HR,
#     flux mensuel CVS, milliards d'euros).
#  Avec les prix DVF+ (script 26) et les revenus SRCV :
#   §1 crédit : taux moyen annuel, montants annuels en euros de 2025 ;
#   §2 capacité d'achat en m² à revenu donné : revenus fixes (P25, P50, P75
#      du revenu disponible des couples du champ en 2014, euros de 2025,
#      ramenés en euros courants de chaque année), un tiers du revenu en
#      mensualités sur 25 ans au taux moyen de l'année, 7,5 % de frais
#      d'acquisition, prix médian au m² DVF+ (appartements, maisons ; région
#      parisienne et reste de la métropole) ;
#   §3 décomposition de l'évolution de la capacité d'achat : revenu, taux,
#      prix (écarts de logarithmes, 2014 -> chaque année) ;
#   §4 effort pour acheter 60 m² au revenu médian ;
#   §5 tableau de bord de la fluidité : crédit, transactions, capacité
#      d'achat, mobilité du recensement (script 53) et de SRCV (script 51).
#  Sortie : Output/credit_marche_fluidite.csv
# ============================================================================

activer_cache_prepa()
IPC <- charger_ipc()
DIR_BDF <- file.path("Data", "banque de france")
PART_REVENU <- 1 / 3; DUREE_MOIS <- 300; FRAIS <- 0.075; SURFACE_REF <- 60

lire_webstat <- function(motif) {
  f <- list.files(DIR_BDF, pattern = motif, full.names = TRUE)
  # deux exports par série : on garde le format long (première ligne « series_key;... »)
  f <- f[vapply(f, function(x) grepl("series_key", readLines(x, n = 1, encoding = "UTF-8")), logical(1))]
  stopifnot(length(f) == 1)
  read_delim(f, delim = ";", locale = locale(decimal_mark = ",", encoding = "UTF-8"), show_col_types = FALSE) %>%
    transmute(annee = as.integer(substr(time_period, 1, 4)), mois = as.integer(substr(time_period, 6, 7)),
              valeur = as.numeric(obs_value))
}

# ── §1 Crédit ──────────────────────────────────────────────────────────────
taux <- lire_webstat("A22\\.A\\.R\\.A") %>% group_by(annee) %>%
  summarise(taux_moyen_pct = mean(valeur), mois = n(), .groups = "drop")
volumes <- lire_webstat("A22HR\\.A\\.5\\.A") %>% group_by(annee) %>%
  summarise(credits_nouveaux_mds = sum(valeur), mois = n(), .groups = "drop") %>%
  filter(mois == 12) %>%
  mutate(credits_nouveaux_mds_2025 = deflater(credits_nouveaux_mds, annee, IPC, base = 2025))
credit <- taux %>% select(-mois) %>% left_join(volumes %>% select(-mois), by = "annee") %>%
  filter(annee >= 2010, annee <= 2025)
cat("§1 Crédit à l'habitat :\n")
print(as.data.frame(credit %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

# ── §2 Capacité d'achat en m² à revenu donné ───────────────────────────────
d14 <- millesimes_prepares(restreindre = TRUE)[["2014"]] %>%
  mutate(revenu_reel = deflater(revenu, 2013, IPC, base = 2025)) %>% filter(!is.na(revenu_reel), poids > 0)
REVENUS <- setNames(wquantile(d14$revenu_reel, d14$poids, c(.25, .5, .75)), c("P25", "P50", "P75"))
cat("\nRevenus disponibles de référence des couples (2014, € de 2025 par an) :", paste(names(REVENUS), round(REVENUS), collapse = " ; "), "\n")

dvf <- read_csv("Output/dvf_zeat_annee.csv", show_col_types = FALSE) %>%
  mutate(zone = if_else(zeat == 1, "Region parisienne", "Province"))
prix <- bind_rows(dvf %>% mutate(zone = "France"), dvf) %>% group_by(annee, zone, type_bien) %>%
  summarise(prix_m2 = weighted.mean(prix_m2_median, n), .groups = "drop")
annuite <- function(r_pct, n = DUREE_MOIS) { i <- r_pct / 1200; (1 - (1 + i)^(-n)) / i }
capacite <- prix %>% inner_join(taux %>% select(annee, taux_moyen_pct), by = "annee") %>%
  tidyr::crossing(niveau = names(REVENUS)) %>%
  mutate(revenu_courant = REVENUS[niveau] / deflater(1, annee, IPC, base = 2025),
         capital = PART_REVENU * revenu_courant / 12 * annuite(taux_moyen_pct),
         m2_achetables = capital / (1 + FRAIS) / prix_m2) %>%
  group_by(zone, type_bien, niveau) %>%
  mutate(indice_2014 = 100 * m2_achetables / m2_achetables[annee == 2014]) %>% ungroup()
cat("\n§2 m² achetables à revenu donné (France, revenu médian de 2014 en euros constants) :\n")
print(as.data.frame(capacite %>% filter(zone == "France", niveau == "P50") %>%
  select(annee, type_bien, taux_moyen_pct, prix_m2, m2_achetables, indice_2014) %>%
  mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

# ── §3 Décomposition : revenu, taux, prix ──────────────────────────────────
decompo <- capacite %>% group_by(zone, type_bien, niveau) %>% arrange(annee) %>%
  mutate(revenu_pct = 100 * (log(revenu_courant) - log(revenu_courant[annee == 2014])),
         taux_pct = 100 * (log(annuite(taux_moyen_pct)) - log(annuite(taux_moyen_pct[annee == 2014]))),
         prix_pct = -100 * (log(prix_m2) - log(prix_m2[annee == 2014])),
         total_pct = revenu_pct + taux_pct + prix_pct) %>% ungroup() %>%
  filter(niveau == "P50") %>% select(annee, zone, type_bien, revenu_pct, taux_pct, prix_pct, total_pct)
cat("\n§3 Évolution de la capacité d'achat depuis 2014 (écarts de log × 100), revenu médian :\n")
print(as.data.frame(decompo %>% filter(zone == "France") %>% mutate(across(where(is.double), ~ round(.x, 1)))),
      row.names = FALSE)

# ── §4 Effort pour acheter 60 m² au revenu médian ──────────────────────────
effort <- capacite %>% filter(niveau == "P50") %>%
  mutate(mensualite = SURFACE_REF * prix_m2 * (1 + FRAIS) / annuite(taux_moyen_pct),
         effort_60m2_pct = 100 * mensualite / (revenu_courant / 12)) %>%
  select(annee, zone, type_bien, effort_60m2_pct)
cat("\n§4 Taux d'effort pour acheter 60 m² au prix médian, revenu médian (%) :\n")
print(as.data.frame(effort %>% mutate(effort_60m2_pct = round(effort_60m2_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = effort_60m2_pct)), row.names = FALSE)

# ── §5 Tableau de bord de la fluidité ──────────────────────────────────────
transactions <- dvf %>% group_by(annee) %>% summarise(transactions = sum(n), .groups = "drop")
tableau <- credit %>% filter(annee >= 2014) %>%
  left_join(transactions, by = "annee") %>%
  left_join(capacite %>% filter(zone == "France", niveau == "P50", type_bien == "Appartement") %>%
              select(annee, m2_appartement_revenu_median = m2_achetables), by = "annee") %>%
  mutate(indice_credit = 100 * credits_nouveaux_mds_2025 / credits_nouveaux_mds_2025[annee == 2014],
         indice_transactions = 100 * transactions / transactions[annee == 2014],
         indice_capacite = 100 * m2_appartement_revenu_median / m2_appartement_revenu_median[annee == 2014])
f53 <- "Output/recensement_trois_vagues.csv"; f51 <- "Output/fluidite_residentielle.csv"
if (file.exists(f53)) {
  rp <- read_csv(f53, show_col_types = FALSE) %>% filter(bloc == "B1 Mobilite", groupe == "Ensemble") %>%
    transmute(annee = as.integer(annee), mobilite_recensement_pct = mobiles_an_pct)
  tableau <- tableau %>% left_join(rp, by = "annee")
}
if (file.exists(f51)) {
  srcv <- read_csv(f51, show_col_types = FALSE) %>% filter(bloc == "Mobilite (installes < 2 ans)", groupe == "Ensemble") %>%
    transmute(annee = as.integer(annee), mobilite_srcv_pct = mobiles_pct)
  tableau <- tableau %>% left_join(srcv, by = "annee")
}
cat("\n§5 Tableau de bord de la fluidité (indices 2014 = 100) :\n")
print(as.data.frame(tableau %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

ecrire(bind_rows(credit %>% mutate(bloc = "Credit", .before = 1),
                 capacite %>% mutate(bloc = "Capacite d'achat", .before = 1),
                 decompo %>% mutate(bloc = "Decomposition revenu-taux-prix", .before = 1),
                 effort %>% mutate(bloc = "Effort pour 60 m2", .before = 1),
                 tableau %>% mutate(bloc = "Tableau de bord", .before = 1)),
       "Output/credit_marche_fluidite.csv")
})

# ════════════════════════════════════════════════════════════════════════════
#  L26 · Naissances repoussées ou perdues : le manque de place selon l'âge
#  Script d'origine : R/55_report_naissances_age.R
#  Période SRCV : sans objet
#  Rôle : Bilan 3.6, diaporama (report des naissances).
# ════════════════════════════════════════════════════════════════════════════
section("L26", "Naissances repoussées ou perdues : le manque de place selon l'âge", {
# ============================================================================
#  SRCV — 55. Naissances repoussées ou perdues ? Le manque de place selon
#             l'âge (recensements 2014, 2019, 2023)
# ----------------------------------------------------------------------------
#  Question : la difficulté à trouver un logement assez grand fait-elle
#  renoncer au premier enfant, ou le repousse-t-elle à plus tard ?
#  Extraits du script 48 : couples de la famille principale, femme 15-49 ans,
#  France métropolitaine. « Sans place » réunit, selon la norme de peuplement,
#  « pas de place pour un enfant de plus » et « il manque déjà une pièce ».
#   §1 Taux de première naissance par âge et place (descriptif).
#   §2 Effet de l'absence de place sur la première naissance, par classe d'âge
#      de la femme, mêmes contrôles que le script 53 ; par millésime puis sur
#      les trois réunis ; tous les couples sans enfant, puis les installés
#      depuis 2 ans ou plus (logement antérieur au projet d'enfant). Un report
#      donne un écart fort aux jeunes âges qui se réduit, voire s'inverse,
#      après 35 ans ; un renoncement, un écart qui persiste.
#   §3 Le bilan en fin de vie féconde, par département : là où les jeunes
#      couples manquaient le plus souvent de place en 2014 (couples sans
#      enfant, femme de 25 à 34 ans), les femmes de 40-44 ans de 2023, qui
#      avaient 31 à 35 ans en 2014, sont-elles plus souvent sans enfant au
#      foyer, et le premier enfant arrive-t-il plus tard ? Plus de naissances
#      tardives sans plus de femmes sans enfant : report ; plus de femmes sans
#      enfant : naissances perdues. Comparaison entre départements : les
#      familles quittent les zones tendues, d'où des estimations indicatives.
#   §4 Ordre de grandeur du canal de la mobilité : couples sans enfant sans
#      place × recul de leur mobilité à caractéristiques données (script 53,
#      B2) × surcroît de premières naissances après un déménagement dans un
#      logement avec place, rapporté au recul du taux de première naissance
#      2014-2023. Borne haute : une partie des déménagements vise l'enfant.
#   §5 Un premier enfant plus tardif, moins de suivants ? (a) Probabilité
#      d'un deuxième enfant chez les couples qui en ont un, selon l'âge de la
#      femme ; (b) par département, tension 2014 et, en 2023, part des mères
#      de 40-44 ans qui n'ont qu'un enfant au foyer, ou trois et plus, et
#      deuxièmes naissances par âge. Les aînés partis du foyer font passer
#      pour enfant unique des familles de deux ; ils sont plus nombreux là où
#      les enfants sont venus tôt, donc dans les départements peu tendus :
#      le biais joue contre l'hypothèse.
#  Modèles : probabilité linéaire pondérée (fixest) ; erreurs-types par
#  canton-ou-ville (§2) ou par département (§3, exposition départementale).
#  Sortie : Output/report_naissances_age.csv
# ============================================================================

suppressPackageStartupMessages(library(fixest))
setFixest_notes(FALSE)

ANS <- c("2014", "2019", "2023")
AGES <- c("15-24", "25-29", "30-34", "35-39", "40-49")
COM_NIV <- c("Commune non decoupee en IRIS", "Moins de 20 000 hab.", "20 000 a 99 999 hab.",
             "100 000 hab. ou plus", "Petite couronne", "Paris")
IDF <- c("75", "77", "78", "91", "92", "93", "94", "95")

d <- map_dfr(ANS, ~ readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", .x, ".rds")))) %>%
  filter(metrodom == "M", !is.na(pieces), !is.na(diplome4)) %>%
  mutate(cantville = sub(" .*", "", hh),
         sans_place = as.integer(place != PLACE[1]),
         age5 = factor(cut(age_femme, c(14, 24, 29, 34, 39, 49), labels = AGES), levels = AGES),
         statut = factor(case_when(stocd == "10" ~ "Proprietaire", stocd == "22" ~ "Locataire HLM",
                                   stocd %in% c("21", "23") ~ "Locataire prive", TRUE ~ "Loge gratuitement"),
                         levels = c("Locataire prive", "Locataire HLM", "Proprietaire", "Loge gratuitement")),
         cs6 = if_else(cs %in% as.character(1:6), cs, "Sans"),
         demenage = iran != "1",
         com_cl = factor(case_when(commune == "75056" ~ "Paris",
                                   dept %in% c("92", "93", "94") ~ "Petite couronne",
                                   is.na(pop_commune) ~ "Commune non decoupee en IRIS",
                                   pop_commune < 20000 ~ "Moins de 20 000 hab.",
                                   pop_commune < 100000 ~ "20 000 a 99 999 hab.",
                                   TRUE ~ "100 000 hab. ou plus"), levels = COM_NIV),
         tact_conj = coalesce(tact_conj, "Inconnu"))
sans_enf <- filter(d, nb_enf_avant == 0)
pond <- function(x, w) 100 * sum(x * w) / sum(w)
coefs <- function(m, motif) {
  ct <- as.data.frame(coeftable(m))
  tibble(terme = rownames(ct), effet_pts = 100 * ct[, 1], se = 100 * ct[, 2], p = ct[, 4]) %>%
    filter(grepl(motif, terme))
}

# ── §1 Taux de première naissance par âge et place ─────────────────────────
taux_age <- sans_enf %>% group_by(annee, age5, sans_place) %>%
  summarise(n = n(), taux_pct = pond(naiss01, poids), .groups = "drop")
cat("§1 Taux de première naissance (%), couples sans enfant :\n")
print(as.data.frame(taux_age %>%
  transmute(age5, place = if_else(sans_place == 1, "sans place", "avec place"), annee, t = round(taux_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = t, names_prefix = "RP") %>%
  mutate(evol_2014_2023_pct = round(100 * (RP2023 / RP2014 - 1)))), row.names = FALSE)

# ── §2 Effet de l'absence de place, par âge ────────────────────────────────
CTRL <- "diplome4 + tact + tact_conj + cs6 + statut + demenage + com_cl"
CHAMPS <- list("Tous les couples sans enfant" = function(x) x,
               "Installes depuis 2 ans ou plus" = function(x) filter(x, anemr != "00"))
par_age <- function(x, fe) {
  m <- feols(as.formula(paste("naiss01 ~ i(age5, sans_place) +", CTRL, "|", fe)), data = x,
             weights = ~poids, cluster = ~cantville)
  ref <- x %>% filter(sans_place == 0) %>% group_by(age5) %>%
    summarise(taux_avec_place_pct = pond(naiss01, poids), .groups = "drop")
  coefs(m, "^age5::") %>%
    mutate(age5 = sub("^age5::(.*):sans_place$", "\\1", terme)) %>%
    left_join(ref %>% mutate(age5 = as.character(age5)), by = "age5") %>%
    mutate(ecart_relatif_pct = 100 * effet_pts / taux_avec_place_pct, n = nobs(m))
}
effets_age <- bind_rows(
  map_dfr(ANS, function(an) imap_dfr(CHAMPS, ~ par_age(.x(filter(sans_enf, annee == an)), "age_femme + dept") %>%
    mutate(annee = an, champ = .y, .before = 1))),
  imap_dfr(CHAMPS, ~ par_age(.x(sans_enf), "age_femme^annee + dept^annee") %>%
    mutate(annee = "2014-2023", champ = .y, .before = 1)))
cat("\n§2 Absence de place et première naissance, par âge : points (en % du taux avec place) :\n")
print(as.data.frame(effets_age %>%
  transmute(champ, age5, annee, lib = sprintf("%.1f (%.0f %%)%s", effet_pts, ecart_relatif_pct,
                                              if_else(p < 0.05, "", " ns"))) %>%
  pivot_wider(names_from = annee, values_from = lib)), row.names = FALSE)

# ── §3 Bilan en fin de vie féconde, par département ────────────────────────
tension <- d %>% filter(annee == "2014", nb_enf_avant == 0, age_femme >= 25, age_femme <= 34) %>%
  group_by(dept) %>% summarise(tension_2014 = pond(sans_place, poids), .groups = "drop")
cat("\nTension 2014 (part des couples sans enfant de 25-34 ans sans place), par département :\n")
print(summary(tension$tension_2014))

d23 <- d %>% filter(annee == "2023") %>% inner_join(tension, by = "dept") %>%
  mutate(tension_10 = tension_2014 / 10, sans_enfant = as.integer(n_enf == 0))
CTRL3 <- "diplome4 + tact + tact_conj + cs6"
ISSUES <- list(
  "Sans enfant au foyer, femme de 40-44 ans" =
    list(f = "sans_enfant", x = function(x) filter(x, age_femme >= 40, age_femme <= 44)),
  "Enfants au foyer, femme de 40-44 ans" =
    list(f = "n_enf", x = function(x) filter(x, age_femme >= 40, age_femme <= 44)),
  "Premiere naissance, femme de 25-34 ans sans enfant" =
    list(f = "naiss01", x = function(x) filter(x, nb_enf_avant == 0, age_femme >= 25, age_femme <= 34)),
  "Premiere naissance, femme de 35-44 ans sans enfant" =
    list(f = "naiss01", x = function(x) filter(x, nb_enf_avant == 0, age_femme >= 35, age_femme <= 44)),
  "Age de la mere a la premiere naissance" =
    list(f = "age_femme", x = function(x) filter(x, nb_enf_avant == 0, naiss01 == 1)))
SPECS3 <- list("Controles individuels" = CTRL3,
               "Et taille de commune" = paste(CTRL3, "+ com_cl"),
               "Hors Ile-de-France" = CTRL3)
fin_vie <- imap_dfr(ISSUES, function(iss, lib) imap_dfr(SPECS3, function(ctrl, sp) {
  x <- iss$x(d23)
  if (sp == "Hors Ile-de-France") x <- filter(x, !dept %in% IDF)
  fe <- if (iss$f == "age_femme") "" else "| age_femme"
  m <- feols(as.formula(paste(iss$f, "~ tension_10 +", ctrl, fe)), data = x,
             weights = ~poids, cluster = ~dept)
  ct <- coeftable(m)["tension_10", ]
  tibble(issue = lib, specification = sp, effet_10pts = unname(ct[1]), se = unname(ct[2]), p = unname(ct[4]),
         moyenne = weighted.mean(x[[iss$f]], x$poids), n = nobs(m))
}))
cat("\n§3 Effet de 10 points de tension 2014 sur la situation en 2023 :\n")
print(as.data.frame(fin_vie %>% mutate(across(where(is.double), ~ signif(.x, 3)))), row.names = FALSE)

# ── §4 Ordre de grandeur du canal de la mobilité ───────────────────────────
f53 <- "Output/recensement_trois_vagues.csv"
stopifnot(file.exists(f53))
recul_mob <- read_csv(f53, show_col_types = FALSE) %>%
  filter(bloc == "B2 Ecart avec 2014", groupe == "Sans enfant, pas de place", terme == "annee::2023") %>%
  pull(effet_pts)
flux <- sans_enf %>% filter(annee %in% c("2014", "2023")) %>%
  mutate(recent = anemr == "00") %>% group_by(annee) %>%
  summarise(part_sans_place = mean(sans_place * poids) / mean(poids),
            taux_recents_avec_place = pond(naiss01[recent & sans_place == 0], poids[recent & sans_place == 0]),
            taux_installes_sans_place = pond(naiss01[!recent & sans_place == 1], poids[!recent & sans_place == 1]),
            taux_ensemble = pond(naiss01, poids), .groups = "drop")
canal <- tibble(
  part_sans_place_2023_pct = 100 * flux$part_sans_place[flux$annee == "2023"],
  recul_mobilite_pts = recul_mob,
  gain_naissance_pts = flux$taux_recents_avec_place[flux$annee == "2014"] - flux$taux_installes_sans_place[flux$annee == "2014"],
  recul_taux_1re_naissance_pts = flux$taux_ensemble[flux$annee == "2014"] - flux$taux_ensemble[flux$annee == "2023"]) %>%
  mutate(effet_canal_pts = part_sans_place_2023_pct / 100 * (-recul_mobilite_pts) / 100 * gain_naissance_pts,
         part_du_recul_pct = 100 * effet_canal_pts / recul_taux_1re_naissance_pts)
cat("\n§4 Canal de la mobilité, borne haute :\n")
print(as.data.frame(canal %>% mutate(across(everything(), ~ round(.x, 2)))), row.names = FALSE)

# ── §5 Premier enfant plus tardif, moins de suivants ? ─────────────────────
second_age <- d %>% filter(nb_enf_avant == 1) %>% group_by(annee, age5) %>%
  summarise(n = n(), taux_2e_pct = pond(naiss01, poids), .groups = "drop")
cat("\n§5a Deuxième naissance chez les couples qui ont un enfant (%), selon l'âge de la femme :\n")
print(as.data.frame(second_age %>% transmute(age5, annee, t = round(taux_2e_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = t, names_prefix = "RP")), row.names = FALSE)
meres <- d %>% filter(age_femme >= 40, age_femme <= 44, n_enf >= 1) %>% group_by(annee) %>%
  summarise(un_enfant_pct = pond(n_enf == 1, poids), trois_et_plus_pct = pond(n_enf >= 3, poids), .groups = "drop")
cat("\nMères de 40-44 ans en couple : part avec un seul enfant au foyer, avec trois et plus (%) :\n")
print(as.data.frame(meres %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)

d23 <- d23 %>% mutate(un_enfant = as.integer(n_enf == 1), trois_plus = as.integer(n_enf >= 3))
ISSUES5 <- list(
  "Un seul enfant au foyer, meres de 40-44 ans" =
    list(f = "un_enfant", x = function(x) filter(x, age_femme >= 40, age_femme <= 44, n_enf >= 1)),
  "Trois enfants ou plus au foyer, meres de 40-44 ans" =
    list(f = "trois_plus", x = function(x) filter(x, age_femme >= 40, age_femme <= 44, n_enf >= 1)),
  "Deuxieme naissance, un enfant, femme de 25-34 ans" =
    list(f = "naiss01", x = function(x) filter(x, nb_enf_avant == 1, age_femme >= 25, age_femme <= 34)),
  "Deuxieme naissance, un enfant, femme de 35-44 ans" =
    list(f = "naiss01", x = function(x) filter(x, nb_enf_avant == 1, age_femme >= 35, age_femme <= 44)))
taille_fam <- imap_dfr(ISSUES5, function(iss, lib) imap_dfr(SPECS3, function(ctrl, sp) {
  x <- iss$x(d23)
  if (sp == "Hors Ile-de-France") x <- filter(x, !dept %in% IDF)
  m <- feols(as.formula(paste(iss$f, "~ tension_10 +", ctrl, "| age_femme")), data = x,
             weights = ~poids, cluster = ~dept)
  ct <- coeftable(m)["tension_10", ]
  tibble(issue = lib, specification = sp, effet_10pts = unname(ct[1]), se = unname(ct[2]), p = unname(ct[4]),
         moyenne = weighted.mean(x[[iss$f]], x$poids), n = nobs(m))
}))
cat("\n§5b Effet de 10 points de tension 2014 sur la taille des familles en 2023 :\n")
print(as.data.frame(taille_fam %>% mutate(across(where(is.double), ~ signif(.x, 3)))), row.names = FALSE)

ecrire(bind_rows(taux_age %>% mutate(bloc = "Taux par age et place", age5 = as.character(age5), .before = 1),
                 effets_age %>% mutate(bloc = "Effet de l'absence de place par age", .before = 1),
                 tension %>% mutate(bloc = "Tension 2014 par departement", .before = 1),
                 fin_vie %>% mutate(bloc = "Fin de vie feconde en 2023", .before = 1),
                 canal %>% mutate(bloc = "Canal de la mobilite", .before = 1),
                 second_age %>% mutate(bloc = "Deuxieme naissance par age", age5 = as.character(age5), .before = 1),
                 meres %>% mutate(bloc = "Meres de 40-44 ans, taille de famille", .before = 1),
                 taille_fam %>% mutate(bloc = "Taille des familles en 2023", .before = 1)),
       "Output/report_naissances_age.csv")
})

bilan_final()
