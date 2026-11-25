"""Assemble les trois fichiers compacts (un par étude) à partir des scripts de R/.

Usage (depuis la racine du projet) :  python "R compact/assembler_compacts.py"

Chaque script d'origine devient une SECTION du fichier compact : son code est
repris tel quel (en-tête compris), sans les `source("R/00_*.R")`, chargés une
fois en tête de fichier. Une section s'exécute dans son propre environnement,
comme un `Rscript` séparé : les objets d'une section ne débordent pas sur la
suivante. Les parties qu'un script empruntait à un autre (`source()` ou
`readLines()` + `eval()`) deviennent des BLOCS partagés, appelés là où le script
d'origine les chargeait. À relancer après toute modification d'un script de R/.
"""
import re
from pathlib import Path

RACINE = Path(__file__).resolve().parent.parent
R = RACINE / "R"
SORTIE = RACINE / "R compact"

SOCLE = re.compile(r'^\s*source\("R/00_(config|utils|prepa_fecondite|norme_peuplement)\.R"\)\s*(#.*)?$')


def lire(script):
    return (R / script).read_text(encoding="utf-8").replace("\r\n", "\n").split("\n")


def nettoyer(lignes, remplacements=()):
    """Retire les source() du socle ; applique les remplacements (motif -> texte), chacun une seule fois."""
    out = []
    faits = {m: 0 for m, _ in remplacements}
    for l in lignes:
        if l.strip() == 'source("R/00_prepa_fecondite.R"); activer_cache_prepa()':
            out.append("activer_cache_prepa()   # (le socle est chargé en tête du fichier)")
            continue
        if SOCLE.match(l):
            continue
        remplace = False
        for motif, texte in remplacements:
            if re.search(motif, l):
                out.append(texte)
                faits[motif] += 1
                remplace = True
                break
        if not remplace:
            out.append(l)
    for motif, n in faits.items():
        assert n == 1, f"remplacement {motif!r} appliqué {n} fois"
    while out and not out[-1].strip():
        out.pop()
    return out


def couper(lignes, motif):
    """Index de la première ligne qui correspond au motif."""
    for i, l in enumerate(lignes):
        if re.search(motif, l):
            return i
    raise ValueError(motif)


def ecrits(lignes):
    """Fichiers de Output/ écrits par le code (ecrire, write_csv, ggsave, saveRDS, png)."""
    noms = []
    for l in lignes:
        if l.lstrip().startswith("#"):
            continue
        if re.search(r"ecrire\(|write_csv|ggsave|saveRDS|png\(|write\.csv", l):
            noms += re.findall(r'"Output/([^"]+\.(?:csv|png|rds))"', l)
    vus = []
    for n in noms:
        if n not in vus:
            vus.append(n)
    return vus


BARRE = "# " + "═" * 76


def bloc_r(nom, lignes, doc):
    return ([BARRE, f"#  Bloc partagé {nom}", *[f"#  {d}" for d in doc], BARRE,
             f"{nom} <- bloc({{"] + lignes + ["})", ""])


def section_r(s, lignes):
    per = s.get("periode")
    per_txt = {"SRCV": "selon PERIODES_SRCV (2014-2025 par défaut ; 2006 en option : 8 vagues, base 2010)",
               None: "sans objet",
               2006: "2006, défaut de 00_config.R (8 vagues, base 2010)",
               2014: "2014 (vagues 2014-2025)"}[per]
    tete = [BARRE,
            f"#  {s['id']} · {s['titre']}",
            f"#  Script d'origine : R/{s['script']}" + (f" (et R/{s['aussi']})" if s.get("aussi") else ""),
            f"#  Période SRCV : {per_txt}"]
    for i, n in enumerate(s["note"]):
        tete.append(("#  Rôle : " if i == 0 else "#         ") + n)
    sorties = s.get("sorties") or ecrits(lignes)
    if sorties:
        tete.append("#  Écrit dans Output/ : " + ", ".join(sorties[:8]) + (" …" if len(sorties) > 8 else ""))
    tete.append(BARRE)
    assert '"' not in s["titre"] and "\\" not in s["titre"], s["titre"]
    args = [f'"{s["id"]}"', f'"{s["titre"]}"']
    if per is not None:
        args.append(f'periode = "{per}"' if isinstance(per, str) else f"periode = {per}")
    if s.get("isole") is False:
        args.append("isole = FALSE")
    entete = "section(" + ", ".join(args) + ", {"
    return tete + [entete] + lignes + ["})", ""]


# ── Moteur commun, recopié en tête de chaque fichier ────────────────────────
MOTEUR = r'''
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
'''


def assembler(fichier, tete, blocs, sections):
    lignes = tete.strip("\n").split("\n") + MOTEUR.split("\n")
    # Sommaire
    som = ["", "# ── Sommaire ───────────────────────────────────────────────────────────────"]
    for s in sections:
        per = s.get("periode")
        per_txt = "" if per is None else f"  [période {per}]"
        som.append(f"#  {s['id']}  {s['titre']}  (R/{s['script']}){per_txt}")
    lignes = lignes[:len(tete.strip(chr(10)).split(chr(10)))] + som + lignes[len(tete.strip(chr(10)).split(chr(10))):]
    lignes += ["", "# " + "─" * 76, "#  BLOCS PARTAGÉS", "# " + "─" * 76, ""]
    for nom, (code, doc) in blocs.items():
        lignes += bloc_r(nom, code, doc)
    lignes += ["", "# " + "─" * 76, "#  SECTIONS", "# " + "─" * 76, ""]
    for s in sections:
        lignes += section_r(s, s["code"])
    lignes += ["bilan_final()", ""]
    (SORTIE / fichier).write_text("\n".join(lignes), encoding="utf-8", newline="\n")
    print(f"Écrit : R compact/{fichier} ({len(lignes)} lignes, {len(sections)} sections)")


# ════════════════════════════════════════════════════════════════════════════
#  1. LOGEMENT ET NATALITÉ
# ════════════════════════════════════════════════════════════════════════════
def logement():
    l28 = nettoyer(lire("28_robustesse_naissance_fpr.R"))
    i28 = couper(l28, r"^resultats <- imap_dfr")
    blocs = {"bloc_28_variantes": (l28[:i28], [
        "Script 28 jusqu'à la ré-estimation : variantes de la naissance, modèles et",
        "décomposition sous une variante. Utilisé par L05 (script 28) et L06 (script 52)."])}
    S = []

    def sec(id_, script, titre, periode, note, code=None, **kw):
        S.append(dict(id=id_, script=script, titre=titre, periode=periode, note=note,
                      code=code if code is not None else nettoyer(lire(script)), **kw))

    sec("L01", "47_reponderation_2022_2023.R", "Repondération des vagues 2022 et 2023", 2006,
        ["Poids corrigés des ménages avec nouveau-né (anomalie de pondération des vagues",
         "2022-2023), relus par L05 et L24. Article : poids 2022-2023 recalés."])
    sec("L02", "06_panel.R", "Panel FPR 2022-2025 : logement en t, naissance en t+1", None,
        ["Fichier du panel, relu par L07 (coupe contre panel)."])
    sec("L03", "23_surface_parite_decomposition.R", "Surface, rang et statut ; décomposition de la baisse", "SRCV",
        ["Article : effets de la surface, du coût au m² et du niveau de vie (tab:surface), statuts,",
         "décomposition de la baisse, surface linéaire (tab:decompo). Bilan 3.3.",
         "Le canal « âge des couples » (poids_relatif_canaux) sert à la décomposition SRCV du fichier 3."])
    sec("L04", "30_seuil_surface.R", "Seuil de surface : tranches et point de rupture", "SRCV",
        ["Article : surface en tranches (tab:seuil), décomposition en tranches (tab:decompo).",
         "seuil_surface_decomposition sert à la décomposition SRCV du fichier 3."])
    sec("L05", "28_robustesse_naissance_fpr.R", "Robustesse : la mesure de la naissance dans les vagues FPR", "SRCV",
        ["Article, annexe : robustesse à la mesure de la naissance (tab:fpr)."],
        code=["bloc_28_variantes()   # variantes, modèles et décomposition (bloc partagé avec L06)"] + l28[i28:])
    sec("L06", "52_robustesse_zeat.R", "Robustesse : la ZEAT non renseignée de 2014", 2014,
        ["Article : robustesse à la ZEAT manquante en 2014 (sans ZEAT, ZEAT imputée par le panel)."],
        code=nettoyer(lire("52_robustesse_zeat.R"), [
            (r'^lignes <- readLines\("R/28_robustesse_naissance_fpr\.R"', "bloc_28_variantes()   # début du script 28"),
            (r'^eval\(parse\(text = lignes\[1:\(grep\("\^resultats', "# (fin de l'emprunt au script 28)")]))
    sec("L07", "29_coupe_vs_panel.R", "Coupe contre panel : le test décisif", "SRCV",
        ["Article : coupe et panel, naissance contemporaine et suivante (tab:panel). Lit le panel de L02."])
    sec("L08", "43_panel_horizon_long.R", "Panel à horizon long : contrainte ou choix", 2014,
        ["Article : naissances des années suivantes sur les mêmes couples (tab:horizon).",
         "Le fichier des couples (panel_horizon_long_couples) est relu par L09."])
    sec("L09", "44_norme_peuplement.R", "Norme de peuplement : la place pour un enfant de plus", "SRCV",
        ["Article : place pour un enfant de plus (tab:pieces). Bilan 3.3-3.4. Après L08."])
    sec("L10", "45_bootstrap_decomposition.R", "Intervalles de confiance de la décomposition (bootstrap)", 2014,
        ["Article : intervalles de la décomposition (tab:decompo). 500 tirages, ceux de l'article (le script",
         "d'origine en prend 300 si SRCV_BOOT n'est pas posé) ; graines fixées, résultats identiques.",
         "Exécutée dans l'environnement global (calcul parallèle), nettoyé ensuite."],
        isole=False,
        code=['if (Sys.getenv("SRCV_BOOT") == "") Sys.setenv(SRCV_BOOT = "500")   # 500 tirages : ceux de l\'article']
        + nettoyer(lire("45_bootstrap_decomposition.R")))
    sec("L11", "46_ordre_evenements.R", "Qui vient en premier : le déménagement ou la naissance ?", "SRCV",
        ["Article et bilan 3.4 : contrainte ou choix (ordre des événements)."])
    sec("L12", "36_robustesse_urbain_age_conjoint.R", "Robustesse : urbanisation et âge du conjoint", "SRCV",
        ["Article : robustesse du modèle principal."])
    sec("L13", "32_tests_modele_olg.R", "Tests des prédictions du modèle à générations imbriquées", "SRCV",
        ["Article : niveau de vie sans puis avec la surface (tab:revenu), deux régions (tab:geo),",
         "sensibilité par tercile (P5). Note de modélisation."])
    sec("L14", "33_composition_geographique.R", "Un effet de composition géographique ?", 2006,
        ["Bilan : le modèle et ses prédictions (composition géographique)."])
    sec("L15", "24_patrimoine_financier_controle.R", "Le patrimoine financier comme contrôle", 2006,
        ["Robustesse du modèle (étude et article)."])
    sec("L16", "26_dvf_zeat.R", "Indice de prix DVF+ par ZEAT", None,
        ["Signal de marché relu par L17, L24 et L25. ⚠️ Ne garde que les ventes à un seul lot :",
         "écarte presque toutes les maisons et les appartements vendus avec cave ou parking (à reprendre)."])
    sec("L17", "27_robustesse_typlog_dvf.R", "Robustesse : maison ou appartement, indice DVF+", "SRCV",
        ["Robustesse du modèle (type de logement, prix de marché)."])
    sec("L18", "31_graphiques_logement_par_age.R", "Graphiques des conditions de logement par âge", None,
        ["Article : évolution des surfaces par âge et par taille d'unité urbaine (fig:age, fig:age_densite).",
         "Bilan 3.2."])
    sec("L19", "37_fig_sous60_tous_menages.R", "Ménages logés dans moins de 60 m²", None,
        ["Figure de la note de synthèse."])
    sec("L20", "35_age_acces_logement.R", "Le logement retarde-t-il les naissances ?", 2006,
        ["Bilan : âge d'accès au logement et report des naissances."])
    sec("L21", "48_recensement_extraction.R", "Recensement : extraction des couples féconds", None,
        ["Caches Data/recensement/_extrait/couples_RP2014|2019|2023.rds, utilisés aussi par les",
         "fichiers 2 (offre d'accueil) et 3 (vie en couple, décomposition)."])
    sec("L22", "49_recensement_tests.R", "Recensement : les résultats SRCV à l'épreuve (2019, 2023)", None,
        ["Article, annexe C : place pour un enfant, surface, ancienneté, taille de commune."])
    sec("L23", "53_recensement_trois_vagues.R", "Recensement sur trois millésimes (2014, 2019, 2023)", None,
        ["Article : annexe C sur trois millésimes ; bilan 3.5. Relu par L25 et L26."])
    sec("L24", "51_fluidite_residentielle.R", "Fluidité résidentielle", 2006,
        ["Bilan 3.6, diaporama (fluidité résidentielle)."])
    sec("L25", "54_credit_marche_fluidite.R", "Crédit, marché et capacité d'achat", 2006,
        ["Bilan 3.6, diaporama."])
    sec("L26", "55_report_naissances_age.R", "Naissances repoussées ou perdues : le manque de place selon l'âge", None,
        ["Bilan 3.6, diaporama (report des naissances)."])

    tete = '''# ============================================================================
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
# ============================================================================'''
    assembler("1_logement.R", tete, blocs, S)


# ════════════════════════════════════════════════════════════════════════════
#  2. POLITIQUES FAMILIALES ET NATALITÉ
# ════════════════════════════════════════════════════════════════════════════
def bloc_38(l38):
    ia = couper(l38, r"^# Gain moyen par vague")
    ib = couper(l38, r"^# ── §2 Modèle")
    return l38[:ia], l38[ia:ib], l38[ib:]


def politique_familiale():
    l38 = nettoyer(lire("38_politique_familiale.R"))
    a38, b38, c38 = bloc_38(l38)
    prep57 = nettoyer(lire("57_erfs_preparation.R"))
    panel61 = nettoyer(lire("61_erfs_panel.R"))
    l60 = nettoyer(lire("60_erfs_qf_prestations.R"), [
        (r'^source\("R/57_erfs_preparation\.R"\)', "bloc_57_preparation()   # df, sim, ligne(), simuler()")])
    blocs = {
        "bloc_38_donnees": (a38, ["Script 38, §0-§1 : couples SRCV, âge des enfants, simulation OpenFisca (cache).",
                                  "Utilisé par P01 (script 38) et P03 (script 50)."]),
        "bloc_38_gain_moyen": (b38, ["Script 38, gain moyen par vague et par rang (fin du §1). Utilisé par P01."]),
        "bloc_57_preparation": (prep57, ["Script 57_erfs_preparation : couples de l'ERFS, contrôles, gain d'un enfant",
                                         "simulé par OpenFisca (cache). Utilisé par P06, P09 à P13."]),
        "bloc_61_panel": (panel61, ["Script 61_erfs_panel : couples suivis de N à N+1. Utilisé par P10 et P12."]),
        "bloc_60_qf_prestations": (l60, ["Script 60 en entier (prestations ou quotient familial). Utilisé par P09",
                                         "et, comme dans le script d'origine, par P12 (script 63)."]),
    }
    S = []

    def sec(id_, script, titre, periode, note, code=None, **kw):
        S.append(dict(id=id_, script=script, titre=titre, periode=periode, note=note,
                      code=code if code is not None else nettoyer(lire(script)), **kw))

    sec("P01", "38_politique_familiale.R", "Politique familiale dans SRCV : gain d'un enfant et décomposition", "SRCV",
        ["Synthèse (modèle, instruments, quartiles), diaporama ; décomposition SRCV du fichier 3.",
         "OpenFisca (R/38_gain_enfant_openfisca.py) ne simule que les situations absentes du cache."],
        code=["bloc_38_donnees()      # §0-§1 (bloc partagé avec P03)", "bloc_38_gain_moyen()   # fin du §1"] + c38)
    sec("P02", "40_graphique_pf_quartiles.R", "Graphique : recul du gain d'un enfant par quartile", None,
        ["Synthèse : figure du recul du gain par quartile de niveau de vie. Après P01 (période 2014)."])
    sec("P03", "50_politique_familiale_precision.R", "Affiner l'estimation de l'effet du barème", 2006,
        ["Bilan 3.7 (affiner l'estimation). OpenFisca (R/50_gain_enfant_openfisca.py) si le cache manque."],
        code=nettoyer(lire("50_politique_familiale_precision.R"), [
            (r'^lignes <- readLines\("R/38_politique_familiale\.R"', "bloc_38_donnees()   # début du script 38"),
            (r'^eval\(parse\(text = lignes\[1:\(grep\("# Gain moyen par vague"', "# (fin de l'emprunt au script 38)")]))
    sec("P04", "25_retour_emploi_meres.R", "Le retour à l'emploi des mères (SRCV)", None,
        ["Synthèse : emploi des mères de jeunes enfants selon le diplôme."])
    sec("P05", "56_erfs_extraction.R", "ERFS : extraction des couples féconds, 2005-2023", None,
        ["Data/ERFS/_extrait/couples_ERFS.rds, base de toutes les sections ERFS."])
    sec("P06", "57_erfs_politique_familiale.R", "ERFS : politique familiale et naissances", None,
        ["Note ERFS, bilan 3.7, diaporama, synthèse ; part de la baisse reprise par la décomposition",
         "du fichier 3. OpenFisca (R/57_gain_enfant_erfs.py, ~80 min) seulement si le cache manque."],
        aussi="57_erfs_preparation.R",
        code=nettoyer(lire("57_erfs_politique_familiale.R"), [
            (r'^source\("R/57_erfs_preparation\.R"\)', "bloc_57_preparation()   # §0 Données et §1 simulation OpenFisca")]))
    sec("P07", "58_graphique_erfs_evenement.R", "ERFS : graphique de l'étude d'événement", None,
        ["Note ERFS et diaporama."])
    sec("P08", "59_erfs_plafonds_paje.R", "ERFS : autour des plafonds de la PAJE", None,
        ["Note ERFS, bilan 3.7, diaporama. Paramètres OpenFisca (R/59_plafonds_paje.py) si absents."])
    sec("P09", "60_erfs_qf_prestations.R", "ERFS : prestations ou quotient familial", None,
        ["Note ERFS, bilan 3.7, diaporama, synthèse. OpenFisca (R/60_gain_vie_enfant.py) si le cache manque."],
        code=["bloc_60_qf_prestations()   # le script 60 (bloc partagé avec P12)"], sorties=ecrits(l60))
    sec("P10", "61_erfs_emploi_couple.R", "ERFS : emploi des conjoints et naissance de l'année suivante", None,
        ["Note ERFS, bilan 3.7, diaporama (emploi des femmes), synthèse."], aussi="61_erfs_panel.R",
        code=nettoyer(lire("61_erfs_emploi_couple.R"), [
            (r'^source\("R/57_erfs_preparation\.R"\)', "bloc_57_preparation()   # df : couples de l'ERFS, contrôles, gains"),
            (r'^source\("R/61_erfs_panel\.R"\)', "bloc_61_panel()         # appariement, panel")]))
    sec("P11", "62_erfs_prepare_2015.R", "ERFS : la réforme du congé parental de 2015", None,
        ["Note ERFS, bilan 3.7, diaporama, synthèse."],
        code=nettoyer(lire("62_erfs_prepare_2015.R"), [
            (r'^source\("R/57_erfs_preparation\.R"\)', "bloc_57_preparation()   # df : couples de l'ERFS, contrôles, gains")]))
    sec("P12", "63_erfs_bareme_verifications.R", "ERFS : trois vérifications de l'effet du barème", None,
        ["Note ERFS, bilan 3.7, diaporama, synthèse. Réexécute le script 60, comme l'original."],
        code=nettoyer(lire("63_erfs_bareme_verifications.R"), [
            (r'^source\("R/60_erfs_qf_prestations\.R"\)', "bloc_60_qf_prestations()   # df (déciles d_nv), d, d23, CTRL, FE, SPECS"),
            (r'^source\("R/61_erfs_panel\.R"\)', "bloc_61_panel()            # panel : couples suivis de N à N+1")]))
    sec("P13", "64_erfs_gain_complet.R", "ERFS : gain complet (RSA, prime d'activité, aides au logement)", None,
        ["Note ERFS, bilan 3.7, diaporama. OpenFisca (R/64_gain_complet_erfs.py) si le cache manque."],
        code=nettoyer(lire("64_erfs_gain_complet.R"), [
            (r'^source\("R/57_erfs_preparation\.R"\)', "bloc_57_preparation()   # df, simuler(), IPC, pond(), deflater()")]))
    sec("P14", "65_accueil_jeune_enfant.R", "Offre d'accueil du jeune enfant et naissances (recensement)", None,
        ["Bilan 3.7, diaporama, synthèse ; part reprise par la décomposition du fichier 3.",
         "Lit les extractions du recensement du fichier 1 (L21) et les données Cnaf."])

    tete = '''# ============================================================================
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
# ============================================================================'''
    assembler("2_politique_familiale.R", tete, blocs, S)


# ════════════════════════════════════════════════════════════════════════════
#  3. VIE EN COUPLE, ÂGE ET DÉCOMPOSITION DE LA BAISSE
# ════════════════════════════════════════════════════════════════════════════
def couple_age():
    l38 = nettoyer(lire("38_politique_familiale.R"))
    a38, b38, _ = bloc_38(l38)
    l70 = nettoyer(lire("70_tension_voisinage.R"))
    i70 = couper(l70, r"^# ── §3")
    blocs = {
        "bloc_38_donnees": (a38, ["Script 38 (fichier 2), §0-§1 : couples SRCV et gain d'un enfant (cache OpenFisca).",
                                  "Utilisé par C08 (script 41)."]),
        "bloc_38_gain_moyen": (b38, ["Script 38, gain moyen par vague (fin du §1). Utilisé par C08."]),
        "bloc_70_geographie": (l70[:i70], ["Script 70, §0-§2 : géographie mixte, couronnes, données de vie en couple",
                                           "et de naissance. Utilisé par C04 (script 70) et C06 (script 72)."]),
    }
    S = []

    def sec(id_, script, titre, periode, note, code=None, **kw):
        S.append(dict(id=id_, script=script, titre=titre, periode=periode, note=note,
                      code=code if code is not None else nettoyer(lire(script)), **kw))

    sec("C01", "34_couple_naissances_individus.R", "Vie en couple et naissances, au niveau des individus (SRCV)", None,
        ["Part du recul de la vie en couple dans la décomposition SRCV (C07)."])
    sec("C02", "66_vie_en_couple_recensement.R", "Vie en couple au recensement ; âge des couples", None,
        ["Bilan 3.1 (la vie en couple recule partout, premier enfant), diaporama, synthèse ;",
         "§2 bis : âge des couples. Relu par C10."])
    sec("C03", "67_vie_en_couple_canton.R", "Vie en couple et tension du logement, au canton-ou-ville", None,
        ["Bilan 3.1, diaporama ; part de la tension dans la décomposition (C10)."])
    sec("C04", "70_tension_voisinage.R", "Tension du logement et voisinage : modèle spatial", None,
        ["Bilan 3.1, diaporama et synthèse : tension, voisinage et prix (zonage A/B/C, interdépendance)."],
        code=["bloc_70_geographie()   # §0-§2 (bloc partagé avec C06)"] + l70[i70:])
    sec("C05", "71_dvf_communes.R", "DVF+ : ventes de logements anciens par commune, 2014-2024", None,
        ["Cache Data/dvf/ventes_logements_2014_2024.rds, relu par C06."])
    sec("C06", "72_prix_voisinage.R", "Prix des logements, vie en couple et premières naissances", None,
        ["Bilan 3.1, diaporama et synthèse : tension, voisinage et prix (indice DVF+)."],
        code=nettoyer(lire("72_prix_voisinage.R"), [
            (r'^lignes <- readLines\("R/70_tension_voisinage\.R"', "bloc_70_geographie()   # §0-§2 du script 70"),
            (r'^eval\(parse\(text = lignes\[1:\(grep\("\^# ── §3"', "# (fin de l'emprunt au script 70)")]))
    sec("C07", "39_graphique_parts_icf.R", "Décomposition SRCV 2014-2025 : graphique des parts", None,
        ["Variante SRCV de la décomposition (synthèse, diaporama, page). Lit les sorties de",
         "L03, L04 (fichier 1), P01 (fichier 2) et C01."])
    sec("C08", "41_decomposition_icf_par_quartile.R", "Décomposition SRCV par quartile de niveau de vie et par diplôme", 2014,
        ["Synthèse, page (variante SRCV par quartile). Gains simulés de P01 (cache)."],
        code=nettoyer(lire("41_decomposition_icf_par_quartile.R"), [
            (r'^lignes <- readLines\("R/38_politique_familiale\.R"', "bloc_38_donnees(); bloc_38_gain_moyen()   # §0-§1 du script 38"),
            (r'^eval\(parse\(text = lignes\[1:\(grep\("§2 Modèle"', "# (fin de l'emprunt au script 38)")]))
    sec("C09", "42_graphique_parts_icf_quartiles.R", "Graphiques de la décomposition SRCV par quartile et diplôme", None,
        ["Synthèse et page (figure par quartile)."])
    sec("C10", "68_decomposition_recensement.R", "Décomposition de référence au recensement, 2014-2023", None,
        ["Bilan 3.1, diaporama, synthèse : la part de chaque facteur, par diplôme (§5) et par",
         "profession (§6). Lit C02, C03, P06 et P14 (fichier 2)."])
    sec("C11", "69_graphique_decomposition_recensement.R", "Graphique de la décomposition de référence", None,
        ["Synthèse, figure 1."])

    tete = '''# ============================================================================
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
# ============================================================================'''
    assembler("3_couple_age.R", tete, blocs, S)


if __name__ == "__main__":
    logement()
    politique_familiale()
    couple_age()
