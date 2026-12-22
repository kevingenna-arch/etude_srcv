# -*- coding: utf-8 -*-
"""
Tableaux propres au document de travail (logement et fécondité), écrits en
LaTeX dans pdf/working_paper/tableaux/ à partir des sorties des scripts R.
Les tableaux communs avec l'article REP sont repris de pdf/article_rep/tableaux/
(engendrés par pdf/article_rep/construire_tableaux.py) ; ceux de SRCV repris
d'octobre sont dans pdf/working_paper/tableaux/srcv_*.tex.

    python pdf/working_paper/construire_tableaux_wp.py   (depuis la racine du projet)

Sources :
  Output/recensement_trois_vagues.csv   script 53 (place, surfaces, communes, mobilité)
  Output/report_naissances_age.csv      script 55 (tension départementale, fin de vie féconde)
  Output/decomposition_recensement.csv  script 68 (décomposition de référence)
  Output/tension_voisinage.csv          script 70 (tension fixe, modèle SLX)
  Output/prix_voisinage.csv             script 72 (prix DVF+, modèle SLX)
  Output/credit_marche_fluidite.csv     script 54 (crédit, marché, capacité d'achat)
  Output/simulation_sans_contrainte.csv script 77 (monde sans effet du logement)
  Output/selection_mise_en_couple.csv   script 78 (couples manquants)
  Output/sexe_des_enfants.csv           script 79 (place selon le sexe des enfants)
"""
import csv
import math
from pathlib import Path

RACINE = Path(__file__).resolve().parents[2]
OUT = RACINE / "Output"
DEST = Path(__file__).resolve().parent / "tableaux"
DEST.mkdir(exist_ok=True)
ANS = ["2014", "2019", "2023"]


def lire(nom):
    with open(OUT / nom, encoding="utf-8") as f:
        return list(csv.DictReader(f))


def num(v):
    try:
        x = float(v)
    except (TypeError, ValueError):
        return None
    return None if math.isnan(x) else x


def fr(x, d=2, signe=False):
    """Nombre à la française : virgule décimale, $-$ pour le moins."""
    if x is None:
        return ""
    s = f"{abs(x):,.{d}f}".replace(",", "\\,").replace(".", "{,}")
    if round(x, d) < 0:
        return "$-$" + s
    return ("+" if signe and round(x, d) > 0 else "") + s


def entier(n):
    return f"{int(round(n)):,}".replace(",", "\\,")


def etoiles(p):
    if p is None:
        return ""
    return ("\\sym{***}" if p < 0.001 else "\\sym{**}" if p < 0.01 else "\\sym{*}" if p < 0.05
            else "\\sym{\\dag}" if p < 0.10 else "")


def ecrire(nom, texte):
    (DEST / nom).write_text(texte, encoding="utf-8")
    print("écrit :", DEST / nom)


def unique(lignes, **cond):
    r = [x for x in lignes if all(x.get(k) == v for k, v in cond.items())]
    if len(r) != 1:
        raise SystemExit(f"{len(r)} lignes pour {cond}")
    return r[0]


ENTETE = "% Engendré par pdf/working_paper/construire_tableaux_wp.py ({src}) : ne pas modifier à la main.\n"
RP = lire("recensement_trois_vagues.csv")

# ── 1. Place pour un enfant de plus : répartition et taux, trois millésimes ──
PLACES = [("Place pour un enfant de plus", "Place pour un enfant de plus"),
          ("Pas de place pour un enfant de plus", "Pas de place"),
          ("Il manque deja une piece", "Il manque déjà une pièce")]
RANGS = [("1er enfant", "Premier enfant"), ("Rang 2 et plus", "Rang 2 et plus")]
t = [ENTETE.format(src="script 53, bloc A1 Place"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\setlength{\\tabcolsep}{3.5pt}\n\\begin{threeparttable}\n",
     "\\caption{Place pour un enfant de plus : répartition des couples, part des logements de moins de 60 m² et taux de naissance, recensements de 2014, 2019 et 2023 (\\%)}\\label{tab:rp_place}\n",
     "\\begin{tabular}{@{}lccccccccc@{}}\n\\toprule\n",
     "& \\multicolumn{3}{c}{2014} & \\multicolumn{3}{c}{2019} & \\multicolumn{3}{c}{2023} \\\\\n",
     "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}\\cmidrule(lr){8-10}\n",
     "& Part & \\shortstack{$<$\\,60 m²} & Taux " * 1 + "& Part & \\shortstack{$<$\\,60 m²} & Taux " * 2 + "\\\\\n\\midrule\n"]
for rg, lib_rg in RANGS:
    t.append(f"\\multicolumn{{10}}{{@{{}}l}}{{\\textit{{{lib_rg}}}}} \\\\\n")
    for code, lib in PLACES:
        cells = []
        for an in ANS:
            x = unique(RP, bloc="A1 Place", annee=an, rang=rg, place=code)
            cells += [fr(num(x["part_pct"]), 1), fr(num(x["part_sous60_pct"]), 1), fr(num(x["taux_pct"]), 1)]
        t.append(f"\\quad {lib} & " + " & ".join(cells) + " \\\\\n")
    eff = []
    for an in ANS:
        xs = [x for x in RP if x["bloc"] == "A1 Place" and x["annee"] == an and x["rang"] == rg]
        eff.append(f"\\multicolumn{{3}}{{c}}{{{entier(sum(num(x['n']) for x in xs))} / {entier(sum(num(x['naissances']) for x in xs))}}}")
    t.append("\\quad Couples / naissances & " + " & ".join(eff) + " \\\\\n\\addlinespace\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\textit{Champ} : couples de la famille principale d'un ménage ordinaire, femme de 15 à 49 ans, France métropolitaine ; effectifs non pondérés.\n"
         "\\item \\textit{Définitions} : place pour un enfant de plus selon la norme de peuplement de l'Insee (section~\\ref{sec:norme}), composition du ménage avant la naissance. Part : répartition pondérée des couples du rang. $<$\\,60 m² : part des couples de la situation logés dans moins de 60 m². Taux : part des couples ayant un enfant de moins d'un an au recensement.\n"
         "\\item \\textit{Lecture} : en 2023, 20,9\\,\\% des couples sans enfant n'ont pas la place d'un enfant ; 89,5\\,\\% d'entre eux vivent dans moins de 60 m², et 5,8\\,\\% ont eu un premier enfant dans l'année.\n"
         "\\item \\textit{Source} : Insee, recensements de la population, fichiers détail ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_rp_place.tex", "".join(t))

# ── 2. Répartition des couples par tranche de surface ─────────────────────
SURF = [("Moins de 30 m2", "Moins de 30 m²"), ("30 a 39 m2", "30 à 39 m²"), ("40 a 59 m2", "40 à 59 m²"),
        ("60 a 79 m2", "60 à 79 m²"), ("80 a 99 m2", "80 à 99 m²"), ("100 a 119 m2", "100 à 119 m²"),
        ("120 m2 ou plus", "120 m² ou plus")]
t = [ENTETE.format(src="script 53, bloc A1 Surface"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\begin{threeparttable}\n",
     "\\caption{Répartition des couples par tranche de surface du logement, recensements de 2014, 2019 et 2023 (\\%)}\\label{tab:rp_surface}\n",
     "\\begin{tabular}{@{}lcccccc@{}}\n\\toprule\n",
     "& \\multicolumn{3}{c}{Premier enfant} & \\multicolumn{3}{c}{Rang 2 et plus} \\\\\n",
     "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}\n& 2014 & 2019 & 2023 & 2014 & 2019 & 2023 \\\\\n\\midrule\n"]
for code, lib in SURF:
    cells = [fr(num(unique(RP, bloc="A1 Surface", annee=an, rang=rg, surf_cl=code)["part_pct"]), 1)
             for rg, _ in RANGS for an in ANS]
    t.append(f"{lib} & " + " & ".join(cells) + " \\\\\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\textit{Champ et source} : voir tableau~\\ref{tab:rp_place}. Répartition pondérée des couples du rang entre les tranches ; les taux de naissance par tranche figurent au graphique~\\ref{fig:rp_surface}.\n"
         "\\item \\textit{Lecture} : en 2023, 23,0\\,\\% des couples sans enfant vivent dans un logement de 40 à 59 m².\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_rp_surface.tex", "".join(t))

# ── 3. Taille de la commune, sans puis avec contrôle de la place ────────────
COM = [("Moins de 20 000 hab.", "Moins de 20\\,000 hab."), ("20 000 a 99 999 hab.", "20\\,000 à 99\\,999 hab."),
       ("100 000 hab. ou plus", "100\\,000 hab. ou plus"), ("Petite couronne", "Petite couronne"), ("Paris", "Paris")]
COM_DESC = [("Commune non decoupee en IRIS", "Commune non découpée en IRIS")] + COM
SPEC = [("Sans la place", "S"), ("Avec la place", "P")]
t = [ENTETE.format(src="script 53, blocs A4"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\setlength{\\tabcolsep}{3.5pt}\n\\begin{threeparttable}\n",
     "\\caption{Taille de la commune et probabilité de naissance, sans puis avec contrôle de la place pour un enfant de plus (points)}\\label{tab:rp_geo}\n",
     "\\begin{tabular}{@{}lcccccc@{}}\n\\toprule\n",
     "& \\multicolumn{2}{c}{2014} & \\multicolumn{2}{c}{2019} & \\multicolumn{2}{c}{2023} \\\\\n",
     "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}\n",
     "& \\shortstack{Sans\\\\contrôle} & \\shortstack{Place\\\\contrôlée} " * 3 + "\\\\\n\\midrule\n"]
for rg, lib_rg in RANGS:
    t.append(f"\\multicolumn{{7}}{{@{{}}l}}{{\\textit{{{'A' if rg == '1er enfant' else 'B'}. {lib_rg}}} (référence : communes non découpées en IRIS)}} \\\\\n")
    for code, lib in COM + [("placePas de place pour un enfant de plus", "Pas de place")]:
        cells, ses = [], []
        for an in ANS:
            for spec, _ in SPEC:
                terme = code if code.startswith("place") else "com_cl" + code
                r = [x for x in RP if x["bloc"] == "A4 Commune" and x["annee"] == an and x["rang"] == rg
                     and x["specification"] == spec and x["terme"] == terme]
                if r:
                    cells.append(fr(num(r[0]["effet_pts"]), 2) + etoiles(num(r[0]["p"])))
                    ses.append("(" + fr(num(r[0]["se"]), 2) + ")")
                else:
                    cells.append("")
                    ses.append("")
        t.append(f"{lib} & " + " & ".join(cells) + " \\\\\n  & " + " & ".join(ses) + " \\\\\n")
    t.append("\\addlinespace\n")
t.append("\\multicolumn{7}{@{}l}{\\textit{C. Taux de première naissance et part des couples sans enfant sans place (\\%)}} \\\\\n")
t.append("& Taux & Sans place & Taux & Sans place & Taux & Sans place \\\\\n")
for code, lib in COM_DESC:
    cells = []
    for an in ANS:
        x = unique(RP, bloc="A4 Commune, descriptif", annee=an, com_cl=code)
        cells += [fr(num(x["taux_1er_pct"]), 1), fr(num(x["sans_place_1er_pct"]), 1)]
    t.append(f"{lib} & " + " & ".join(cells) + " \\\\\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\sym{***} $p<0{,}001$ ; \\sym{**} $p<0{,}01$ ; \\sym{*} $p<0{,}05$ ; \\sym{\\dag} $p<0{,}10$. Erreurs-types entre parenthèses, regroupées par canton-ou-ville.\n"
         "\\item \\textit{Modèle} : équation~\\eqref{eq:rp_geo} ; probabilité linéaire pondérée, effets fixes d'âge détaillé de la femme, sans effet fixe de département, qui absorberait l'essentiel du contraste entre communes ; contrôles du tableau~\\ref{tab:rp_coupe}. Place contrôlée : ajout de la place pour un enfant de plus (seul l'effet de l'absence de place est reporté ; celui d'une pièce manquante est du même ordre).\n"
         "\\item \\textit{Taille de la commune} : calculée sur le recensement à partir du découpage en IRIS ; Paris et la petite couronne (Hauts-de-Seine, Seine-Saint-Denis, Val-de-Marne) sont classés à part. Sans place : part des couples sans enfant qui n'ont pas la place d'un enfant ou à qui une pièce manque déjà.\n"
         "\\item \\textit{Lecture} : en 2019, à caractéristiques données, la probabilité de première naissance est inférieure de 5,10 points à Paris à celle des petites communes ; à place pour un enfant donnée, l'écart est de $-0{,}15$ point et n'est pas significatif.\n"
         "\\item \\textit{Source} : Insee, recensements de la population ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_rp_geo.tex", "".join(t))

# ── 4. Mobilité résidentielle au recensement ────────────────────────────────
MOB = [("Ensemble", "Ensemble des couples"),
       ("Statut actuel : Locataire prive", "Locataires du parc privé"),
       ("Statut actuel : Locataire HLM", "Locataires HLM"),
       ("Statut actuel : Proprietaire", "Propriétaires"),
       ("Sans enfant : Place pour un enfant de plus", "Sans enfant, place pour un enfant"),
       ("Sans enfant : Pas de place pour un enfant de plus", "Sans enfant, pas de place"),
       ("Sans enfant : Il manque deja une piece", "Sans enfant, il manque une pièce"),
       ("Parents : Place pour un enfant de plus", "Parents, place pour un enfant"),
       ("Parents : Pas de place pour un enfant de plus", "Parents, pas de place"),
       ("Parents : Il manque deja une piece", "Parents, il manque une pièce")]
ECART = [("Ensemble", "Ensemble des couples"), ("Couples sans enfant", "Couples sans enfant"),
         ("Sans enfant, pas de place", "Sans enfant, sans place"), ("Parents", "Parents"),
         ("Parents a qui il manque une piece", "Parents à qui il manque une pièce")]
t = [ENTETE.format(src="script 53, blocs B1 et B2"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\begin{threeparttable}\n",
     "\\caption{Mobilité résidentielle des couples : part des couples qui ont changé de logement depuis un an}\\label{tab:mobilite}\n",
     "\\begin{tabular}{@{}lccc@{}}\n\\toprule\n& 2014 & 2019 & 2023 \\\\\n\\midrule\n",
     "\\multicolumn{4}{@{}l}{\\textit{A. Part des couples mobiles (\\%)}} \\\\\n"]
for code, lib in MOB:
    cells = [fr(num(unique(RP, bloc="B1 Mobilite", annee=an, groupe=code)["mobiles_an_pct"]), 1) for an in ANS]
    t.append(f"{lib} & " + " & ".join(cells) + " \\\\\n")
t.append("\\addlinespace\n\\multicolumn{4}{@{}l}{\\textit{B. Écart avec 2014 à caractéristiques données (points ; entre crochets, en \\% du taux de 2014)}} \\\\\n")
for code, lib in ECART:
    b = [x for x in RP if x["bloc"] == "B2 Ecart avec 2014" and x["groupe"] == code]
    base = num(b[0]["taux_2014_pct"])
    cells, ses = ["réf. : " + fr(base, 1)], [""]
    for an in ["2019", "2023"]:
        x = [y for y in b if y["terme"] == f"annee::{an}"][0]
        e = num(x["effet_pts"])
        cells.append(fr(e, 2) + etoiles(num(x["p"])) + f" [{fr(100 * e / base, 0)}\\,\\%]")
        ses.append("(" + fr(num(x["se"]), 2) + ")")
    t.append(f"{lib} & " + " & ".join(cells) + " \\\\\n  & " + " & ".join(ses) + " \\\\\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\sym{***} $p<0{,}001$ ; \\sym{**} $p<0{,}01$ ; \\sym{*} $p<0{,}05$. Erreurs-types entre parenthèses, regroupées par canton-ou-ville.\n"
         "\\item \\textit{Mobile} : couple qui ne résidait pas dans le même logement un an avant la collecte (indicateur IRAN). Statut d'occupation et place pour un enfant de plus mesurés dans le logement actuel.\n"
         "\\item \\textit{Modèle (panneau B)} : équation~\\eqref{eq:mobilite} ; probabilité linéaire pondérée sur les trois millésimes empilés, indicatrices de millésime (référence 2014), effets fixes d'âge détaillé et de département, diplôme, activité des deux conjoints, catégorie socioprofessionnelle, naissance dans l'année ; nombre d'enfants, sauf pour les couples sans enfant. Sans place : pas de place pour un enfant de plus ou pièce manquante.\n"
         "\\item \\textit{Lecture} : en 2023, à caractéristiques données, la mobilité des couples sans enfant qui n'ont pas la place d'un enfant est inférieure de 4,27 points à celle de 2014, qui était de 34,2\\,\\%.\n"
         "\\item \\textit{Source} : Insee, recensements de la population ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_mobilite.tex", "".join(t))

# ── 5. Tension départementale et fin de vie féconde (script 55) ────────────
R55 = lire("report_naissances_age.csv")
ISSUES = [("Fin de vie feconde en 2023", "Age de la mere a la premiere naissance", "Âge à la première naissance (années)", 3),
          ("Fin de vie feconde en 2023", "Premiere naissance, femme de 25-34 ans sans enfant", "Première naissance, sans enfant, 25-34 ans", 4),
          ("Fin de vie feconde en 2023", "Premiere naissance, femme de 35-44 ans sans enfant", "Première naissance, sans enfant, 35-44 ans", 4),
          ("Taille des familles en 2023", "Deuxieme naissance, un enfant, femme de 25-34 ans", "Deuxième naissance, un enfant, 25-34 ans", 4),
          ("Taille des familles en 2023", "Deuxieme naissance, un enfant, femme de 35-44 ans", "Deuxième naissance, un enfant, 35-44 ans", 4),
          ("Fin de vie feconde en 2023", "Sans enfant au foyer, femme de 40-44 ans", "Sans enfant au foyer, 40-44 ans", 4),
          ("Fin de vie feconde en 2023", "Enfants au foyer, femme de 40-44 ans", "Nombre d'enfants au foyer, 40-44 ans", 3),
          ("Taille des familles en 2023", "Un seul enfant au foyer, meres de 40-44 ans", "Un seul enfant, mères de 40-44 ans", 4),
          ("Taille des familles en 2023", "Trois enfants ou plus au foyer, meres de 40-44 ans", "Trois enfants ou plus, mères de 40-44 ans", 4)]
SPECS = [("Controles individuels", "\\shortstack{Contrôles\\\\individuels}"), ("Et taille de commune", "\\shortstack{+ taille\\\\de commune}"),
         ("Hors Ile-de-France", "\\shortstack{Hors\\\\Île-de-France}")]
t = [ENTETE.format(src="script 55"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\setlength{\\tabcolsep}{4pt}\n\\begin{threeparttable}\n",
     "\\caption{Tension du logement en 2014 et calendrier de la fécondité en 2023, par département : effet de dix points de tension}\\label{tab:tension_dept}\n",
     "\\begin{tabular}{@{}lcccc@{}}\n\\toprule\n",
     "& Moyenne & " + " & ".join(lib for _, lib in SPECS) + " \\\\\n\\midrule\n"]
for bloc, issue, lib, d in ISSUES:
    xs = {s: unique(R55, bloc=bloc, issue=issue, specification=s) for s, _ in SPECS}
    moy = num(xs["Controles individuels"]["moyenne"])
    echelle = 1 if d == 3 else 100        # proportions en points de pourcentage
    cells = [fr(moy * echelle, 1 if d == 3 else 1)]
    ses = [""]
    for s, _ in SPECS:
        e, se, p = num(xs[s]["effet_10pts"]) * echelle, num(xs[s]["se"]) * echelle, num(xs[s]["p"])
        cells.append(fr(e, 3 if d == 3 else 2) + etoiles(p))
        ses.append("(" + fr(se, 3 if d == 3 else 2) + ")")
    t.append(f"{lib} & " + " & ".join(cells) + " \\\\\n  & " + " & ".join(ses) + " \\\\\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\sym{***} $p<0{,}001$ ; \\sym{**} $p<0{,}01$ ; \\sym{*} $p<0{,}05$ ; \\sym{\\dag} $p<0{,}10$. Erreurs-types entre parenthèses, regroupées par département.\n"
         "\\item \\textit{Tension} : part des couples sans enfant de 25 à 34 ans qui n'ont pas la place d'un enfant de plus, par département, au recensement de 2014 (médiane 14\\,\\%, Paris 72\\,\\%).\n"
         "\\item \\textit{Modèle} : équation~\\eqref{eq:tension_dept} ; femmes en couple (famille principale) du recensement de 2023, probabilité linéaire pondérée (régression linéaire pour l'âge à la première naissance et le nombre d'enfants) ; contrôles individuels : effets fixes d'âge détaillé (sauf pour l'âge à la naissance), diplôme, activité des deux conjoints, catégorie socioprofessionnelle. Les enfants partis du foyer ne sont pas comptés. Effets en points de pourcentage pour dix points de tension, sauf l'âge (années) et le nombre d'enfants (enfants).\n"
         "\\item \\textit{Lecture} : là où la tension de 2014 était plus forte de dix points, les mères de 2023 avaient leur premier enfant 0,42 an plus tard.\n"
         "\\item \\textit{Source} : Insee, recensements de la population 2014 et 2023 ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_tension_dept.tex", "".join(t))

# ── 6. Décomposition de référence au recensement (script 68) ───────────────
D = lire("decomposition_recensement.csv")
tt = unique(D, bloc="Trois termes")
syn = [x for x in D if x["bloc"] == "Synthese"]
log = {x["variable"]: x for x in D if x["bloc"] == "Logement"}


def ligne_syn(facteur):
    r = [x for x in syn if x["facteur"].strip() == facteur]
    if len(r) != 1:
        raise SystemExit(f"facteur {facteur!r} : {len(r)} lignes")
    return r[0]


def ic(x):
    b, h = num(x.get("bas")), num(x.get("haut"))
    return f"[{fr(b, 1)} ; {fr(h, 1)}]" if b is not None and h is not None else ""


t = [ENTETE.format(src="script 68"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\begin{threeparttable}\n",
     "\\caption{Décomposition du recul des naissances par femme entre les recensements de 2014 et de 2023}\\label{tab:decompo_rp}\n",
     "\\begin{tabular}{@{}lccc@{}}\n\\toprule\n",
     "& \\shortstack{Enfants\\\\par femme} & \\shortstack{Part du\\\\recul (\\%)} & \\shortstack{Fourchette\\\\ou IC à 95\\,\\%} \\\\\n\\midrule\n",
     f"Naissances par femme, 2014 & {fr(num(tt['icf_2014']), 3)} & & \\\\\n",
     f"Naissances par femme, 2023 & {fr(num(tt['icf_2023']), 3)} & & \\\\\n",
     f"Variation & {fr(num(tt['variation']), 3)} & 100 & \\\\\n\\addlinespace\n"]
var = num(tt["variation"])
for terme, lib in [("vie_en_couple", "(1) Recul de la vie en couple, à âge donné"),
                   ("taux_couples", "(2) Natalité des couples, à âge donné"),
                   ("hors_couple", "(3) Natalité hors couple")]:
    v = num(tt[terme])
    t.append(f"{lib} & {fr(v, 3)} & {fr(100 * v / var, 1)} & \\\\\n")
    if terme == "vie_en_couple":
        x = ligne_syn("dont tension immobiliere")
        t.append(f"\\quad dont tension du logement & {fr(-num(x['enfants_par_femme']), 3)} & {fr(num(x['part_pct']), 1)} & {ic(x)} \\\\\n")
t.append("\\addlinespace\n")
t.append("\\multicolumn{4}{@{}l}{\\textit{Terme (2), natalité des couples :}} \\\\\n")
for v, lib in [("Surface (7 tranches)", "\\quad logement : surface seule"), ("Place pour un enfant", "\\quad logement : place pour un enfant seule"),
               ("Statut d'occupation", "\\quad logement : statut d'occupation seul"),
               ("Statut x surface x place", "\\quad \\textbf{logement : statut × surface × place}")]:
    x = log[v]
    t.append(f"{lib} & {fr(num(x['effet']), 3, signe=True)} & {fr(num(x['part_pct']), 1)} & \\\\\n")
for f, lib in [("Politique familiale (bareme)", "\\quad barème de la politique familiale\\tnote{a}"),
               ("Offre d'accueil", "\\quad offre d'accueil du jeune enfant\\tnote{b}"),
               ("Age des couples", "\\quad âge des couples"),
               ("Non explique", "\\quad non expliqué")]:
    x = ligne_syn(f)
    epf = "0" if f == "Age des couples" else fr(-num(x['enfants_par_femme']), 3, signe=True)
    t.append(f"{lib} & {epf} & {fr(num(x['part_pct']), 1)} & {ic(x)} \\\\\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item[a] Effet du barème des prestations familiales et du quotient familial sur la natalité, estimé sur l'enquête Revenus fiscaux et sociaux (ERFS) dans un travail compagnon ; part de la baisse 2014-2023, intervalle de confiance à 95\\,\\%. Avec l'effet estimé sur 2005-2023 : 19,8\\,\\% [$-$4,9 ; 44,4].\n"
         "\\item[b] Places d'accueil pour 100 femmes de 20 à 39 ans par département, recul 2019-2023, rapporté au terme (2).\n"
         "\\item \\textit{Méthode} : naissances par femme = somme des taux de naissance par âge des femmes de 15 à 49 ans au recensement. Termes (1) à (3) : équation~\\eqref{eq:shift_share}. Logement : équation~\\eqref{eq:repond_rp}, répartition des situations de logement de 2014 appliquée aux couples de 2023 à âge et nombre d'enfants donnés, taux de naissance de 2023 par situation ; une part négative signifie que le logement des couples a évolué dans le sens de plus de naissances. Fourchette du logement : chaque variable seule ou les trois croisées. Tension du logement, part du terme (1) : effet de la tension du canton-ou-ville sur la vie en couple des femmes de 25 à 29 ans, à l'intérieur des départements ; la fourchette est celle des deux mesures de la tension (tableau~\\ref{tab:couple_zone}). Non expliqué : terme (2) moins les facteurs identifiés.\n"
         "\\item \\textit{Lecture} : le recul de la vie en couple à âge donné représente 41,2\\,\\% de la baisse des naissances par femme entre 2014 et 2023 ; les conditions de logement de 2014, appliquées aux couples de 2023, réduiraient leur natalité, d'où une part de $-$4,7\\,\\%.\n"
         "\\item \\textit{Source} : Insee, recensements de la population 2014 et 2023 ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_decompo_rp.tex", "".join(t))

# ── 7. Tension, voisinage et prix : modèles SLX (scripts 70 et 72) ─────────
T70 = lire("tension_voisinage.csv")
P72 = lire("prix_voisinage.csv")
ISS = [("Femmes 25-29 en couple", "Femmes de 25-29 ans en couple"), ("Hommes 25-29 en couple", "Hommes de 25-29 ans en couple"),
       ("Femmes 25-29 seules", "Femmes de 25-29 ans seules"),
       ("Premiere naissance (couples sans enfant)", "Première naissance, couples sans enfant"),
       ("Premiere naissance, couples installes", "Première naissance, couples installés")]
ECH = [("Mixte", "commune ou reste du canton"), ("Canton-ou-ville", "canton-ou-ville"), ("Aire d'attraction", "aire d'attraction")]
SP = ["Unite + age x millesime", "+ departement x millesime"]


def slx(src, issue, ech, spec, annee=None):
    r = [x for x in src if x["issue"] == issue and x["echelle"] == ech and x["specification"] == spec
         and x["terme"] == "Effet uniforme (somme)" and (annee is None or x["annee"] == annee)]
    if len(r) != 1:
        raise SystemExit(f"SLX {issue} {ech} {spec} {annee} : {len(r)} lignes")
    return r[0]


t = [ENTETE.format(src="scripts 70 et 72"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\setlength{\\tabcolsep}{3.5pt}\n\\begin{threeparttable}\n",
     "\\caption{Tension du logement, prix et voisinage : effet uniforme de la tension (zonage A/B/C) et de la hausse relative des prix (DVF+) sur la vie en couple et la première naissance (points)}\\label{tab:spatial}\n",
     "\\begin{tabular}{@{}lcccc@{}}\n\\toprule\n",
     "& \\multicolumn{2}{c}{A. Tension, +10 points} & \\multicolumn{2}{c}{B. Prix, +10\\,\\%} \\\\\n",
     "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\n",
     "Échelle & \\shortstack{Unité\\\\+ âge×millésime} & \\shortstack{+ département\\\\× millésime} & \\shortstack{Unité\\\\+ âge×millésime} & \\shortstack{+ département\\\\× millésime} \\\\\n\\midrule\n"]
for issue, lib in ISS:
    for k, (ech, lech) in enumerate(ECH):
        cells, ses = [], []
        for src, an in [(T70, "2023"), (P72, None)]:
            for sp in SP:
                x = slx(src, issue, ech, sp, an)
                cells.append(fr(num(x["effet_pts"]), 2) + etoiles(num(x["p"])))
                ses.append("(" + fr(num(x["se"]), 2) + ")")
        if k == 0:
            t.append(f"\\multicolumn{{5}}{{@{{}}l}}{{\\textit{{{lib}}}}} \\\\\n")
        t.append(f"\\quad {lech} & " + " & ".join(cells) + " \\\\\n & " + " & ".join(ses) + " \\\\\n")
    t.append("\\addlinespace\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\sym{***} $p<0{,}001$ ; \\sym{**} $p<0{,}01$ ; \\sym{*} $p<0{,}05$ ; \\sym{\\dag} $p<0{,}10$. Erreurs-types entre parenthèses, regroupées par département.\n"
         "\\item \\textit{Modèles} : équations~\\eqref{eq:slx} (A) et~\\eqref{eq:slx_prix} (B). Effet uniforme : somme des coefficients de l'unité et des couronnes voisines (0-20 et 20-50 km ; 0-50 km pour les aires), soit l'effet d'une tension, ou d'une hausse relative des prix, plus forte partout. A : tension fixe (part de la population en zone A bis, A ou B1 du zonage de 2022) croisée avec le millésime, écart 2023-2014. B : indice hédonique de prix au m² des logements anciens par unité et période (2014-2016, 2018-2020, 2022-2024), en niveaux avec effets fixes d'unité.\n"
         "\\item \\textit{Unités} : commune quand le recensement la donne aux trois millésimes, sinon reste du canton-ou-ville (3\\,411 unités) ; cantons-ou-villes (1\\,989) ; aires d'attraction des villes de 2020 (748, hors attraction des villes : canton). Première naissance : couples sans enfant dont la femme a de 20 à 44 ans ; installés : même logement un an plus tôt.\n"
         "\\item \\textit{Lecture} : dix points de tension de plus partout sont associés, en 2023 par rapport à 2014, à une part de femmes de 25 à 29 ans en couple inférieure de 0,31 point à l'échelle des communes, et à aucun écart de première naissance.\n"
         "\\item \\textit{Sources} : Insee, recensements de la population 2014, 2019 et 2023 ; ministère chargé du logement, zonage A/B/C 2022 ; Cerema, DVF+ ; IGN, Admin Express ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_spatial.tex", "".join(t))

# ── 8. Crédit, marché et capacité d'achat (script 54) ──────────────────────
C = lire("credit_marche_fluidite.csv")
tb = {x["annee"]: x for x in C if x["bloc"] == "Tableau de bord"}
eff = {(x["annee"], x["zone"]): x for x in C if x["bloc"] == "Effort pour 60 m2" and x["type_bien"] == "Appartement"}
AN = ["2014", "2016", "2019", "2021", "2022", "2023", "2024", "2025"]
t = [ENTETE.format(src="script 54"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\setlength{\\tabcolsep}{4pt}\n\\begin{threeparttable}\n",
     "\\caption{Crédit, marché du logement et capacité d'achat, 2014-2025}\\label{tab:credit}\n",
     "\\begin{tabular}{@{}l" + "c" * len(AN) + "@{}}\n\\toprule\n& " + " & ".join(AN) + " \\\\\n\\midrule\n"]
rows = [("Taux moyen des crédits à l'habitat (\\%)", lambda a: fr(num(tb[a]["taux_moyen_pct"]), 2)),
        ("Crédits nouveaux (Md€ de 2025)", lambda a: fr(num(tb[a]["credits_nouveaux_mds_2025"]), 0)),
        ("Ventes de logements anciens (milliers)", lambda a: fr(num(tb[a]["transactions"]) / 1000, 0)),
        ("m² achetables, revenu médian de 2014", lambda a: fr(num(tb[a]["m2_appartement_revenu_median"]), 0)),
        ("Effort pour 60 m², France (\\%)", lambda a: fr(num(eff[(a, "France")]["effort_60m2_pct"]), 1) if (a, "France") in eff else ""),
        ("Effort pour 60 m², région parisienne (\\%)", lambda a: fr(num(eff[(a, "Region parisienne")]["effort_60m2_pct"]), 1) if (a, "Region parisienne") in eff else ""),
        ("Mobilité sur un an, recensement (\\%)", lambda a: fr(num(tb[a].get("mobilite_recensement_pct")), 1)),
        ("Installés depuis moins de 2 ans, SRCV (\\%)", lambda a: fr(num(tb[a].get("mobilite_srcv_pct")), 1))]
for lib, f in rows:
    t.append(lib + " & " + " & ".join(f(a) for a in AN) + " \\\\\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\textit{Définitions} : taux moyen annuel des crédits nouveaux à l'habitat, renégociations comprises ; crédits nouveaux hors renégociations, en euros constants. m² achetables : surface d'appartement (prix médian au m² national) qu'achète un ménage au revenu médian de 2014 en euros constants, consacrant le tiers de son revenu à un emprunt sur 25 ans, frais de 7,5\\,\\% compris. Effort pour 60 m² : mensualité d'un appartement de 60 m² au prix médian, en part du revenu médian courant. Mobilité au recensement : millésime centré sur l'année (2014, 2019, 2023). SRCV : couples du champ installés depuis moins de deux ans ; la rupture de 2022 tient en partie à la refonte de l'enquête.\n"
         "\\item \\textit{Sources} : Banque de France (Webstat, MIR1) ; Cerema, DVF+ ; Insee, recensements et SRCV ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_credit.tex", "".join(t))

# ── 9. Décomposition par diplôme et groupe socioprofessionnel (script 68) ──
GRP = {"Par diplome": [("Ensemble (25-49 ans)", "Ensemble, 25-49 ans"), ("Infra CAP", "Sans diplôme ou infra CAP"),
                       ("CAP-BEP", "CAP-BEP"), ("Bac", "Baccalauréat"), ("Superieur", "Supérieur")],
       "Par groupe socioprofessionnel": [("Cadres", "Cadres"), ("Professions intermediaires", "Professions intermédiaires"),
                                         ("Employees", "Employées"), ("Ouvrieres", "Ouvrières"),
                                         ("Independantes", "Indépendantes"),
                                         ("Sans activite professionnelle", "Sans activité professionnelle")]}
t = [ENTETE.format(src="script 68, blocs Par diplome et Par groupe socioprofessionnel"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\setlength{\\tabcolsep}{3.5pt}\n\\begin{threeparttable}\n",
     "\\caption{Décomposition du recul des naissances par femme de 25 à 49 ans entre 2014 et 2023, par diplôme et groupe socioprofessionnel de la femme}\\label{tab:decompo_groupes}\n",
     "\\begin{tabular}{@{}lcccccccc@{}}\n\\toprule\n",
     "& \\multicolumn{2}{c}{\\shortstack{Part des\\\\femmes (\\%)}} & \\multicolumn{2}{c}{\\shortstack{Naissances\\\\par femme}} & & \\multicolumn{3}{c}{Part du recul (\\%)} \\\\\n",
     "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){7-9}\n",
     "& 2014 & 2023 & 2014 & 2023 & \\shortstack{Variation\\\\(\\%)} & \\shortstack{Vie en\\\\couple} & \\shortstack{Logement\\\\des couples} & \\shortstack{Autres, couples\\\\et hors couple} \\\\\n\\midrule\n"]
for bloc, groupes in GRP.items():
    t.append(f"\\multicolumn{{9}}{{@{{}}l}}{{\\textit{{{'A. Diplôme' if bloc == 'Par diplome' else 'B. Groupe socioprofessionnel'}}}}} \\\\\n")
    for code, lib in groupes:
        x = unique(D, bloc=bloc, groupe=code)
        pf = [fr(num(x.get("part_femmes_2014_pct")), 1), fr(num(x.get("part_femmes_2023_pct")), 1)]
        autres = num(x["part_taux_couples_hors_logement_pct"]) + num(x["part_hors_couple_pct"])
        t.append(f"{lib} & " + " & ".join(pf + [fr(num(x['icf_2014']), 2), fr(num(x['icf_2023']), 2),
                                               fr(num(x['baisse_pct']), 1), fr(num(x['part_vie_en_couple_pct']), 0),
                                               fr(num(x['part_logement_pct']), 0), fr(autres, 0)]) + " \\\\\n")
    t.append("\\addlinespace\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\textit{Champ} : femmes de 25 à 49 ans en France métropolitaine (ensemble des femmes, en couple ou non). Naissances par femme : somme des taux de naissance par âge de 25 à 49 ans. Diplôme et groupe socioprofessionnel de la femme ; sans activité professionnelle : catégorie « autres personnes sans activité professionnelle » de la nomenclature (et retraitées).\n"
         "\\item \\textit{Méthode} : décomposition de l'équation~\\eqref{eq:shift_share} au sein de chaque groupe ; logement des couples : équation~\\eqref{eq:repond_rp} (statut × surface × place) ; dernière colonne : natalité des couples à logement donné et natalité hors couple. Les trois parts somment à 100.\n"
         "\\item \\textit{Lecture} : chez les femmes sans diplôme ou de niveau inférieur au CAP, les naissances par femme de 25 à 49 ans reculent de 5,8\\,\\% ; le recul de la vie en couple en explique 74\\,\\%.\n"
         "\\item \\textit{Source} : Insee, recensements de la population 2014 et 2023 ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_decompo_groupes.tex", "".join(t))

# ── 10. Vie en couple des 25-29 ans et tension du logement (scripts 66-67) ─
VC = lire("vie_en_couple_recensement.csv")
CC = lire("vie_en_couple_canton.csv")
ZONES = [("C", "Zone C (détendue)"), ("B2", "Zone B2"), ("B1", "Zone B1"), ("A et A bis", "Zones A et A bis")]
COH = [("En couple", "en_couple"), ("Chez ses parents", "chez_ses_parents"), ("Seul", "seul")]
t = [ENTETE.format(src="scripts 66 et 67"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\setlength{\\tabcolsep}{4pt}\n\\begin{threeparttable}\n",
     "\\caption{Mode de cohabitation des 25-29 ans selon la zone de tension du logement, 2014 et 2023, et effet de la tension sur la vie en couple par canton-ou-ville}\\label{tab:couple_zone}\n",
     "\\begin{tabular}{@{}lcccccc@{}}\n\\toprule\n",
     "& \\multicolumn{2}{c}{En couple} & \\multicolumn{2}{c}{Chez ses parents} & \\multicolumn{2}{c}{Seul} \\\\\n",
     "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}\n& 2014 & 2023 & 2014 & 2023 & 2014 & 2023 \\\\\n\\midrule\n"]
for sexe, lib_s, lettre in [("Femmes", "Femmes de 25 à 29 ans (\\%)", "A"), ("Hommes", "Hommes de 25 à 29 ans (\\%)", "B")]:
    t.append(f"\\multicolumn{{7}}{{@{{}}l}}{{\\textit{{{lettre}. {lib_s}}}}} \\\\\n")
    cells = []
    for coh, _ in COH:
        for an in ["2014", "2023"]:
            cells.append(fr(num(unique(VC, bloc="Cohabitation par age", sexe=sexe, age5="25-29", annee=an, cohab=coh)["part_pct"]), 1))
    t.append("Ensemble & " + " & ".join(cells) + " \\\\\n")
    for z, lz in ZONES:
        cells = [fr(num(unique(CC, bloc="25-29 ans selon la zone A/B/C", sexe=sexe, zone_cl=z, annee=an)[col]), 1)
                 for _, col in COH for an in ["2014", "2023"]]
        t.append(f"\\quad {lz} & " + " & ".join(cells) + " \\\\\n")
    t.append("\\addlinespace\n")
t.append("\\multicolumn{7}{@{}l}{\\textit{C. Vie en couple à 25-29 ans, 2023 par rapport à 2014 : effet de dix points de tension (points)}} \\\\\n")
t.append("& \\multicolumn{3}{c}{Femmes} & \\multicolumn{3}{c}{Hommes} \\\\\n\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}\n")
t.append("& \\shortstack{Âge ×\\\\millésime} & \\shortstack{+ départ.\\\\× millésime} & \\shortstack{+ activité,\\\\diplôme} " * 2 + "\\\\\n")
for tens, lt in [("Interne", "Tension interne (sans place, 2014)"), ("Zonage", "Zonage (part en A bis, A, B1)")]:
    cells, ses = [], []
    for sexe in ["Femmes", "Hommes"]:
        xs = [x for x in CC if x["bloc"] == "Modeles" and x["sexe"] == sexe and x["annee"] == "2023"
              and x["groupe"] == "25-29 ans" and x["issue"] == "En couple" and x["tension"].startswith(tens)]
        if len(xs) != 3:
            raise SystemExit(f"modèles canton {sexe} {tens} : {len(xs)}")
        ordre = sorted(xs, key=lambda x: {"A": 0, "+ d": 1, "+ a": 2}[x["specification"][:3] if x["specification"].startswith("+") else "A"])
        for x in ordre:
            cells.append(fr(num(x["effet_pts"]), 2) + etoiles(num(x["p"])))
            ses.append("(" + fr(num(x["se"]), 2) + ")")
    t.append(f"{lt} & " + " & ".join(cells) + " \\\\\n & " + " & ".join(ses) + " \\\\\n")
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\sym{***} $p<0{,}001$ ; \\sym{**} $p<0{,}01$ ; \\sym{*} $p<0{,}05$ ; \\sym{\\dag} $p<0{,}10$. Erreurs-types entre parenthèses, regroupées par canton-ou-ville.\n"
         "\\item \\textit{Champ} : personnes de 25 à 29 ans des ménages ordinaires ou hors ménage, France métropolitaine. Mode de cohabitation (MOCO) : en couple cohabitant, chez ses parents (enfant d'une famille), seul ; les autres modes (parent seul, colocation, hors ménage) ne sont pas reportés. Zone : zonage A/B/C du logement de 2022, au niveau de la commune de résidence.\n"
         "\\item \\textit{Modèle (panneau C)} : équation~\\eqref{eq:tension_canton} ; probabilité linéaire sur les individus des trois recensements, tension du canton-ou-ville croisée avec le millésime ; effets fixes de canton et d'âge × millésime, puis de département × millésime, puis activité et diplôme. Tension interne : part des couples sans enfant de 25 à 34 ans sans place pour un enfant en 2014 (moyenne pondérée 27,5\\,\\%) ; zonage : part de la population en zone A bis, A ou B1 (moyenne 55,4\\,\\%).\n"
         "\\item \\textit{Lecture} : en zones A et A bis, la part des femmes de 25 à 29 ans en couple passe de 51,5\\,\\% en 2014 à 43,5\\,\\% en 2023 ; dans un canton plus tendu de dix points de zonage qu'un canton du même département, elle recule de 0,10 point de plus.\n"
         "\\item \\textit{Source} : Insee, recensements de la population 2014, 2019 et 2023 ; ministère chargé du logement, zonage A/B/C ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_couple_zone.tex", "".join(t))


# ── Un monde sans effet du logement (script 77) ─────────────────────────────
SIM = lire("simulation_sans_contrainte.csv")
LIGNES_SIM = [
    ("A. Moments visés", [("taux", "Taux de première naissance", 1), ("part_S", "Part des couples sans place", 1),
                          ("part_rec", "Part des arrivés depuis moins de deux ans", 1),
                          ("part_inst5", "Part des installés depuis cinq ans ou plus", 1),
                          ("part_rec_S", "Part des arrivés récents chez les couples sans place", 1),
                          ("ecart_tous", "Écart relatif, tous les couples", 0),
                          ("ecart_moins2", "Écart relatif, arrivés depuis moins de deux ans", 0)]),
    ("B. Écarts relatifs non visés", [("ecart_2plus", "Installés depuis deux ans ou plus", 0),
                                      ("ecart_5plus", "Installés depuis cinq ans ou plus", 0),
                                      ("ecart_futur", "Naissances à venir", 0)])]
t = ["% Engendré par construire_tableaux_wp.py (script 77) : ne pas modifier à la main.\n"
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\begin{threeparttable}\n"
     "\\caption{Un monde où le logement n'a aucun effet : moments et écarts entre couples sans place et avec place (\\%)}\\label{tab:sans_contrainte}\n"
     "\\begin{tabular}{@{}lccc@{}}\n\\toprule\n"
     "& Observé & \\multicolumn{2}{c}{Simulé sans effet du logement} \\\\\n\\cmidrule(lr){3-4}\n"
     "& & Médiane & 5\\,\\% -- 95\\,\\% \\\\\n\\midrule\n"]
for k, (titre, lignes) in enumerate(LIGNES_SIM):
    t.append(("\\addlinespace\n" if k else "") + f"\\multicolumn{{4}}{{@{{}}l}}{{\\textit{{{titre}}}}} \\\\\n")
    for g, lib, d in lignes:
        x = unique(SIM, grandeur=g)
        t.append(f"{lib} & {fr(num(x['observe']), d)} & {fr(num(x['mediane']), d)} & "
                 f"{fr(num(x['q05']), d)} ; {fr(num(x['q95']), d)} \\\\\n")
x = SIM[0]
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\textit{Simulation} : couples sans enfant identiques, dont la probabilité de concevoir ne dépend jamais du logement ; "
         f"{entier(num(x['n_tirages']))} jeux de paramètres tirés au hasard, dont {entier(num(x['n_retenus']))} reproduisent les moments du panneau A et sont retenus. Paramètres et chaîne de Markov : section~\\ref{{sec:sans_contrainte}}.\n"
         "\\item \\textit{Observé} : couples sans enfant dont la femme a de 20 à 39 ans, moyenne des recensements de 2014, 2019 et 2023 ; les écarts sont estimés par le modèle de Poisson~\\eqref{eq:relatif}. Naissances à venir : panel de SRCV (tableau~\\ref{tab:horizon}), intervalle de confiance à 95\\,\\% de $-62$ à $-8\\,\\%$ ; horizon simulé de trois ans.\n"
         "\\item \\textit{Lecture} : dans un monde où le logement n'a aucun effet sur les naissances, les couples sans place installés depuis cinq ans ou plus auraient, dans le jeu de paramètres médian, "
         f"une probabilité de premier enfant inférieure de {fr(-num(unique(SIM, grandeur='ecart_5plus')['mediane']), 0)}\\,\\% ; l'écart observé est de {fr(-num(unique(SIM, grandeur='ecart_5plus')['observe']), 0)}\\,\\%.\n"
         "\\item \\textit{Source} : Insee, recensements de la population 2014, 2019 et 2023, SRCV ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_sans_contrainte.tex", "".join(t))


# ── Couples manquants (script 78) ───────────────────────────────────────────
SEL = lire("selection_mise_en_couple.csv")
t = [ENTETE.format(src="script 78"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\begin{threeparttable}\n"
     "\\caption{Le logement des couples et les couples manquants, femmes de 20 à 34 ans}\\label{tab:manquants}\n"
     "\\begin{tabular}{@{}lccc@{}}\n\\toprule\n"
     "\\textit{A. À âge donné (\\%)} & 2014 & 2023 & Écart \\\\\n\\midrule\n"]
for g, lib in [("Femmes en couple", "Femmes vivant en couple"),
               ("Part des couples sans enfant", "Couples sans enfant, parmi les couples"),
               ("Couples sans enfant : sans place pour un enfant", "Couples sans enfant : sans place pour un enfant"),
               ("Couples sans enfant : moins de 60 m2", "Couples sans enfant : moins de 60 m²"),
               ("Tous les couples : moins de 60 m2", "Tous les couples : moins de 60 m²")]:
    x = unique(SEL, bloc="Niveaux", grandeur=g)
    a, b = num(x["valeur_2014"]), num(x["valeur"])
    t.append(f"{lib} & {fr(a, 1)} & {fr(b, 1)} & {fr(b - a, 1, signe=True)} \\\\\n")
t.append("\\midrule\n\\textit{B. Couples manquants réintroduits en 2023} & \\multicolumn{2}{c}{\\shortstack{Part sans place\\\\supposée (\\%)}} & \\shortstack{Part du logement\\\\dans le recul (\\%)} \\\\\n\\midrule\n")
seuil = unique(SEL, bloc="Manquants", grandeur="Seuil, manquants tous sans enfant")
for g, lib in [("Reference : couples observes", "Aucun : couples observés"),
               ("Part de 2014 au meme age", "Part de 2014 au même âge"),
               ("Part maximale d'apres les caracteristiques", "Part la plus élevée d'après les caractéristiques"),
               ("Seuil", "Part qui annule l'amélioration du panneau A"),
               ("Pour 5 % du recul", "Part pour que le logement explique 5\\,\\% du recul"),
               ("Tous sans place", "Tous sans place")]:
    x = unique(SEL, bloc="Part du recul", grandeur=g)
    p = fr(num(x["part_sans_place"]), 0 if g == "Tous sans place" else 1) or "--"
    if g == "Seuil":
        p += f" [{fr(num(seuil['ic_bas']), 1)} ; {fr(num(seuil['ic_haut']), 1)}]"
    t.append(f"{lib} & \\multicolumn{{2}}{{c}}{{{p}}} & {fr(num(x['valeur']), 1)} \\\\\n")
manq = num(unique(SEL, bloc="Manquants", grandeur="Couples manquants, en % des couples observes")["valeur"])
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\textit{Panneau A} : moyennes par âge, pondérées par la structure par âge de 2023.\n"
         f"\\item \\textit{{Panneau B}} : couples manquants, équation~\\eqref{{eq:manquants}}, soit {fr(manq, 1)}\\,\\% des couples observés de 20 à 34 ans, supposés sans enfant et réintroduits parmi les couples de 2023 ; part du logement calculée comme dans l'équation~\\eqref{{eq:repond_rp}}, avec la place pour un enfant. "
         "Caractéristiques : âge, diplôme, taille de la commune et département. Entre crochets, intervalle de confiance à 95\\,\\%, 1\\,000 tirages de bootstrap par canton-ou-ville, les mêmes cantons étant tirés aux deux millésimes.\n"
         f"\\item \\textit{{Lecture}} : si {fr(num(seuil['valeur']), 0)}\\,\\% des couples manquants avaient été sans place pour un enfant, la part des couples sans enfant sans place serait la même en 2023 qu'en 2014, à âge donné.\n"
         "\\item \\textit{Source} : Insee, recensements de la population 2014 et 2023 ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_manquants.tex", "".join(t))


# ── La place d'après le sexe des enfants (script 79) ────────────────────────
SX = lire("sexe_des_enfants.csv")


def cellule_sx(rang, champ, effet, modele):
    r = [x for x in SX if x["bloc"] == "Modeles" and x["rang"] == str(rang) and x["champ"] == champ
         and x["effet"] == effet and x["modele"] == modele]
    if not r:
        return ""
    if len(r) > 1:
        raise SystemExit(f"{len(r)} lignes : {rang} {champ} {effet} {modele}")
    x = r[0]
    if modele == "Lineaire":
        return f"{fr(num(x['estimation']), 2, signe=True)}{etoiles(num(x['p']))} ({fr(num(x['se']), 2)})"
    return f"{fr(num(x['estimation']), 0, signe=True)}{etoiles(num(x['p']))} [{fr(num(x['ic_bas']), 0)} ; {fr(num(x['ic_haut']), 0)}]"


def brut_sx(rang, p, expose, col):
    return num(unique(SX, bloc="Taux bruts", rang=str(rang), p_pieces=str(p), expose=str(expose))[col])


t = [ENTETE.format(src="script 79"),
     "\\begin{table}[htbp]\n\\centering\\footnotesize\n\\begin{threeparttable}\n"
     "\\caption{La place pour un enfant d'après le sexe des enfants déjà nés}\\label{tab:sexe}\n"
     "\\begin{tabular}{@{}lcccc@{}}\n\\toprule\n"
     "\\textit{A. Taux de quatrième naissance (\\%)} & Trois pièces & Quatre pièces & Cinq pièces & Six pièces \\\\\n\\midrule\n"]
for e, lib in [(0, "Composition qui n'exige pas d'autre pièce"), (1, "Composition qui peut en exiger une")]:
    t.append(f"{lib} & " + " & ".join(fr(brut_sx(4, p, e, "taux_pct"), 1) for p in (3, 4, 5, 6)) + " \\\\\n")
t.append("Pièces manquantes en plus, après la naissance & " + " & ".join(
    fr(brut_sx(4, p, 1, "D1") - brut_sx(4, p, 0, "D1"), 1) if p < 5 else "0" for p in (3, 4, 5, 6)) + " \\\\\n")
t.append("\\midrule\n\\textit{B. Effet d'une pièce manquante} & \\multicolumn{2}{c}{Modèle linéaire (points)} & \\multicolumn{2}{c}{Poisson (écart relatif, \\%)} \\\\\n\\midrule\n")
BLOCS = [("Quatrième enfant : pièce qui manquerait après la naissance", 4,
          [("Association, selon le nombre de pièces", "Toutes", "Association"), ("Selon le sexe des enfants", "Toutes", "Selon le sexe"),
           ("\\quad goût pour une fratrie mixte variable", "Gout variable", "Selon le sexe"),
           ("\\quad installés depuis cinq ans ou plus", "Installes 5 ans et plus", "Selon le sexe"), ("\\quad placebo, logements assez grands", "Placebo", "Selon le sexe"),
           ("Écart entre les deux mesures", "Toutes", "Selon le sexe moins association")]),
         ("Troisième enfant : pièce qui manque déjà", 3,
          [("Selon le sexe des enfants", "Toutes", "Selon le sexe"), ("\\quad goût pour une fratrie mixte variable", "Gout variable", "Selon le sexe"),
           ("\\quad installés depuis cinq ans ou plus", "Installes 5 ans et plus", "Selon le sexe"),
           ("\\quad placebo, logements assez grands", "Placebo", "Selon le sexe"), ("Fratrie mixte, logements assez grands", "Norme sans effet", "Fratrie mixte")]),
         ("Cinquième enfant : pièce qui manque déjà", 5,
          [("Selon le sexe des enfants", "Toutes", "Selon le sexe"), ("\\quad placebo, logements assez grands", "Placebo", "Selon le sexe")])]
for k, (titre, rang, lignes) in enumerate(BLOCS):
    t.append(("\\addlinespace\n" if k else "") + f"\\multicolumn{{5}}{{@{{}}l}}{{\\textit{{{titre}}}}} \\\\\n")
    for lib, champ, effet in lignes:
        a, b = (cellule_sx(rang, champ, effet, m) for m in ("Lineaire", "Poisson"))
        if not (a or b):
            raise SystemExit(f"ligne vide : {lib}")
        t.append(f"{lib} & \\multicolumn{{2}}{{c}}{{{a}}} & \\multicolumn{{2}}{{c}}{{{b}}} \\\\\n")
eff = {r: (sum(num(x["familles"]) for x in SX if x["bloc"] == "Taux bruts" and x["rang"] == str(r)),
           sum(num(x["naissances"]) for x in SX if x["bloc"] == "Taux bruts" and x["rang"] == str(r))) for r in (3, 4, 5)}
t.append("\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n"
         "\\item \\sym{***} $p<0{,}001$ ; \\sym{**} $p<0{,}01$ ; \\sym{*} $p<0{,}05$ ; \\sym{\\dag} $p<0{,}10$. Erreurs-types entre parenthèses, intervalles de confiance à 95\\,\\% entre crochets, regroupés par canton-ou-ville.\n"
         "\\item \\textit{Champ} : couples dont tous les enfants ont moins de 19 ans et sans autre personne au foyer, dans les fratries où le sexe modifie la norme ; "
         + " ; ".join(f"{entier(eff[r][0])} familles et {entier(eff[r][1])} naissances pour le rang {lib}" for r, lib in ((4, "quatre"), (3, "trois"), (5, "cinq"))) + ". Recensements de 2014, 2019 et 2023 empilés, France métropolitaine.\n"
         "\\item \\textit{Panneau A} : parents de trois enfants dont un ou deux ont moins de sept ans. Dans certaines compositions, le nouveau-né trouve toujours place dans une chambre existante ; dans les autres, il lui faut une pièce de plus une fois sur deux, selon son sexe.\n"
         "\\item \\textit{Panneau B} : équation~\\eqref{eq:sexe}. Placebo : les mêmes familles, dans des logements où la norme est respectée, auxquels on retire fictivement une pièce. Fratrie mixte : effet propre de la composition là où la norme est respectée ; goût variable : cet effet dépend du diplôme, de la catégorie sociale, du statut d'occupation, de la commune, de l'âge et du millésime.\n"
         "\\item \\textit{Source} : Insee, recensements de la population 2014, 2019 et 2023 ; calculs de l'auteur.\n"
         "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
ecrire("wp_sexe.tex", "".join(t))
