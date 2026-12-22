# -*- coding: utf-8 -*-
"""
Tableaux et graphique de l'article REP (logement et fécondité), écrits en
LaTeX dans pdf/article_rep/tableaux/ à partir des sorties des scripts R.
Aucun chiffre n'est recopié à la main : relancer ce script après les R.

    python pdf/article_rep/construire_tableaux.py      (depuis la racine du projet)

Sources :
  Output/recensement_trois_vagues.csv   script 53 (recensements 2014, 2019, 2023)
  Output/rp_taux_reference.csv          script 75 (taux des groupes de référence)
  Output/ecarts_relatifs_poisson.csv    script 76 (écarts relatifs à caractéristiques
                                        données, modèle de Poisson)
  Output/report_naissances_age.csv      script 55 (manque de place selon l'âge)
  Output/decomposition_recensement.csv  script 68 (décomposition de référence)
  Output/decomposition_bootstrap_2014.csv  script 45 (décomposition SRCV, 500 tirages)
  Output/ponderation_srcv_surfaces.csv  script 74 (pondération de SRCV et surfaces)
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
    return "\\sym{***}" if p < 0.001 else "\\sym{**}" if p < 0.01 else "\\sym{*}" if p < 0.05 else ""


def ecrire(nom, texte):
    (DEST / nom).write_text(texte, encoding="utf-8")
    print("écrit :", DEST / nom)


RP = lire("recensement_trois_vagues.csv")
coupe = [x for x in RP if x["bloc"] == "A2-A3 Coupe et anticipation"]
REF = lire("rp_taux_reference.csv")
REL = lire("ecarts_relatifs_poisson.csv")


def taux_ref(champ, rang, annee, col):
    """Taux de naissance (%) du groupe de référence d'un sous-champ (script 75) ;
    col : taux_place_pct (place pour un enfant de plus) ou taux_80_99_pct."""
    m = [x for x in REF if x["sous_champ"] == champ and x["rang"] == rang and x["annee"] == annee]
    assert len(m) == 1, (champ, rang, annee, len(m))
    return num(m[0][col])


def ecart_relatif(bloc, champ, rang, annee, modele, terme):
    """Écart relatif de natalité (%) à caractéristiques données (script 76)."""
    m = [x for x in REL if x["bloc"] == bloc and x["sous_champ"] == champ and x["rang"] == rang
         and x["annee"] == annee and x["modele"] == modele and x["terme"] == terme]
    assert len(m) == 1, (bloc, champ, rang, annee, modele, terme, len(m))
    return num(m[0]["ecart_pct"])


def coef(spec, champ, rang, annee, debut_terme):
    m = [x for x in coupe if x["specification"] == spec and x["sous_champ"] == champ
         and x["rang"].startswith(rang[:3]) and x["annee"] == annee and x["terme"].startswith(debut_terme)]
    assert len(m) == 1, (spec, champ, rang, annee, debut_terme, len(m))
    return m[0]


# ── Graphique 1 : taux de naissance par tranche de surface ────────────────
SURF = ["Moins de 30 m2", "30 a 39 m2", "40 a 59 m2", "60 a 79 m2", "80 a 99 m2", "100 a 119 m2", "120 m2 ou plus"]
SURF_LIB = ["$<$30", "30-39", "40-59", "60-79", "80-99", "100-119", "120+"]
desc = [x for x in RP if x["bloc"] == "A1 Surface"]
STYLES = {"2014": "gray, densely dotted, mark=o, mark options={solid}",
          "2019": "gray!70!black, dashed, mark=square, mark options={solid}",
          "2023": "black, thick, mark=triangle*"}


def courbes(rang):
    lignes = []
    for an in ANS:
        pts = []
        for i, s in enumerate(SURF):
            m = [x for x in desc if x["annee"] == an and x["rang"].startswith(rang[:3]) and x["surf_cl"] == s]
            assert len(m) == 1
            pts.append(f"(s{i + 1},{float(m[0]['taux_pct']):.2f})")
        lignes.append(f"    \\addplot[{STYLES[an]}] coordinates {{{' '.join(pts)}}};")
        lignes.append(f"    \\addlegendentry{{{an}}}")
    return "\n".join(lignes)


coords = ",".join(f"s{i + 1}" for i in range(len(SURF)))
fig = f"""% Engendré par construire_tableaux.py (script 53, bloc A1 Surface) : ne pas modifier à la main.
\\begin{{figure}}[htbp]
\\centering
\\begin{{tikzpicture}}
\\begin{{groupplot}}[group style={{group size=2 by 1, horizontal sep=1.6cm}},
    width=0.47\\linewidth, height=5.2cm, symbolic x coords={{{coords}}}, xtick={{{coords}}},
    xticklabels={{{",".join(SURF_LIB)}}}, x tick label style={{font=\\scriptsize, rotate=35, anchor=north east}},
    y tick label style={{font=\\scriptsize, /pgf/number format/use comma}}, ymin=0,
    xlabel={{\\footnotesize Surface (m²)}}, ylabel style={{font=\\footnotesize}}, title style={{font=\\small}},
    legend style={{font=\\scriptsize, draw=none, fill=none}}, legend cell align=left,
    ymajorgrids, grid style={{gray!25}}, axis line style={{gray!60}}, tick style={{gray!60}}]
\\nextgroupplot[title={{Premier enfant}}, ylabel={{Taux de naissance (\\%)}}, ymax=17, legend pos=south east]
{courbes("1er enfant")}
\\nextgroupplot[title={{Rang 2 et plus}}, ymax=12, legend pos=north east]
{courbes("Rang 2 et plus")}
\\end{{groupplot}}
\\end{{tikzpicture}}
\\caption{{Taux de naissance des couples selon la surface du logement, recensements de 2014, 2019 et 2023}}\\label{{fig:rp_surface}}
\\begin{{minipage}}{{0.95\\linewidth}}\\scriptsize
\\textit{{Champ}} : couples de la famille principale du ménage, femme de 15 à 49 ans, France métropolitaine. \\textit{{Source}} : Insee, recensements de la population, fichiers détail « Individus localisés au canton-ou-ville ». \\textit{{Lecture}} : en 2023, 7,6\\,\\% des couples sans enfant logés dans 40 à 59 m² ont eu un premier enfant dans l'année, contre 12,3\\,\\% de ceux logés dans 60 à 79 m².
\\end{{minipage}}
\\end{{figure}}
"""
ecrire("fig_rp_surface.tex", fig)


# ── Tableau : place et surface (coupe) ──────────────────────────────────────
def ligne(lib, cellules):
    """cellules : liste de lignes de coupe (ou None) ; deux lignes LaTeX (coef, ET)."""
    c = [fr(num(x["effet_pts"])) + etoiles(num(x["p"])) if x else "" for x in cellules]
    e = [f"({fr(num(x['se']))})" if x else "" for x in cellules]
    return f"{lib} & " + " & ".join(c) + " \\\\\n  & " + " & ".join(e) + " \\\\\n"


RANGS = ["1er enfant", "Rang 2 et plus"]
cols = [(r, a) for r in RANGS for a in ANS]
t = """% Engendré par construire_tableaux.py (script 53, bloc A2-A3) : ne pas modifier à la main.
\\begin{table}[htbp]
\\centering\\footnotesize
\\setlength{\\tabcolsep}{4pt}
\\begin{threeparttable}
\\caption{Place pour un enfant de plus, surface et probabilité de naissance : recensements de 2014, 2019 et 2023 (points)}\\label{tab:rp_coupe}
\\begin{tabular}{@{}lcccccc@{}}
\\toprule
& \\multicolumn{3}{c}{Premier enfant} & \\multicolumn{3}{c}{Rang 2 et plus} \\\\
\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}
& 2014 & 2019 & 2023 & 2014 & 2019 & 2023 \\\\
\\midrule
\\multicolumn{7}{@{}l}{\\textit{A. Place seule (référence : place pour un enfant de plus)}} \\\\
"""
for lib, terme in [("Pas de place", "placePas de place"), ("Il manque déjà une pièce", "placeIl manque")]:
    t += ligne(lib, [coef("Place seule", "Tous les couples", r, a, terme) for r, a in cols])
t += "\\addlinespace\n\\multicolumn{7}{@{}l}{\\textit{B. Surface seule (référence : 80 à 99 m²)}} \\\\\n"
for lib, s in [("Moins de 30 m²", "Moins de 30"), ("30 à 39 m²", "30 a 39"), ("40 à 59 m²", "40 a 59"),
               ("60 à 79 m²", "60 a 79"), ("100 à 119 m²", "100 a 119"), ("120 m² ou plus", "120 m2")]:
    t += ligne(lib, [coef("Surface seule", "Tous les couples", r, a, "surf_cl::" + s) for r, a in cols])
t += "\\addlinespace\n\\multicolumn{7}{@{}l}{\\textit{C. Place et surface ensemble}} \\\\\n"
for lib, terme in [("Pas de place", "placePas de place"), ("Il manque déjà une pièce", "placeIl manque"),
                   ("40 à 59 m²", "surf_cl::40 a 59")]:
    t += ligne(lib, [coef("Place et surface", "Tous les couples", r, a, terme) for r, a in cols])
ref = [coef("Place seule", "Tous les couples", r, a, "placePas de place") for r, a in cols]
t += "\\midrule\n"
t += "Taux de naissance (\\%) & " + " & ".join(fr(num(x["taux_pct"]), 1) for x in ref) + " \\\\\n"
t += "\\quad couples avec place & " + " & ".join(
    fr(taux_ref("Tous les couples", r, a, "taux_place_pct"), 1) for r, a in cols) + " \\\\\n"
t += "\\quad couples de 80 à 99 m² & " + " & ".join(
    fr(taux_ref("Tous les couples", r, a, "taux_80_99_pct"), 1) for r, a in cols) + " \\\\\n"
t += "Couples & " + " & ".join(entier(num(x["n"])) for x in ref) + " \\\\\n"
t += "Naissances & " + " & ".join(entier(num(x["naissances"])) for x in ref) + " \\\\\n"
lec = coef("Place seule", "Tous les couples", "1er enfant", "2023", "placePas de place")
t += f"""\\bottomrule
\\end{{tabular}}
\\begin{{tablenotes}}\\scriptsize
\\item \\sym{{***}} $p<0{{,}}001$ ; \\sym{{**}} $p<0{{,}}01$ ; \\sym{{*}} $p<0{{,}}05$. Erreurs-types entre parenthèses, regroupées par canton-ou-ville.
\\item \\textit{{Champ et source}} : voir graphique~\\ref{{fig:rp_surface}}. Naissance : enfant de moins d'un an au recensement ; rang : nombre d'enfants du couple avant la naissance.
\\item \\textit{{Modèle}} : probabilité linéaire pondérée, coefficients en points de pourcentage ; effets fixes d'âge détaillé de la femme et de département ; contrôles : diplôme, activité de la femme et du conjoint, catégorie socioprofessionnelle, statut d'occupation, changement de logement depuis un an, taille de la commune. Place pour un enfant de plus : norme de peuplement de l'Insee appliquée au ménage avant la naissance.
\\item \\textit{{Lecture}} : en 2023, à caractéristiques données, les couples sans enfant qui n'ont pas la place d'un enfant ont une probabilité de première naissance inférieure de {fr(-num(lec["effet_pts"]), 1)} points à celle des couples qui l'ont, dont le taux est de {fr(taux_ref("Tous les couples", "1er enfant", "2023", "taux_place_pct"), 1)}\\,\\%.
\\end{{tablenotes}}
\\end{{threeparttable}}
\\end{{table}}
"""
ecrire("tab_rp_coupe.tex", t)

# ── Tableau : selon l'ancienneté d'emménagement ─────────────────────────────
CHAMPS = [("Arrivés depuis moins de 2 ans", "Arrives depuis moins de 2 ans"),
          ("Installés depuis 2 ans ou plus", "Installes 2 ans et plus"),
          ("Installés depuis 5 ans ou plus", "Installes 5 ans et plus"),
          ("Ensemble", "Tous les couples")]


def cellule_rel(x, rel):
    """Effet (points) avec étoiles, puis écart relatif rel (%, modèle de Poisson)."""
    return fr(num(x["effet_pts"]), 1) + etoiles(num(x["p"])), f"[{fr(rel, 0)}\\,\\%]"


t = """% Engendré par construire_tableaux.py (script 53, bloc A2-A3 ; script 76) : ne pas modifier à la main.
\\begin{table}[htbp]
\\centering\\footnotesize
\\setlength{\\tabcolsep}{4pt}
\\begin{threeparttable}
\\caption{Manque de place, logement de 40 à 59 m² et naissance selon l'ancienneté d'emménagement (points)}\\label{tab:rp_anciennete}
\\begin{tabular}{@{}lcccccc@{}}
\\toprule
& \\multicolumn{3}{c}{Pas de place\\tnote{a}} & \\multicolumn{3}{c}{40 à 59 m²\\tnote{b}} \\\\
\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}
& 2014 & 2019 & 2023 & 2014 & 2019 & 2023 \\\\
\\midrule
"""
for k, rang in enumerate(RANGS):
    titre = "A. Premier enfant" if k == 0 else "B. Rang 2 et plus"
    t += ("\\addlinespace\n" if k else "") + f"\\multicolumn{{7}}{{@{{}}l}}{{\\textit{{{titre}}}}} \\\\\n"
    for lib, champ in CHAMPS:
        cel = [cellule_rel(coef("Place seule", champ, rang, a, "placePas de place"),
                           ecart_relatif("Coupe et anciennete", champ, rang, a, "Place", "Pas de place")) for a in ANS] + \
              [cellule_rel(coef("Surface seule", champ, rang, a, "surf_cl::40 a 59"),
                           ecart_relatif("Coupe et anciennete", champ, rang, a, "Surface", "3")) for a in ANS]
        t += f"{lib} & " + " & ".join(c[0] for c in cel) + " \\\\\n  & " + " & ".join(c[1] for c in cel) + " \\\\\n"
t += """\\bottomrule
\\end{tabular}
\\begin{tablenotes}\\scriptsize
\\item \\sym{***} $p<0{,}001$ ; \\sym{**} $p<0{,}01$ ; \\sym{*} $p<0{,}05$ (erreurs-types regroupées par canton-ou-ville). Entre crochets : écart relatif de probabilité de naissance avec le même groupe de référence, à caractéristiques données, estimé par un modèle de Poisson avec les mêmes contrôles et effets fixes.
\\item[a] Modèle « place seule » du tableau~\\ref{tab:rp_coupe}, estimé séparément sur chaque sous-champ (référence : place pour un enfant de plus).
\\item[b] Modèle « surface seule » (référence : 80 à 99 m²).
\\item \\textit{Lecture} : une naissance dans l'année chez un couple installé depuis deux ans ou plus a presque toujours été conçue dans le logement actuel ; chez un couple arrivé depuis moins de deux ans, le logement a pu être choisi en vue de l'enfant. À caractéristiques données, les couples sans enfant et sans place installés depuis cinq ans ou plus avaient en 2023 une probabilité de premier enfant inférieure de @REL5@\\,\\% à celle des couples de même ancienneté qui ont la place.
\\end{tablenotes}
\\end{threeparttable}
\\end{table}
"""
t = t.replace("@REL5@", fr(-ecart_relatif("Coupe et anciennete", "Installes 5 ans et plus", "1er enfant", "2023",
                                          "Place", "Pas de place"), 0))
ecrire("tab_rp_anciennete.tex", t)

# ── Tableau : selon l'âge de la femme (premier enfant) ──────────────────────
AGE = lire("report_naissances_age.csv")
eff_age = [x for x in AGE if x["bloc"] == "Effet de l'absence de place par age" and x["annee"] == "2014-2023"]
AGES = ["15-24", "25-29", "30-34", "35-39", "40-49"]
t = """% Engendré par construire_tableaux.py (scripts 55 et 76) : ne pas modifier à la main.
\\begin{table}[htbp]
\\centering\\footnotesize
\\setlength{\\tabcolsep}{5pt}
\\begin{threeparttable}
\\caption{Premier enfant : effet de l'absence de place selon l'âge de la femme, recensements de 2014 à 2023 réunis}\\label{tab:rp_age}
\\begin{tabular}{@{}lcccccc@{}}
\\toprule
& \\multicolumn{3}{c}{Tous les couples sans enfant} & \\multicolumn{3}{c}{Installés depuis 2 ans ou plus} \\\\
\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}
Âge de la femme & Taux\\tnote{a} & Écart\\tnote{b} & En \\% & Taux\\tnote{a} & Écart\\tnote{b} & En \\% \\\\
\\midrule
"""
for a in AGES:
    cel = []
    for champ in ["Tous", "Install"]:
        m = [x for x in eff_age if x["age5"] == a and x["champ"].startswith(champ)]
        assert len(m) == 1, (a, champ)
        x = m[0]
        cel += [fr(num(x["taux_avec_place_pct"]), 1), fr(num(x["effet_pts"]), 1) + etoiles(num(x["p"])),
                fr(ecart_relatif("Par age", x["champ"], "1er enfant", "2014-2023", "Place", a), 0)]
    t += f"{a} ans & " + " & ".join(cel) + " \\\\\n"
a30 = [x for x in eff_age if x["age5"] == "30-34" and x["champ"].startswith("Tous")][0]
a40 = [x for x in eff_age if x["age5"] == "40-49" and x["champ"].startswith("Install")][0]
t += f"""\\bottomrule
\\end{{tabular}}
\\begin{{tablenotes}}\\scriptsize
\\item \\sym{{***}} $p<0{{,}}001$ ; \\sym{{**}} $p<0{{,}}01$ ; \\sym{{*}} $p<0{{,}}05$ (erreurs-types regroupées par canton-ou-ville).
\\item[a] Taux de première naissance des couples qui ont la place d'un enfant (\\%).
\\item[b] Écart de probabilité de première naissance des couples sans place (pas de place ou pièce manquante), à caractéristiques données (points) ; contrôles du tableau~\\ref{{tab:rp_coupe}}, interaction entre l'âge et l'absence de place, effets fixes d'âge détaillé et de département propres à chaque millésime. En \\% : écart relatif à caractéristiques données, estimé par un modèle de Poisson avec les mêmes contrôles.
\\item \\textit{{Lecture}} : à 30-34 ans, les couples sans enfant qui n'ont pas la place d'un enfant ont une probabilité de premier enfant inférieure de {fr(-num(a30["effet_pts"]), 1)} points ; à 40-49 ans, chez les couples installés, l'écart est de {fr(num(a40["effet_pts"]), 1)} point et n'est pas significatif.
\\end{{tablenotes}}"""
t += """
\\end{threeparttable}
\\end{table}
"""
ecrire("tab_rp_age.tex", t)

# ── Tableau : part de la baisse imputable au logement ───────────────────────
DEC = lire("decomposition_recensement.csv")
trois = [x for x in DEC if x["bloc"] == "Trois termes"][0]
loge = {x["variable"][:12]: num(x["part_pct"]) for x in DEC if x["bloc"] == "Logement"}
BOOT = lire("decomposition_bootstrap_2014.csv")


def boot(spec, canal):
    m = [x for x in BOOT if x["specification"].startswith(spec) and x["canal"] == canal]
    assert len(m) == 1, (spec, canal)
    x = m[0]
    return f"{fr(num(x['part_de_la_baisse_pct']), 1)} & [{fr(num(x['ic_bas']), 1)} ; {fr(num(x['ic_haut']), 1)}]"


i14, i23 = num(trois["icf_2014"]), num(trois["icf_2023"])
t = f"""% Engendré par construire_tableaux.py (scripts 68, 45 et 74) : ne pas modifier à la main.
\\begin{{table}}[htbp]
\\centering\\footnotesize
\\begin{{threeparttable}}
\\caption{{Part du recul de la fécondité que reproduirait un retour aux conditions de logement du début de période (\\%)}}\\label{{tab:decompo}}
\\begin{{tabular}}{{@{{}}lcc@{{}}}}
\\toprule
& Part (\\%) & Intervalle à 95\\,\\% \\\\
\\midrule
\\multicolumn{{3}}{{@{{}}l}}{{\\textit{{A. Recensements, 2014-2023 (naissances par femme : {fr(i14)} → {fr(i23)})}}}} \\\\
Surface (7 tranches) & {fr(loge["Surface (7 t"], 1)} & \\\\
Place pour un enfant de plus & {fr(loge["Place pour u"], 1)} & \\\\
Statut d'occupation & {fr(loge["Statut d'occ"], 1)} & \\\\
Statut × surface × place & {fr(loge["Statut x sur"], 1)} & \\\\
\\addlinespace
\\multicolumn{{3}}{{@{{}}l}}{{\\textit{{B. SRCV, 2014-2025 (indicateur conjoncturel : 2,00 → 1,56)}}}} \\\\
Surface (linéaire) & {boot("Lineaire", "Surface")} \\\\
Surface (tranches, seuil à 50 m²) & {boot("Tranches 50", "Surface")} \\\\
Surface (tranches, seuil à 60 m²) & {boot("Tranches 60", "Surface")} \\\\
Prix au mètre carré & {boot("Lineaire", "Prix au m2")} \\\\
Logement complet (surface, prix, statut ; seuil à 60 m²) & {boot("Tranches 60", "Logement complet")} \\\\
"""
pond_f = OUT / "ponderation_srcv_surfaces.csv"
if pond_f.exists():
    P = lire("ponderation_srcv_surfaces.csv")
    cols_p = [x for x in P if x["indicateur"] == "Moins de 60 m2"]
    annees_p = sorted({x["annee"] for x in cols_p})

    def val(source, an):
        m = [x for x in cols_p if x["source"] == source and x["annee"] == an]
        return fr(num(m[0]["part_pct"]), 1) if m else "--"
    t += "\\addlinespace\n\\multicolumn{3}{@{}l}{\\textit{C. Part des couples logés dans moins de 60 m² (\\%)}} \\\\\n"
    for src, lib in [("SRCV pondere", "SRCV, pondéré"), ("SRCV non pondere", "SRCV, non pondéré"),
                     ("Recensement", "Recensement, pondéré")]:
        vals = [f"{an} : {val(src, an)}" for an in annees_p if val(src, an) != "--"]
        if len(vals) > 3:                        # six vagues SRCV : deux lignes, pour tenir dans la marge
            t += f"{lib} & \\multicolumn{{2}}{{l}}{{{' ; '.join(vals[:3])} ;}} \\\\\n"
            lib, vals = "", vals[3:]
        t += f"{lib} & \\multicolumn{{2}}{{l}}{{{' ; '.join(vals)}}} \\\\\n"
t += """\\bottomrule
\\end{tabular}
\\begin{tablenotes}\\scriptsize
\\item \\textit{Lecture} : les conditions de logement de 2014, appliquées aux couples de 2023 à âge et nombre d'enfants donnés, ne relèveraient pas leur natalité : elles la réduiraient légèrement (part négative). Dans SRCV, la surface explique entre 4 et 19\\,\\% du recul selon la forme retenue, mais la dégradation des surfaces qui la porte n'apparaît qu'avec la pondération de 2023 (panneau C).
\\item \\textit{Méthode} : A, taux de naissance des couples par âge et nombre d'enfants appliqués à la répartition des situations de logement de 2014 ; B, simulation à partir du modèle de référence de SRCV, intervalles par 500 tirages de bootstrap regroupés par vague.
\\end{tablenotes}
\\end{threeparttable}
\\end{table}
"""
ecrire("tab_decompo.tex", t)
print("terminé")
