"""Document Word de synthèse : logement, politique familiale et baisse de la fécondité.

Usage : python construire_synthese.py  (depuis ce dossier)
Produit synthese_logement_fecondite.docx. Les chiffres de la politique
familiale sont lus dans les sorties des scripts R/38 (SRCV), R/57 (ERFS),
R/39 et R/41 (décomposition de la baisse de l'ICF), R/59 (plafonds de la PAJE),
R/60 (prestations ou quotient familial), R/61 (emploi des conjoints) et R/62
(congé parental de 2015) ; ceux du recensement dans les sorties des scripts R/65
(offre d'accueil), R/66 et R/67 (vie en couple), R/68 et R/69 (décomposition de
référence, 2014-2023) ; dans Output/, hors dépôt. Si le document est ouvert dans
Word, il est écrit sous le nom synthese_logement_fecondite_maj.docx.
"""
import csv
import math
import re
from decimal import ROUND_HALF_UP, Decimal
from pathlib import Path

from docx import Document
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Cm, Pt, RGBColor

ICI = Path(__file__).resolve().parent
OUTPUT = ICI.parent.parent / "Output"
SORTIE = ICI / "synthese_logement_fecondite.docx"

MARINE = RGBColor(0x24, 0x34, 0x43)
GRIS = RGBColor(0x59, 0x59, 0x59)
FOND = "EEF1F4"
POLICE = "Garamond"


def lire(nom):
    with open(OUTPUT / nom, encoding="utf-8") as f:
        return list(csv.DictReader(f))


def fr(x, d=1):
    """Nombre au format français, arrondi au plus proche (0,5 vers le haut, comme
    dans le diaporama et la page de bilan)."""
    v = Decimal(repr(float(x))).quantize(Decimal(1).scaleb(-d), rounding=ROUND_HALF_UP)
    s = f"{v:,.{d}f}".replace(",", " ").replace(".", ",")
    return s.replace("-", "−")


def frs(x, d=1):
    """Comme fr, avec un + devant un nombre positif ; zéro sans signe."""
    s = fr(x, d)
    if float(s.lstrip("−").replace(" ", "").replace(",", ".")) == 0:
        return s.lstrip("−")
    return s if s.startswith("−") else "+" + s


# ── Mise en forme ───────────────────────────────────────────────────────────
def ombrer(cellule, couleur):
    tc = cellule._tc.get_or_add_tcPr()
    shd = OxmlElement("w:shd")
    shd.set(qn("w:val"), "clear")
    shd.set(qn("w:color"), "auto")
    shd.set(qn("w:fill"), couleur)
    tc.append(shd)


def marges_cellule(cellule, cm=0.15):
    tcPr = cellule._tc.get_or_add_tcPr()
    mar = OxmlElement("w:tcMar")
    for cote in ("top", "bottom", "left", "right"):
        e = OxmlElement(f"w:{cote}")
        e.set(qn("w:w"), str(int(cm * 567)))
        e.set(qn("w:type"), "dxa")
        mar.append(e)
    tcPr.append(mar)


def bordures_horizontales(table):
    """Filets horizontaux seulement, à la manière de booktabs."""
    tblPr = table._tbl.tblPr
    b = OxmlElement("w:tblBorders")
    for cote, taille in (("top", 12), ("bottom", 12), ("insideH", 4)):
        e = OxmlElement(f"w:{cote}")
        e.set(qn("w:val"), "single")
        e.set(qn("w:sz"), str(taille))
        e.set(qn("w:color"), "8A949E" if cote == "insideH" else "243443")
        b.append(e)
    for cote in ("left", "right", "insideV"):
        e = OxmlElement(f"w:{cote}")
        e.set(qn("w:val"), "nil")
        b.append(e)
    tblPr.append(b)


def texte(par, contenu, gras=False, italique=False, taille=None, couleur=None):
    """Ajoute du texte ; **gras** dans la chaîne est interprété."""
    # Espaces insécables : avant % et €, et dans les milliers (26 470)
    contenu = re.sub(r"(\d) (\d{3})\b", "\\1\u00a0\\2", contenu)
    contenu = contenu.replace(" %", "\u00a0%").replace(" €", "\u00a0€")
    morceaux = contenu.split("**")
    for i, m in enumerate(morceaux):
        if not m:
            continue
        r = par.add_run(m)
        r.bold = gras or (i % 2 == 1)
        r.italic = italique
        if taille:
            r.font.size = Pt(taille)
        if couleur is not None:
            r.font.color.rgb = couleur
    return par


class Synthese:
    def __init__(self):
        self.doc = Document()
        s = self.doc.sections[0]
        s.page_height, s.page_width = Cm(29.7), Cm(21)
        s.top_margin = s.bottom_margin = Cm(2.2)
        s.left_margin = s.right_margin = Cm(2.4)
        st = self.doc.styles["Normal"]
        st.font.name = POLICE
        st.element.rPr.rFonts.set(qn("w:eastAsia"), POLICE)
        st.font.size = Pt(11.5)
        st.paragraph_format.space_after = Pt(6)
        st.paragraph_format.line_spacing = 1.12
        for niveau, taille in ((1, 16), (2, 13)):
            h = self.doc.styles[f"Heading {niveau}"]
            h.font.name = POLICE
            # Les titres héritent des polices du thème, que Word applique encore aux
            # lettres accentuées : on les retire et on fixe les quatre familles.
            rf = h.element.rPr.rFonts
            for att in ("asciiTheme", "hAnsiTheme", "eastAsiaTheme", "cstheme"):
                rf.attrib.pop(qn(f"w:{att}"), None)
            for att in ("ascii", "hAnsi", "eastAsia", "cs"):
                rf.set(qn(f"w:{att}"), POLICE)
            h.font.size = Pt(taille)
            h.font.bold = niveau == 2
            h.font.color.rgb = MARINE
            h.paragraph_format.space_before = Pt(16 if niveau == 1 else 10)
            h.paragraph_format.space_after = Pt(6)
            h.paragraph_format.keep_with_next = True
        for nom in ("List Bullet", "List Number"):
            self.doc.styles[nom].font.name = POLICE
        pied = s.footer.paragraphs[0]
        pied.alignment = WD_ALIGN_PARAGRAPH.CENTER
        self._numero_page(pied)

    def _numero_page(self, par):
        r = par.add_run()
        for typ, txt in (("begin", None), (None, "PAGE"), ("end", None)):
            if typ:
                e = OxmlElement("w:fldChar")
                e.set(qn("w:fldCharType"), typ)
            else:
                e = OxmlElement("w:instrText")
                e.set(qn("xml:space"), "preserve")
                e.text = txt
            r._r.append(e)
        r.font.size = Pt(9)
        r.font.color.rgb = GRIS

    # Blocs
    def titre(self, t, sous_titre, auteur, date):
        p = self.doc.add_paragraph()
        texte(p, t, taille=22, couleur=MARINE)
        p.paragraph_format.space_after = Pt(2)
        p = self.doc.add_paragraph()
        texte(p, sous_titre, italique=True, taille=13, couleur=MARINE)
        p = self.doc.add_paragraph()
        texte(p, f"{auteur} · {date}", taille=10, couleur=GRIS)
        p.paragraph_format.space_after = Pt(12)

    def h1(self, t):
        self.doc.add_heading(t, level=1)

    def h2(self, t):
        self.doc.add_heading(t, level=2)

    def p(self, t, **kw):
        return texte(self.doc.add_paragraph(), t, **kw)

    def puces(self, items):
        for it in items:
            par = self.doc.add_paragraph(style="List Bullet")
            par.paragraph_format.space_after = Pt(3)
            texte(par, it)

    def encadre(self, titre, items):
        t = self.doc.add_table(rows=1, cols=1)
        t.alignment = WD_TABLE_ALIGNMENT.CENTER
        c = t.cell(0, 0)
        ombrer(c, FOND)
        marges_cellule(c, 0.35)
        par = c.paragraphs[0]
        texte(par, titre, gras=True, taille=12, couleur=MARINE)
        for it in items:
            par = c.add_paragraph(style="List Bullet")
            par.paragraph_format.space_after = Pt(3)
            texte(par, it)
        self.doc.add_paragraph().paragraph_format.space_after = Pt(2)

    def tableau(self, entetes, lignes, largeurs, note=None, taille=10):
        t = self.doc.add_table(rows=1, cols=len(entetes))
        t.alignment = WD_TABLE_ALIGNMENT.CENTER
        t.autofit = False
        bordures_horizontales(t)
        for j, e in enumerate(entetes):
            c = t.rows[0].cells[j]
            ombrer(c, FOND)
            texte(c.paragraphs[0], e, gras=True, taille=taille, couleur=MARINE)
        for ligne in lignes:
            cells = t.add_row().cells
            for j, v in enumerate(ligne):
                texte(cells[j].paragraphs[0], str(v), taille=taille)
        for row in t.rows:
            for j, w in enumerate(largeurs):
                row.cells[j].width = Cm(w)
                for par in row.cells[j].paragraphs:
                    par.paragraph_format.space_after = Pt(1)
                    par.paragraph_format.line_spacing = 1.0
        if note:
            par = self.doc.add_paragraph()
            par.paragraph_format.space_before = Pt(3)
            texte(par, note, italique=True, taille=9, couleur=GRIS)
        else:
            self.doc.add_paragraph().paragraph_format.space_after = Pt(2)
        return t

    def enregistrer(self):
        try:
            self.doc.save(SORTIE)
            print("Écrit :", SORTIE)
        except PermissionError:   # ouvert dans Word
            autre = SORTIE.with_name(SORTIE.stem + "_maj.docx")
            self.doc.save(autre)
            print("Document ouvert dans Word ; écrit :", autre)



# ── Contenu (période 2014-2025) ─────────────────────────────────────────────
def en_bref(s, pf, e, rc):
    coh = rc["coh"]
    s.encadre("En bref", [
        f"Entre 2014 et 2023, les naissances par femme mesurées au recensement baissent de "
        f"{fr(100 * (1 - rc['icf23'] / rc['icf14']), 0)} % (de {fr(rc['icf14'], 2)} à {fr(rc['icf23'], 2)}), "
        "comme l'ICF de l'Insee ; jusqu'en 2025, celui-ci perd 22 %. Le recensement, cent fois plus riche en "
        "naissances que l'enquête SRCV, sert de référence pour décomposer la baisse ; aucun facteur ne "
        "l'explique à lui seul.",
        f"Le premier facteur est le **recul de la vie en couple** : {fr(rc['couple'], 0)} % de la baisse. "
        f"À 25-29 ans, {fr(coh[('Femmes', '2023', 'En couple')], 0)} % des femmes vivent en couple en 2023, "
        f"contre {fr(coh[('Femmes', '2014', 'En couple')], 0)} % en 2014. Le recul touche tous les milieux et "
        "tous les territoires, un peu plus les zones tendues : la tension immobilière en expliquerait "
        f"{fr(rc['tension_bas'], 1)} à {fr(rc['tension_haut'], 1)} % de la baisse des naissances.",
        "Le **logement** ne pèse presque rien dans la baisse. Au recensement, les surfaces des couples ne "
        "rétrécissent pas, et à âge et nombre d'enfants donnés leur logement a même évolué dans le sens de "
        f"plus de naissances ({fr(rc['logement'], 0)} %) ; SRCV, qui voyait les couples sans enfant logés "
        "sous 50 m² passer de 15 à 19 %, attribuait 4 à 19 % de la baisse aux petites surfaces. Une "
        "contrainte existe pourtant, **à la marge d'une pièce** : les couples sans enfant qui n'ont pas la "
        "place d'un enfant ont nettement moins de premières naissances, aujourd'hui comme dans les années suivantes.",
        f"Le barème de la **politique familiale** est devenu moins généreux : en euros constants, "
        f"un enfant de plus rapporte {fr(pf['perte'], 0)} € de moins par an qu'avec le barème de "
        f"2014 ({fr(-pf['perte_pct'], 0)} %), pour les trois quarts à cause de la PAJE. L'**ERFS**, avec "
        f"{fr(e['naissances'], 0)} naissances de 2005 à 2023, dix fois plus que SRCV, montre qu'une fois "
        "contrôlé le report des naissances, l'effet du barème est **positif mais non significatif** : "
        f"{fr(rc['pf'], 0)} à {fr(rc['pf2'], 0)} % de la baisse selon la période d'estimation. Mesurés sur "
        "toute l'enfance, **ni les prestations ni le quotient familial** n'ont d'effet mesurable ; l'**offre "
        "d'accueil** du jeune enfant, à peu près stable rapportée aux femmes de 20 à 39 ans, n'explique pas "
        "non plus la baisse.",
        "Les **inégalités entre femmes et hommes** dans le couple ont reculé pendant la baisse. La "
        "réforme du **congé parental** de 2015 a ramené les mères plus tôt vers l'emploi, sans relais "
        "des pères et sans baisse des naissances ; c'est la précarité de l'emploi des femmes qui va "
        "avec moins de naissances.",
        f"Près de la moitié de la baisse ({fr(rc['reste'], 0)} %) reste inexpliquée : à âge donné, les couples "
        "sans enfant en ont **moins souvent un premier**, et ce recul se répercute sur les rangs suivants. "
        "L'âge des couples n'y est pour rien. Le désir d'enfant (en net recul selon l'Ined) et la confiance "
        "en l'avenir sont les pistes.",
    ])


def contexte(s):
    s.h1("1. Le point de départ")
    s.p("L'indicateur conjoncturel de fécondité (ICF) est passé de 2,00 enfants par femme en "
        "2014 à 1,56 en 2025, son niveau le plus bas depuis la fin de la Première Guerre "
        "mondiale, soit une baisse de 22 %. En 2025, les décès ont dépassé les naissances pour "
        "la première fois depuis la fin de la Seconde Guerre mondiale (Insee Première n° 2087).")
    s.p("Nous avons cherché à mesurer ce que le logement, puis la politique familiale, "
        "expliquent de cette baisse, à partir de l'enquête Statistiques sur les ressources et "
        "conditions de vie (SRCV) de l'Insee : six vagues, 2014, 2018 puis chaque année de 2022 "
        "à 2025. Le champ principal compte 19 645 couples dont la femme a 15 à 49 ans, et 1 519 "
        "naissances. Pour la politique familiale, l'enquête Revenus fiscaux et sociaux (ERFS) "
        "de 2005 à 2023 apporte dix fois plus de naissances (section 4.6).")
    s.p("Le recensement de la population (fichiers détail de 2014, 2019 et 2023 : de 1,8 à 2,3 "
        "millions de couples et de 143 000 à 202 000 naissances par millésime) mesure le logement en "
        "pièces et en tranches de surface, mais ni le revenu ni le coût du logement. Il sert de "
        "référence pour décomposer la baisse : les naissances par femme y sont la somme des taux de "
        "naissance par âge, de 15 à 49 ans, et leur baisse se partage entre la part des femmes en couple "
        "à âge donné, le taux de naissance des couples et celui des femmes hors couple (section 2).")
    s.p("La méthode est la même pour chaque facteur. Un modèle estime le lien entre ce facteur "
        "et la probabilité d'une naissance, toutes choses égales par ailleurs ; on donne ensuite "
        "aux couples de 2025 la valeur que ce facteur avait en 2014, et l'on mesure de combien "
        "leur natalité aurait été plus forte. Rapporté à la baisse de l'ICF, cet écart donne la "
        "« part de la baisse » imputable au facteur. Ces parts sont des bornes hautes : elles "
        "lisent comme causale une association qui ne l'est pas forcément.")


def vue_ensemble(s, pf, e, rc):
    s.h1("2. Ce qui explique la baisse : vue d'ensemble")
    s.p("La figure 1 décompose la baisse des naissances par femme mesurée au recensement entre 2014 "
        "et 2023. Trois termes d'abord : la part des femmes en couple à âge donné, le taux de naissance "
        "des couples et celui des femmes hors couple. Le terme des couples se partage ensuite entre le "
        "logement (la répartition des couples de 2014 par statut d'occupation, surface et place pour un "
        "enfant, à âge et nombre d'enfants donnés), le barème de la politique familiale (effet estimé "
        "dans l'ERFS sur la même période), l'offre d'accueil du jeune enfant et un reste.")
    s.doc.add_picture(str(ICI / "graph_parts_baisse_recensement.png"), width=Cm(16))
    s.doc.paragraphs[-1].alignment = WD_ALIGN_PARAGRAPH.CENTER
    par = s.doc.add_paragraph()
    texte(par, "Figure 1 — Part de la baisse des naissances par femme entre 2014 et 2023 associée à "
          "chaque facteur, au recensement. ", gras=True, taille=9.5)
    texte(par, "Le logement, de signe contraire, part à gauche de zéro ; fourchettes sous les segments. "
          "Les parts sont des bornes hautes : elles lisent comme causales des associations.",
          italique=True, taille=9.5, couleur=GRIS)
    sr = rc["srcv"]
    zero = lambda x: "≈ 0" if abs(x) < 0.5 else f"{fr(x, 0)} %"
    s.tableau(
        ["Facteur", "Recensement 2014-2023", "SRCV 2014-2025", "Lecture"],
        [["Recul de la vie en couple", f"{fr(rc['couple'], 0)} %", f"{fr(sr['Recul de la vie en couple'], 0)} %",
          "Moins de femmes en couple à âge donné, dans tous les milieux ; dont "
          f"{fr(rc['tension_bas'], 1)} à {fr(rc['tension_haut'], 1)} % liés à la tension immobilière"],
         ["Logement : surface, place, statut",
          f"{fr(rc['logement'], 0)} % ({fr(rc['log_bas'], 0)} à {fr(rc['log_haut'], 0)})",
          f"{fr(sr['Logement : petites surfaces'], 0)} % (4 à 19)",
          "Au recensement, les surfaces ne rétrécissent pas. SRCV : petites surfaces, et −10 % pour "
          "les statuts d'occupation (moins de propriétaires non accédants, les moins féconds)"],
         ["Politique familiale (barème)", f"{fr(rc['pf'], 0)} % ({fr(rc['pf_bas'], 0)} à {fr(rc['pf_haut'], 0)})",
          f"{fr(e['dec_pf'], 0)} % ({fr(e['dec_pf_bas'], 0)} à {fr(e['dec_pf_haut'], 0)})",
          f"Effet estimé dans l'ERFS ; {fr(rc['pf2'], 0)} % ({fr(rc['pf2_bas'], 0)} à {fr(rc['pf2_haut'], 0)}) "
          "avec l'effet estimé sur 2005-2023 ; positif et non significatif"],
         ["Offre d'accueil du jeune enfant", f"{zero(rc['accueil'])} ({fr(rc['acc_bas'], 0)} à {fr(rc['acc_haut'], 0)})", "",
          "Places pour 100 femmes de 20 à 39 ans, 2019-2023 (section 4.10)"],
         ["Âge des couples", "0", f"{fr(sr['Âge des couples'], 0)} % (2 à 4)",
          "Neutre à âge donné ; à nombre d'enfants donné, il n'explique rien non plus au recensement"],
         ["Prix au m², revenu, concentration urbaine", "", "≈ 0",
          "Aucun effet à surface donnée ; la natalité n'est pas plus faible en ville"],
         ["Naissances hors couple", f"{fr(rc['hors'], 0)} %", "", "Taux des femmes qui ne vivent pas en couple"],
         ["Non expliqué", f"{fr(rc['reste'], 0)} %", f"{fr(e['dec_reste'], 0)} %",
          "Moins de premiers enfants à âge donné, ce qui se répercute sur les rangs suivants"]],
        [4.3, 2.8, 2.6, 6.5],
        note=f"Recensement : naissances par femme de {fr(rc['icf14'], 2)} (2014) à {fr(rc['icf23'], 2)} (2023) ; "
             "logement : statut × surface × place, fourchette avec chaque variable seule. SRCV : parts de "
             "la baisse de l'ICF entre 2014 et 2025 (−22 %), logement prédéterminé, seuil de surface à 60 m² "
             "pour la valeur centrale ; politique familiale : effet de l'ERFS appliqué au recul du gain d'un "
             "enfant des couples SRCV de 2025. SRCV reste la seule source qui mesure le niveau de vie.")

    s.h2("La vie en couple recule partout")
    coh, z = rc["coh"], rc["zones"]
    ecart = lambda a, b: frs(b - a, 1)
    lignes = []
    for lib, cle in (("En couple", "En couple"), ("Seules", "Seul"), ("Chez leurs parents", "Chez ses parents")):
        a, b = coh[("Femmes", "2014", cle)], coh[("Femmes", "2023", cle)]
        lignes.append([lib, f"{fr(a, 1)} %", f"{fr(b, 1)} %", ecart(a, b)])
    for lib, zone in (("En couple, cantons en zone C", "C"), ("En couple, cantons en zones A et A bis", "A et A bis")):
        a, b = z[(zone, "2014")], z[(zone, "2023")]
        lignes.append([lib, f"{fr(a, 1)} %", f"{fr(b, 1)} %", ecart(a, b)])
    a, b = coh[("Hommes", "2014", "En couple")], coh[("Hommes", "2023", "En couple")]
    lignes.append(["Hommes de 25 à 29 ans en couple", f"{fr(a, 1)} %", f"{fr(b, 1)} %", ecart(a, b)])
    s.tableau(["Femmes de 25 à 29 ans", "2014", "2023", "Écart (points)"], lignes, [7.6, 2.6, 2.6, 3.0],
              note="Recensements 2014 et 2023, France métropolitaine ; zone A/B/C majoritaire du "
                   "canton-ou-ville (zonage de 2022).")
    s.puces([
        "**Partout.** Le recul est le plus fort à 25-29 ans et presque aussi net chez les hommes. À âge "
        "donné, l'activité et le diplôme n'en expliquent rien : il touche aussi les femmes en emploi stable.",
        "**Un peu plus en zone tendue.** Au canton-ou-ville (1 975 cantons, effets canton et département × "
        f"millésime), la tension immobilière de 2014 expliquerait {fr(rc['tension_recul'][0], 0)} à "
        f"{fr(rc['tension_recul'][1], 0)} % du recul à 25-29 ans, soit {fr(rc['tension_bas'], 1)} à "
        f"{fr(rc['tension_haut'], 1)} % de la baisse des naissances.",
        "**Plutôt des célibataires que des couples empêchés.** Dans les cantons tendus, c'est la vie seule "
        "qui progresse, pas le retour chez les parents : on y voit plutôt l'arrivée de jeunes célibataires "
        "qu'une contrainte d'accès au logement.",
    ])

    s.h2("Tension, voisinage et prix")
    s.p(f"Deux tests de plus, sur une géographie fine : la commune quand le recensement la donne, sinon le "
        f"reste du canton-ou-ville ({fr(rc['unites_mixtes'], 0)} unités), puis le canton et l'aire d'attraction "
        "des villes, échelle à laquelle les départs du centre vers la périphérie s'annulent. On ajoute la "
        "tension des unités voisines, en couronnes de 0-20 et 20-50 km. La tension est soit le zonage A/B/C, "
        "soit un indice de prix au m² des logements anciens tiré de DVF+ (ventes de 2014 à 2024, à type de "
        "bien et nombre de pièces donnés), qui varie dans le temps.")
    etoile = lambda p: "\u2217\u2217" if p < 0.01 else ("\u2217" if p < 0.05 else "")
    ech = ("Mixte", "Canton-ou-ville", "Aire d'attraction")
    iss = (("Femmes de 25-29 ans en couple", "Femmes 25-29 en couple"),
           ("Femmes de 25-29 ans seules", "Femmes 25-29 seules"),
           ("Premier enfant des couples", "Premiere naissance (couples sans enfant)"))
    def ligne(src, lib, cle):
        return ["\u00a0\u00a0\u00a0" + lib] + [frs(src[(cle, e)]["effet_pts"], 2) + etoile(float(src[(cle, e)]["p"]))
                                                  for e in ech]
    lignes = ([["Zonage : 10 points de population de plus en zone tendue", "", "", ""]]
              + [ligne(rc["vz"], l, c) for l, c in iss]
              + [["Prix (DVF+) : 10 % de hausse de plus que la moyenne", "", "", ""]]
              + [ligne(rc["vp"], l, c) for l, c in iss])
    s.tableau(["Unité et voisines, 2014 → 2023 (points)", "Commune ou reste du canton", "Canton-ou-ville",
               "Aire d'attraction"], lignes, [7.0, 3.2, 3.0, 3.0], taille=9.5,
              note="Effet de la tension de l'unité et de ses voisines (somme des coefficients) sur l'évolution "
                   "depuis 2014 ; effets fixes d'unité, d'âge × millésime et de département × millésime ; "
                   "erreurs-types groupées par département ; \u2217 p < 0,05, \u2217\u2217 p < 0,01. Prix : "
                   "évolution relative, la hausse nationale étant absorbée par les effets de millésime. "
                   "Comparaison de territoires, pas un effet causal : les prix montent là où l'on veut s'installer.")
    h = rc["hausse"]["2023"]
    s.puces([
        "**Les voisines comptent peu.** Une fois le département pris en compte, la proximité d'une zone "
        "tendue ne change presque rien, et rien ne passe d'un territoire à l'autre : après contrôle de la "
        "tension et du département, les évolutions des unités voisines ne se ressemblent plus (I de Moran "
        f"des résidus, p = {fr(rc['moran_p'], 2)}).",
        "**La vie seule progresse sur place.** C'est le signal le plus solide, à toutes les échelles : plus "
        "de jeunes femmes seules dans les zones tendues, ce qui ressemble à l'arrivée de célibataires dans "
        "les grandes villes.",
        "**Les prix n'y sont pour rien.** Là où les prix ont le plus monté, la vie en couple n'a pas reculé "
        "davantage : le lien avec le zonage tient à la grande ville, pas à la hausse des prix. Pour le premier "
        "enfant, le signal est négatif mais faible, significatif à une seule échelle. Les prix réels n'ont "
        f"d'ailleurs monté que de {fr(100 * math.expm1(float(h['reelle'])), 0)} % entre 2014-2016 et 2022-2024 "
        f"({fr(100 * math.expm1(float(h['nominale'])), 0)} % en nominal, {fr(100 * math.expm1(float(h['inflation'])), 0)} % "
        f"d'inflation). La part de la tension dans la décomposition reste de {fr(rc['tension_bas'], 1)} à "
        f"{fr(rc['tension_haut'], 1)} %.",
    ])

    s.h2("Dans les couples, tout part du premier enfant")
    pa = rc["parite"]
    noms = (("1er enfant", "Premier enfant"), ("2e enfant", "Deuxième enfant"), ("3e enfant", "Troisième enfant"),
            ("4e ou plus", "Quatrième et plus"), ("Ensemble", "Ensemble"))
    s.tableau(["Part de la baisse (%)", "Taux à âge et rang donnés", "Nombre d'enfants déjà nés", "Total"],
              [[lib, fr(pa[k]["part_taux_par_parite_pct"], 0), fr(pa[k]["part_parite_pct"], 0),
                fr(float(pa[k]["part_taux_par_parite_pct"]) + float(pa[k]["part_parite_pct"]), 0)] for k, lib in noms],
              [5.6, 3.6, 3.6, 3.4],
              note="Le terme « taux des couples à âge donné », scindé entre les taux par nombre d'enfants "
                   "déjà nés et la répartition des couples selon ce nombre ; couples de la famille principale "
                   "(47 % de la baisse, 53 % pour tous les couples) ; enfants présents au logement, sous-estimés "
                   "après 40 ans.")
    s.p("À âge donné, les couples sans enfant en ont moins souvent un, et c'est le cœur de la baisse. Il en "
        "reste donc plus sans enfant à chaque âge : les premières naissances baissent peu, les deuxièmes et "
        "troisièmes davantage. Trois recensements ne disent pas s'il s'agit d'un report ou d'un renoncement. "
        f"L'âge des couples, lui, ne joue pas : les femmes en couple ont {fr(rc['age23'], 1)} ans en moyenne en "
        f"2023 contre {fr(rc['age14'], 1)} en 2014, parce que les plus jeunes vivent moins en couple, et à nombre "
        f"d'enfants donné l'âge n'explique rien du recul du taux des couples ({fr(rc['age_parite'], 0)} %). "
        "Les 4 % que SRCV lui attribuait ne se retrouvent pas.")

    s.h2("Par diplôme de la femme")
    s.p("Le diplôme a l'avantage de ne pas dépendre de la vie en couple. Le tableau refait la "
        "décomposition au recensement dans chaque groupe, sur les femmes de 25 à 49 ans (avant 25 ans, "
        "beaucoup étudient encore) ; les parts sont rapportées à la baisse propre au groupe.")
    noms_d = {"Infra CAP": "Infra CAP", "CAP-BEP": "CAP-BEP", "Bac": "Bac", "Superieur": "Supérieur",
              "Ensemble (25-49 ans)": "Ensemble des 25-49 ans"}
    lignes = []
    for r in rc["diplomes"]:
        femmes = (f"{fr(r['part_femmes_2014_pct'], 0)} → {fr(r['part_femmes_2023_pct'], 0)} %"
                  if r["part_femmes_2014_pct"] not in ("", "NA") else "")
        lignes.append([noms_d[r["groupe"]], femmes, f"{fr(r['baisse_pct'], 0)} %", fr(r["part_vie_en_couple_pct"], 0),
                       fr(r["part_logement_pct"], 0), fr(r["part_taux_couples_hors_logement_pct"], 0),
                       fr(r["part_hors_couple_pct"], 0)])
    lignes = lignes[1:] + lignes[:1]
    s.tableau(["Diplôme (25-49 ans)", "Part des femmes", "Baisse", "Vie en couple", "Logement",
               "Taux des couples", "Hors couple"], lignes, [3.6, 2.6, 1.7, 2.1, 1.9, 2.3, 2.0], taille=9.5,
              note="Somme des taux par âge de 25 à 49 ans dans chaque groupe ; parts en % de la baisse du "
                   "groupe ; « taux des couples » : à âge donné, hors logement. Chaque groupe change de "
                   "composition à mesure que les études s'allongent : à lire avec prudence.")
    s.puces([
        "**La baisse est la plus forte chez les diplômées du supérieur**, désormais plus de la moitié des "
        "femmes de 25 à 49 ans, et elle vient surtout des taux des couples ; sans le bac, elle est faible et "
        "vient surtout du recul de la vie en couple.",
        "**Partout, le logement des couples a évolué dans le sens de plus de naissances** ; chez les moins "
        "diplômées, les naissances hors couple progressent.",
    ])

    s.h2("Par profession de la femme")
    s.p("Faute de revenu, le recensement permet un découpage par profession : la profession exercée ou, "
        "pour les chômeuses, la dernière exercée. Comme le diplôme, elle ne dépend pas de la vie en couple. "
        "Le tableau donne, pour les femmes de 25 à 49 ans, la somme des taux par âge du groupe en 2014 et en "
        "2023, et la contribution de chaque terme à sa variation, en enfants par femme.")
    noms_p = {"Cadres": "Cadres", "Professions intermediaires": "Professions intermédiaires",
              "Employees": "Employées", "Ouvrieres": "Ouvrières", "Independantes": "Indépendantes",
              "Sans activite professionnelle": "Sans activité professionnelle",
              "Ensemble (25-49 ans)": "Ensemble des 25-49 ans"}
    pr = {r["groupe"]: r for r in rc["professions"]}
    lignes = []
    for g in noms_p:
        r = pr[g]
        femmes = (f"{fr(r['part_femmes_2014_pct'], 0)} → {fr(r['part_femmes_2023_pct'], 0)} %"
                  if r["part_femmes_2014_pct"] not in ("", "NA") else "")
        lignes.append([noms_p[g], femmes, f"{fr(r['icf_2014'], 2)} → {fr(r['icf_2023'], 2)}",
                       frs(r["vie_en_couple"], 2), frs(r["logement"], 2),
                       frs(r["taux_couples_hors_logement"], 2), frs(r["hors_couple"], 2)])
    s.tableau(["Profession (25-49 ans)", "Part des femmes", "Enfants par femme", "Vie en couple", "Logement",
               "Taux des couples", "Hors couple"], lignes, [3.8, 2.3, 2.5, 1.9, 1.8, 2.0, 1.9], taille=9.5,
              note="Somme des taux par âge de 25 à 49 ans du groupe, 2014 → 2023 ; les quatre dernières colonnes "
                   "sont les contributions à sa variation, en enfants par femme (elles s'additionnent aux "
                   "arrondis près). Profession : PCS 2003 en 2014, PCS 2020 en 2023. « Sans activité "
                   "professionnelle » : inactives, étudiantes, chômeuses n'ayant jamais travaillé, dont des "
                   "mères qui ont cessé de travailler ; ce groupe dépend en partie des naissances.")
    hors = [abs(float(pr[g]["vie_en_couple"])) for g in noms_p
            if g not in ("Sans activite professionnelle", "Ensemble (25-49 ans)")]
    ecart = lambda a: float(pr["Cadres"][a]) - float(pr["Employees"][a])
    s.puces([
        "**Le recul de la vie en couple coûte presque autant d'enfants dans chaque groupe** "
        f"({fr(min(hors), 2)} à {fr(max(hors), 2)} par femme) ; l'écart vient des taux des couples : "
        f"{fr(pr['Cadres']['taux_couples_hors_logement'], 2)} enfant par femme chez les cadres, "
        f"{fr(pr['Professions intermediaires']['taux_couples_hors_logement'], 2)} dans les professions "
        f"intermédiaires, {fr(pr['Employees']['taux_couples_hors_logement'], 2)} chez les employées.",
        f"**Les écarts se resserrent** : {fr(ecart('icf_2014'), 2)} enfant par femme séparait cadres et "
        f"employées en 2014, {fr(ecart('icf_2023'), 2)} en 2023. C'est la lecture du diplôme : la baisse est "
        "plus forte en haut de l'échelle, et elle passe par les couples.",
    ])

    s.h2("Par quartile de niveau de vie, dans SRCV")
    s.p("Pour le niveau de vie lui-même, il faut revenir à SRCV, sur 2014-2025. La figure 2 refait le calcul de SRCV dans chaque quartile de niveau de vie du ménage "
        "des femmes de 15 à 49 ans, hors prestations ; chaque facteur est mesuré sur les seules femmes ou "
        "les seuls couples du quartile, sauf l'âge des couples, mesuré au niveau national puis appliqué à "
        "chaque groupe. Toutes les barres sont rapportées à la baisse nationale (−22 %) : une contribution "
        "négative part à gauche de zéro. Cette variante garde les petites surfaces et l'âge des couples, "
        "que le recensement ne retrouve pas.")
    s.doc.add_picture(str(ICI / "graph_parts_icf_quartiles.png"), width=Cm(16))
    s.doc.paragraphs[-1].alignment = WD_ALIGN_PARAGRAPH.CENTER
    par = s.doc.add_paragraph()
    texte(par, "Figure 2 — Part de la baisse de l'ICF entre 2014 et 2025 associée à chaque "
          "facteur, par quartile de niveau de vie (SRCV). ", gras=True, taille=9.5)
    texte(par, "Parts de la baisse nationale de l'ICF ; le « non expliqué » suppose que chaque "
          "quartile a baissé comme la moyenne. Le trait pointillé marque 100 %.",
          italique=True, taille=9.5, couleur=GRIS)
    s.puces([
        "**Les classes moyennes ont le plus perdu** (section 4.4), et avec l'effet estimé dans "
        f"l'ERFS, c'est là que le barème pèse le plus : de {fr(e['q_min'], 0)} à "
        f"{fr(e['q_max'], 0)} % de la baisse selon le quartile, ou de +{fr(e['q0523_min'], 0)} à "
        f"+{fr(e['q0523_max'], 0)} % avec l'effet estimé sur 2005-2023, le plus en Q3, sans être significatif.",
        "**Le recul de la vie en couple atteint 66 % en Q1**, contre 26 à 33 % ailleurs, mais "
        "c'est surtout un effet de classement. Une femme qui ne vit pas en couple n'a qu'un "
        "revenu dans son ménage et tombe en Q1 : c'est la vie hors couple qui classe en Q1, "
        "et non un revenu modeste qui empêche de se mettre en couple. Le résultat est le même avec des "
        "seuils de quartile fixés en 2014.",
    ])


def logement(s):
    s.h1("3. Le logement")
    s.h2("3.1 Les conditions de logement des jeunes")
    s.puces([
        "Entre 2014 et 2025, les locataires de 20 à 39 ans ont perdu de 1 à 6 m² selon l'âge "
        "(de −2 % à −8 %), alors que leur taux d'effort reculait de 1,4 à 4,8 points : ils ont "
        "perdu de l'espace, pas du pouvoir d'achat.",
        "Les propriétaires accédants ont gardé leurs surfaces et vu leur taux d'effort baisser "
        "de 4 à 8 points, grâce aux taux d'intérêt bas.",
        "La surface moyenne des couples en âge d'avoir des enfants a peu varié (de 102,8 à "
        "100,9 m²), mais la médiane a perdu 6 m², et la part des couples sans enfant logés sous "
        "50 m² est passée de 14,6 % à 19,1 %.",
        "Le **recensement** ne confirme pas ce rétrécissement : la part des couples logés sous 60 m² ne "
        "bouge pas (13,8 % en 2014, 13,7 % en 2023), et celle des couples sans enfant qui n'ont pas la "
        "place d'un enfant recule (de 26,6 % à 24,5 %).",
    ])
    s.h2("3.2 Surface et naissance")
    s.puces([
        "Dix mètres carrés de plus sont associés à une probabilité de naissance plus élevée de "
        "0,34 point (environ +4 %), et de 0,59 point pour le premier enfant.",
        "Le **prix au m²** n'a aucun effet à surface donnée, et le **revenu** non plus, à condition "
        "de le mesurer avant la naissance et hors prestations.",
        "Pour le premier enfant, la relation prend la forme d'un **seuil** : sous 50 m², la "
        "probabilité d'une première naissance est inférieure de 9 points (sur un taux moyen de "
        "13,8 %). Le seuil se situe entre 45 et 60 m² ; au-dessus, la surface ne départage plus "
        "rien.",
        "Pour le premier enfant, les accédants ont un avantage de 5 points sur les locataires, "
        "que ni l'âge, ni le revenu, ni la catégorie sociale n'expliquent.",
        "Ces résultats résistent à l'âge du conjoint, au type de logement, à un indice de prix "
        "local (DVF), au double comptage des naissances et à la mesure de l'urbanisation.",
    ])
    s.h2("3.3 Contrainte ou choix ?")
    s.p("Le panel suit les mêmes couples d'une vague à l'autre. La surface y est liée à la "
        "naissance récente (+0,26 point) mais ne prédit pas significativement la suivante "
        "(+0,09 point, intervalle de −0,14 à +0,31). L'association ressemble donc davantage à un "
        "logement choisi en vue d'un projet d'enfant qu'à une contrainte qui empêcherait les "
        "naissances, sans que le panel, trop court, puisse exclure un effet causal. La "
        "géographie va dans le même sens : les logements urbains sont plus petits, mais la "
        "fécondité n'est pas plus faible en ville.")
    s.p("La place en pièces nuance ce verdict. Mesuré avec la norme de peuplement de l'Insee, le manque "
        "de place pour un enfant de plus prédit des naissances futures moins nombreuses : −35 % pour un "
        "premier enfant (p = 0,01), −39 % chez les parents à qui une pièce manque déjà. Le recensement le "
        "confirme aux trois dates : sans cette place, la probabilité d'un premier enfant est inférieure de "
        "7 à 10 points (de −65 à −79 % du taux). Une partie de l'association est donc de l'anticipation ; "
        "l'autre prend la forme d'une contrainte à la marge d'une pièce. Elle pèse sur les naissances de "
        "chaque couple concerné, mais presque pas sur la baisse : la part des couples sans cette place n'a "
        "pas augmenté.")
    s.h2("3.4 Le modèle théorique")
    s.p("Un modèle à générations imbriquées formalise la contrainte d'espace : le jeune adulte "
        "achète un logement, puis décide de sa fécondité dans ce logement. Ses prédictions en "
        "coupe se vérifient (la surface compte, pas son prix ; le revenu n'agit qu'à travers la "
        "surface), mais pas la prédiction centrale d'ordre temporel. Calibré, le canal d'espace "
        "pur est faible (élasticité de 0,11, contre 0,4 dans les données), ce qui plaide aussi "
        "pour la lecture « choix ».")


def politique_familiale(s, pf, gains, instr, quart, e):
    s.h1("4. La politique familiale")
    s.h2("4.1 Ce que montrent les prestations reçues")
    s.puces([
        "Pour les couples qui viennent d'avoir un enfant, le poids des prestations familiales "
        "dans le revenu a reculé entre 2014 et 2025 : de 6,7 % à 3,8 % au premier enfant, de "
        "10,4 % à 7,8 % au deuxième, de 14,7 % à 13,2 % au troisième ou plus.",
        "Le quotient familial rapporte 84 € par an au premier quintile de revenu, contre 1 928 € "
        "au dernier ; 86 % des ménages du premier quintile n'en tirent rien.",
        "Le maintien en emploi des mères de jeunes enfants dépend d'abord du diplôme (84 % en "
        "emploi pour les plus diplômées, 35 % pour les moins diplômées).",
    ])
    s.h2("4.2 Mesurer l'incitation, comme pour le logement")
    s.p("Les prestations reçues ne peuvent pas entrer telles quelles dans le modèle : c'est la "
        "naissance qui les déclenche. Nous avons donc calculé, pour chaque couple et avant la "
        "naissance, ce qu'un enfant de plus lui rapporterait selon le barème de l'année : "
        "allocations familiales, complément familial, allocation de base et prime de naissance "
        "de la PAJE, et gain de quotient familial. Le calcul utilise OpenFisca, le modèle libre "
        "du système socio-fiscal français, sur le revenu, l'activité des parents et l'âge des "
        "enfants déjà nés.")
    s.tableau(
        ["Gain d'un enfant supplémentaire, couples de 2025", "Barème 2014", "Barème 2025",
         "Écart"],
        [[lib, f"{fr(g[2014], 0)} €", f"{fr(g[2025], 0)} €",
          f"{fr(100 * (g[2025] / g[2014] - 1), 0)} %"] for lib, g in gains],
        [7.6, 2.8, 2.8, 2.8],
        note="Euros constants de 2025 par an, première année de l'enfant (prime de naissance "
             "comprise). Le barème de 2014 est appliqué aux mêmes couples, revenus ramenés en "
             "euros de 2014 : l'écart mesure ce qui va au-delà de l'indexation sur les prix. "
             "Couples supposés mariés.")
    s.h2("4.3 Pourquoi un tel recul ? Les trois instruments")
    s.p("La politique familiale passe par trois canaux : les prestations monétaires, les "
        "baisses d'impôt et les services en nature. Le tableau rend aux couples de 2025 un seul "
        "instrument du barème de 2014, les autres restant à leur niveau de 2025.")
    s.tableau(
        ["Instrument", "Barème 2014", "Barème 2025", "Écart", "Part de la baisse de l'ICF"],
        [[lib, f"{fr(r['gain_bareme'], 0)} €", f"{fr(r['gain_2025'], 0)} €",
          f"{fr(-r['ecart_gain'], 0)} €",
          f"{fr(r['part_de_la_baisse_pct'], 0)} % ({fr(r['part_ic_bas'], 0)} à "
          f"{fr(r['part_ic_haut'], 0)})"] for lib, r in instr]
        + [["Offre d'accueil (places pour 100 femmes de 20 à 39 ans, 2019 et 2023)", "16,8", "16,2",
            "−0,6", "≈ 0 (section 4.10)"]],
        [6.1, 2.2, 2.2, 2.3, 3.4],
        note="Gain annuel d'un enfant supplémentaire, euros constants de 2025 ; part de la "
             "baisse de l'ICF 2014-2025 et intervalle de confiance à 95 %. Les sous-totaux "
             "« dont » s'ajoutent à la ligne des prestations monétaires.")
    s.puces([
        "**Les prestations monétaires portent presque tout le recul** (94 %), et d'abord la "
        "**PAJE** : son "
        "allocation de base a été réduite en 2014 (création d'un taux partiel pour les revenus "
        "intermédiaires), puis son montant et ses plafonds ont été alignés en 2018 sur ceux, "
        "plus bas, du complément familial. Pour les enfants de rang deux ou plus s'ajoute la "
        "modulation des allocations familiales selon le revenu, en 2015.",
        "**Les baisses d'impôt** n'ont guère bougé en moyenne : le plafond du quotient "
        "familial avait été abaissé en 2013 et 2014, avant notre période, et il est depuis "
        "indexé. Les écarts entre quartiles sont détaillés ci-dessous.",
        "**L'offre d'accueil** n'a guère bougé : rapportée aux femmes de 20 à 39 ans, elle passe de "
        "16,8 à 16,2 places entre les recensements de 2019 et 2023, et le taux de couverture monte "
        "surtout parce que les enfants de moins de 3 ans sont moins nombreux ; la dépense publique "
        "d'accueil a continué de croître (17,5 milliards d'euros en 2024). Elle n'explique pas la baisse "
        "(section 4.10), même si Saudubray (2026) juge ce volet le plus efficace à long terme.",
    ])
    s.h2("4.4 Qui a perdu ? Lecture par quartile de niveau de vie")
    s.p("Les réformes n'ont pas touché tous les couples de la même façon. La figure 4 et le "
        "tableau répartissent le recul du gain d'un enfant supplémentaire par quartile de "
        "niveau de vie, mesuré avant la naissance et hors prestations.")
    s.doc.add_picture(str(ICI / "graph_pf_quartiles.png"), width=Cm(14))
    s.doc.paragraphs[-1].alignment = WD_ALIGN_PARAGRAPH.CENTER
    par = s.doc.add_paragraph()
    texte(par, "Figure 4 — Recul du gain d'un enfant supplémentaire entre le barème de 2014 et "
          "celui de 2025, par quartile de niveau de vie. ", gras=True, taille=9.5)
    texte(par, "Couples de 2025, euros constants de 2025 par an. Sous chaque barre : l'écart "
          "total et l'effet estimé sur la natalité (ordre de grandeur, non significatif).",
          italique=True, taille=9.5, couleur=GRIS)
    s.tableau(
        ["Quartile", "Barème 2014", "Barème 2025", "Écart", "dont PAJE", "dont AF et CF",
         "dont quotient familial", "Effet estimé sur la natalité"],
        [[r["q"], f"{fr(r['gain_bareme_ref'], 0)} €", f"{fr(r['gain_2025'], 0)} €",
          f"{fr(r['ecart'], 0)} € ({fr(r['ecart_pct'], 0)} %)", f"{fr(r['ecart_paje'], 0)} €",
          f"{fr(r['ecart_af_cf'], 0)} €", f"{fr(r['ecart_qf'], 0)} €",
          f"{fr(-r['natalite_supplementaire_pct'], 1)} %"] for r in quart],
        [1.7, 1.7, 1.7, 3.1, 1.7, 1.7, 1.8, 2.2], taille=9,
        note="Q1 : le quart des couples au niveau de vie le plus faible ; Q4 : le plus élevé. "
             "Effet estimé : recul de la natalité du quartile que prédit le modèle si l'on "
             "passe du barème de 2014 à celui de 2025.")
    s.puces([
        "**Les classes moyennes ont perdu le plus** : 1 600 à 1 800 € par an en Q2 et Q3, soit "
        "un quart à un tiers de l'incitation, presque entièrement par la PAJE, dont les "
        "plafonds de 2014 et 2018 visent les revenus intermédiaires.",
        "**Les plus modestes sont protégés** : sous les plafonds, ils gardent l'essentiel de "
        "la PAJE (−11 %). **Les plus aisés** n'en touchaient déjà presque plus en 2014 ; ils "
        "perdent surtout par la modulation des allocations familiales de 2015 (−14 %).",
        "**Le quotient familial** recule de 450 € en Q2, non parce que la politique familiale "
        "a été réduite, mais parce que l'impôt a baissé pour tous (première tranche ramenée "
        "de 14 % à 11 % en 2020, décote renforcée) : ces couples paient moins d'impôt, enfant "
        "ou non, mais une demi-part de plus leur rapporte moins. En Q3 et Q4, il progresse "
        "légèrement.",
        "Côté natalité, le modèle estimé dans SRCV prédit un recul de l'ordre de 5 à 8 % dans "
        "les classes moyennes et de 1 à 2 % aux extrémités. La natalité mesurée recule dans "
        "tous les quartiles, sans lien net avec l'ampleur des pertes ; avec 60 à 130 naissances "
        "par quartile et la rupture de mesure de 2022, cette comparaison n'est pas concluante. "
        "L'ERFS ne confirme pas cet effet (section 4.6).",
    ])
    s.h2("4.5 L'effet sur la natalité estimé dans SRCV")
    s.p("Le gain simulé dépend du revenu, de l'activité et des enfants déjà nés, qui ont leur "
        "propre lien avec la natalité. Pour isoler l'effet du barème, le modèle contrôle le gain "
        "qu'aurait procuré un barème fixe (celui de 2014) : seule reste la variation créée par "
        "les réformes, qui ont touché des familles différentes à des dates différentes. Sans ce "
        "contrôle, l'effet sort même négatif, ce qui montre qu'il est indispensable.")
    s.puces([
        f"Mille euros de gain annuel en plus vont avec une probabilité de naissance plus élevée "
        f"de {fr(pf['ame14'], 2)} point (environ +{fr(pf['ame14_rel'], 0)} %), mais l'effet "
        f"n'est pas significatif (p = {fr(pf['p14'], 2)}).",
        f"Il porte sur les naissances de rang deux ou plus (+{fr(pf['ame14_r2'], 2)} point, "
        f"p = {fr(pf['p14_r2'], 2)}) ; il est nul pour le premier enfant.",
        f"Rendre aux couples de 2025 le barème de 2014 relèverait leur natalité de "
        f"{fr(pf['rel14'], 1)} %, soit {fr(pf['part14'], 0)} % de la baisse de l'ICF. "
        f"L'intervalle de confiance va de {fr(pf['bas14'], 0)} % à +{fr(pf['haut14'], 0)} % : "
        "on ne peut ni exclure un effet nul, ni exclure un effet important. Avec 1 519 "
        "naissances, SRCV ne permet pas de trancher.",
    ])
    s.p("Une approche macroéconomique donne un ordre de grandeur plus faible. Selon Saudubray "
        "(2026), 0,5 point de PIB de dépenses familiales en plus va avec 0,05 enfant par femme "
        "à long terme dans les pays de l'OCDE. Les prestations du risque famille sont passées "
        "d'environ 2,4 % du PIB en 2016 à 2,2 % en 2023 : appliqué à ce recul, ce coefficient "
        "donne environ −0,02 enfant par femme, soit 5 % de la baisse.")
    erfs(s, pf, e)


def erfs(s, pf, e):
    s.h2("4.6 L'ERFS, dix fois plus de naissances")
    s.p("L'enquête Revenus fiscaux et sociaux (ERFS) apparie l'enquête Emploi aux déclarations "
        f"de revenus et aux prestations versées. De 2005 à 2023, elle compte {fr(e['couples'], 0)} "
        f"couples dont la femme a 15 à 49 ans et {fr(e['naissances'], 0)} naissances, et sa série "
        "annuelle commence huit ans avant les réformes. Le gain d'un enfant de plus y est simulé "
        "avec OpenFisca pour chaque couple, à partir des revenus de chaque conjoint, du statut "
        "conjugal observé et de l'âge des enfants déjà nés, sous le barème de son année, sous "
        "celui de 2014 et sous ceux de 2013 et 2019 pour mesurer l'exposition aux réformes. La "
        "simulation suit les montants observés : allocations familiales corrélées à "
        f"{fr(e['cor_min'], 2)}-{fr(e['cor_max'], 2)} avec les montants versés, PAJE simulée en "
        "recul de 50 % entre 2014 et 2023 comme les prestations petite enfance observées. Le "
        f"gain d'un enfant passe de {fr(e['gain14'], 0)} € par an en 2014 à {fr(e['gain23'], 0)} € "
        f"en 2023 (euros de 2023, {fr(100 * (e['gain23'] / e['gain14'] - 1), 0)} %).")
    s.tableau(
        ["Effet de 1 000 € de gain annuel (points)", "ERFS 2005-2023", "ERFS 2014-2023",
         "SRCV 2014-2025"],
        [[lib, *[f"{frs(e['eff'][(per, ech)][0], 2)} (p = {fr(e['eff'][(per, ech)][1], 2)})"
                 for per in ("2005-2023", "2014-2023")],
          f"{fr(pf['srcv'][ech][0], 2)} (p = {fr(pf['srcv'][ech][1], 2)})"]
         for lib, ech in (("Ensemble", "Ensemble"), ("Premier enfant", "1er enfant"),
                          ("Rangs 2 et plus", "Rang 2 et plus"))]
        + [["Ensemble, gain égal à 1 % du revenu",
            *[f"{frs(e['eff_rel'][(per, 'Ensemble')][0], 2)} (p = {fr(e['eff_rel'][(per, 'Ensemble')][1], 2)})"
              for per in ("2005-2023", "2014-2023")], "–"]]
        + [["Naissances", fr(e['naissances'], 0), fr(e['naissances_1423'], 0), "1 519"]],
        [5.2, 3.6, 3.6, 3.8], taille=10,
        note="ERFS : modèles linéaires pondérés de la probabilité de naissance, gain et gain au "
             "barème fixe de 2014, effets d'année propres à chaque cellule décile de niveau de vie "
             "× nombre d'enfants × âge de la femme, effets fixes d'âge, d'âge du benjamin, de "
             "diplôme, de statut conjugal et d'occupation, de taille d'unité urbaine et de région ; "
             "p calculé avec la plus prudente des erreurs-types robuste et groupée. Gain en % : "
             "revenu du ménage hors prestations. SRCV : probits, effets marginaux moyens (section 4.5).")
    t = lambda spec, per="2005-2023", mes="Gain et gain a bareme fixe": float(e["temp"][(spec, mes, per)]["effet_pts"])
    a = e["age"]
    COMMUNS = "Effets d'annee communs"
    s.puces([
        "**Le report des naissances masquait l'effet.** Entre 2012-2014 et 2021-2023, les "
        f"naissances reculent de {fr(-float(a['(-Inf,24]']['evolution_taux_pct']), 0)} à "
        f"{fr(-float(a['(24,29]']['evolution_taux_pct']), 0)} % avant 30 ans et progressent de "
        f"{fr(float(a['(34,39]']['evolution_taux_pct']), 0)} à {fr(float(a['(39, Inf]']['evolution_taux_pct']), 0)} % "
        "après 35 ans, alors que les couples plus âgés perdent le plus au barème "
        f"({fr(float(a['(34,39]']['recul_gain_euros']), 0)} à {fr(float(a['(39, Inf]']['recul_gain_euros']), 0)} € "
        f"par an, contre {fr(float(a['(29,34]']['recul_gain_euros']), 0)} à "
        f"{fr(float(a['(24,29]']['recul_gain_euros']), 0)} € avant 35 ans). Avec des effets d'année "
        f"communs à tous les couples, l'effet tombait à {frs(t(COMMUNS), 2)} point "
        f"sur 2005-2023 et à {frs(t(COMMUNS, '2014-2023'), 2)} sur 2014-2023 ; "
        "avec des effets d'année propres à chaque décile, nombre d'enfants et âge, il est positif "
        "dans toutes les spécifications. Le test placebo, lui, ne les départage pas : toutes le passent.",
        f"**Un effet positif, non significatif.** Mille euros de gain annuel vont avec "
        f"{frs(e['eff'][('2005-2023', 'Ensemble')][0], 2)} point de probabilité de naissance "
        f"sur 2005-2023 (p = {fr(e['eff'][('2005-2023', 'Ensemble')][1], 2)}), et "
        f"{frs(e['eff'][('2014-2023', 'Ensemble')][0], 2)} sur 2014-2023 ; un gain égal à 1 % du "
        f"revenu, avec {frs(e['eff_rel'][('2005-2023', 'Ensemble')][0], 2)} point. Un effet de "
        f"{fr(e['mde'], 2)} point, {fr(100 * e['mde'] / e['taux'], 0)} % du taux de naissance, serait "
        "détecté.",
        "**Étude d'événement.** L'exposition de chaque couple aux réformes de 2013 à 2018 (gain "
        "au barème de 2019 moins gain au barème de 2013, en moyenne −800 € par an, quatre "
        "couples sur cinq perdants) est croisée avec l'année. Rien ne bouge avant les réformes "
        f"(test joint des années 2005 à 2011 : p = {fr(e['p_avant'], 2)}) ; après, les coefficients "
        f"sont plutôt positifs mais erratiques (p = {fr(e['p_apres'], 2)}).",
        "**Ce qui reste fragile.** Une seule spécification donne un effet significatif à 5 % "
        f"({frs(t('+ annee x age de la femme'), 2)} point, avec une tendance d'âge commune à tous "
        f"les rangs). En probit, l'effet 2014-2023 est nul ({frs(e['probit1423'], 2)}). Le premier "
        f"enfant donne {frs(e['eff'][('2005-2023', '1er enfant')][0], 2)} point "
        f"(p = {fr(e['eff'][('2005-2023', '1er enfant')][1], 2)}) avec les revenus de l'année de la "
        f"naissance, mais {frs(e['premier_avant'], 2)} avec ceux de l'année d'avant (panel, cinq fois "
        "moins de naissances).",
    ])
    s.tableau(
        ["Part de la baisse de l'ICF imputable au barème", "Effet estimé sur 2014-2023",
         "Effet estimé sur 2005-2023"],
        [["ERFS, baisse 2014-2023, effet commun à tous les rangs",
          *[e['part'][(per, "Ensemble, effet commun")] for per in ("2014-2023", "2005-2023")]],
         ["ERFS, baisse 2014-2023, effets par rang",
          *[e['part'][(per, "Ensemble, effets par rang")] for per in ("2014-2023", "2005-2023")]],
         ["ERFS, baisse 2014-2023, gain en % du revenu",
          *[e['part_rel'][(per, "Ensemble, effet commun")] for per in ("2014-2023", "2005-2023")]],
         ["Décomposition 2014-2025 (section 2)",
          f"{fr(e['dec_pf'], 0)} % ({fr(e['dec_pf_bas'], 0)} à {fr(e['dec_pf_haut'], 0)})",
          f"+{fr(e['dec_0523'], 0)} % ({fr(e['dec_0523_bas'], 0)} à {fr(e['dec_0523_haut'], 0)})"]],
        [7.6, 4.2, 4.2], taille=10,
        note="Intervalles à 95 % entre parenthèses. ICF de 2,00 en 2014 à 1,68 en 2023 (Insee). "
             "L'effet estimé sur 2014-2023 couvre la période des réformes et de la baisse ; celui "
             "estimé sur 2005-2023, plus précis, s'appuie aussi sur les écarts de barème d'avant "
             "2013.")
    parts = [e['part_num'][(rel, per, "Ensemble, effet commun")]
             for rel in (False, True) for per in ("2014-2023", "2005-2023")]
    ref = e['part_num'][(False, "2005-2023", "Ensemble, effet commun")]
    s.p(f"Le recul du barème, {fr(e['recul23'], 0)} € par an pour les couples de 2023 "
        f"({fr(e['recul23_pct'], 1)} % de leur revenu), expliquerait de l'ordre de "
        f"{fr(ref[0], 0)} % de la baisse de la fécondité, de {fr(min(p[0] for p in parts), 0)} à "
        f"{fr(max(p[0] for p in parts), 0)} % selon la période et la mesure, sans que l'estimation "
        f"soit significative : l'intervalle va de {fr(ref[1], 0)} à {fr(ref[2], 0)} %. Les chiffres "
        "de SRCV n'en sont pas incompatibles, mais ils étaient trop imprécis. Limites : l'ERFS donne les "
        "revenus de l'année de la naissance, qu'un congé parental fait baisser, ce qui touche de "
        "la même façon le gain et le gain de référence ; crèches, complément de mode de garde et "
        "PreParE ne sont pas simulés. L'effet local autour des plafonds de la PAJE est examiné "
        "en 4.7, la part des prestations et du quotient familial en 4.8, les inégalités entre femmes "
        "et hommes en 4.9.")


def plafonds_qf(s, pl, qf):
    s.h2("4.7 Autour des plafonds de la PAJE")
    s.p("Elmallakh (2023) compare, dans SRCV 2014-2015, les ménages juste au-dessus et juste en "
        "dessous des plafonds de l'allocation de base fixés en avril 2014 : au-dessus du plafond "
        "« zéro », la probabilité de naissance baisse de 2 points. Ce plafond n'est pas né en "
        "2014 : pour un couple à un revenu et un enfant, il reprend l'ancien plafond (35 480 € en "
        "2014), et il n'est que de 2 à 10 % plus bas dans les autres cas. Avant 2014, la falaise "
        "était donc au même endroit, et presque deux fois plus haute.")
    rep, per = pl["rep"], pl["per"]
    tests = [("Réplication 2014-2015, plafond zéro", rep["Zero 2014"]),
             ("Réplication 2014-2015, plafond moitié", rep["Moitie 2014"]),
             ("Ancien plafond, 2005-2013", per[("Ancien plafond", "2005-2013")]),
             ("Plafond zéro de 2014, 2019-2023, sans falaise", per[("Zero 2014", "2019-2023")]),
             ("Plafond zéro de 2018, 2019-2023", per[("Zero 2018", "2019-2023")])]
    s.tableau(
        ["Test, couples ayant déjà un enfant", "Falaise (€ de 2023)", "Saut des naissances (points)"],
        [[lib, fr(round(1000 * float(r["falaise_k"]), -1), 0), f"{frs(r['saut_pts'])} ({fr(r['se'])})"]
         for lib, r in tests],
        [8.6, 3.6, 3.8], taille=10,
        note="Régression sur discontinuité à ±10 k€ de ressources, droite de chaque côté du seuil, "
             "effets fixes d'année, sans pondération (la spécification d'Elmallakh) ; écarts-types "
             "entre parenthèses. Falaise : allocation de base sur 36 mois et prime de naissance "
             "perdues au passage du seuil.")
    s.puces([
        f"**Du bruit.** Année par année, les sauts varient autant que l'erreur d'échantillonnage : "
        f"écart-type de {fr(pl['sd'])} point, pour une erreur-type moyenne de {fr(pl['bruit'])}. "
        f"On trouve {fr(pl['saut15'])} points en 2015, mais aussi {fr(pl['saut23'])} en 2023, où il "
        "n'y a plus de falaise.",
        f"**Différence de discontinuités.** En réunissant les déplacements des falaises de 2014 et "
        f"de 2018, 1 000 € de droit à la PAJE changent la natalité de {frs(pl['dd'], 2)} point "
        f"(écart-type {fr(pl['dd_se'], 2)}), quand le résultat d'Elmallakh implique "
        f"{frs(pl['pente_E'], 2)}.",
        "**Limite.** L'ERFS donne les revenus de l'année, la CAF retient ceux de deux ans plus tôt : "
        "les prestations observées ne baissent presque pas aux seuils, et un vrai effet serait "
        "dilué. L'ERFS ne confirme donc pas ce résultat, sans pouvoir le réfuter. Elle se panélise "
        "toutefois sur un an : un tiers des ménages est réinterrogé l'année suivante, et 86,5 % des "
        "couples attendus se retrouvent.",
    ])

    s.h2("4.8 Prestations ou quotient familial")
    v, eff, ref = qf["val"], qf["eff"], qf["ref"]
    v23, v14 = v["2023"], v["2014"]
    s.p("Reverser l'avantage du quotient familial en prestations augmenterait-il la natalité ? "
        "Le gain de la première année sous-estime le quotient familial, qui accompagne l'enfant "
        "jusqu'à ses 20 ans quand l'allocation de base s'arrête à 3 ans. On simule donc avec "
        "OpenFisca la valeur d'un enfant de 0 à 19 ans, revenus et barème figés, actualisée à 2 % : "
        f"en 2023, {fr(v23['prestations_keur'])} k€ de prestations et {fr(v23['qf_keur'])} k€ de "
        f"quotient familial ({fr(v23['part_qf_pct'], 0)} %, contre {fr(qf['part_qf_an1'], 0)} % sur "
        "la seule première année).")
    s.tableau(
        ["Valeur d'un enfant de 0 à 19 ans, 2023", "Prestations (k€)", "Quotient familial (k€)",
         "Part du quotient"],
        [[lib, fr(v[g]["prestations_keur"]), fr(v[g]["qf_keur"]), f"{fr(v[g]['part_qf_pct'], 0)} %"]
         for lib, g in (("1er quartile de niveau de vie", "2023 Q1"), ("2e quartile", "2023 Q2"),
                        ("3e quartile", "2023 Q3"), ("4e quartile", "2023 Q4"), ("Ensemble", "2023"))],
        [6.4, 3.2, 3.6, 2.8], taille=10,
        note="Euros de 2023, actualisés à 2 %. Depuis 2014, la valeur des prestations a reculé de "
             f"{fr(100 * (1 - float(v23['prestations_keur']) / float(v14['prestations_keur'])), 0)} % "
             f"(de {fr(v14['prestations_keur'])} à {fr(v23['prestations_keur'])} k€), celle du "
             "quotient est restée stable.")
    specs = (("Référence : année × décile × enfants × âge", "Reference"),
             ("Effets d'année communs", "Effets d'annee communs"),
             ("Année × décile de niveau de vie", "Annee x decile"),
             ("Année × décile × nombre d'enfants", "Annee x decile x nombre d'enfants"))
    s.tableau(
        ["Effet de 1 000 € sur l'enfance (points), 2005-2023", "Prestations", "Quotient familial",
         "Même effet par euro"],
        [[lib, *[f"{frs(eff[k][c], 3)} ({fr(eff[k][se], 3)})"
                 for c, se in (("prestations_pts", "se_prestations"), ("qf_pts", "se_qf"),
                               ("commun_pts", "se_commun"))]] for lib, k in specs],
        [6.0, 3.4, 3.4, 3.4], taille=10,
        note="Écarts-types entre parenthèses, les plus prudents des robustes et des groupés. Modèle "
             "de la section 4.6 avec deux termes, chacun avec sa valeur au barème fixe de 2014. "
             "L'effet négatif des prestations, de signe non crédible, tient à des tendances propres "
             "au revenu, à la taille de la famille et à l'âge : il disparaît avec les effets d'année "
             "de la référence.")
    A, B = "Avantage du QF plafonne a 1 000 EUR", "Avantage du QF des enfants supprime"
    col = lambda f: [f(ref[(sc, "Ensemble")]) for sc in (A, B)]
    s.tableau(
        ["Réforme à budget constant, couples de 2023", "Avantage du QF plafonné à 1 000 €",
         "Avantage des enfants supprimé"],
        [["Recette", *col(lambda r: f"{fr(r['recette_md_eur'])} Md€")],
         ["Forfait par enfant de moins de 20 ans", *col(lambda r: f"{fr(r['forfait_eur_mois'], 0)} € par mois")],
         ["Un enfant de plus : prestations / quotient familial",
          *col(lambda r: f"+{fr(r['gain_prestations_keur'])} / −{fr(r['perte_qf_keur'])} k€")],
         ["Couples pour qui un enfant de plus vaut davantage",
          *col(lambda r: f"{fr(r['part_valeur_en_hausse_pct'], 0)} %")],
         ["Naissances, même effet par euro",
          *col(lambda r: f"{frs(100 * float(r['effet_commun_pts']) / float(r['taux_pct']), 0)} %")],
         ["Naissances, effets séparés (référence)",
          *col(lambda r: f"{frs(r['effet_naissances_pct'], 0)} % ({frs(r['bas_naissances_pct'], 0)} "
                         f"à {frs(r['haut_naissances_pct'], 0)})")]],
        [7.0, 4.6, 4.6], taille=10,
        note="Couples dont la femme a 15 à 49 ans, budget équilibré sur ce champ ; la recette est "
             "reversée en un forfait par enfant de moins de 20 ans. Intervalles à 95 % entre "
             "parenthèses. Les autres spécifications, qui reposent sur l'effet négatif des "
             f"prestations, prédisent de {frs(qf['autres_min'], 0)} à {frs(qf['autres_max'], 0)} % de "
             "naissances.")
    mod = ref[(B, "Moitie modeste (Q1-Q2)")]
    expo, dd = qf["expo"], qf["ddq"]["Reference"]
    s.puces([
        f"**Un effet commun faible et précis.** Au plus {fr(qf['haut'], 2)} point pour 1 000 € sur "
        f"l'enfance : il faudrait environ {fr(5 * round(qf['besoin'] / 5), 0)} k€ de plus par "
        f"enfant, près de {fr(10 * round(qf['besoin_pct'] / 10), 0)} % de sa valeur actuelle, pour "
        "10 % de naissances en plus.",
        "**Le plafonnement de 2012-2013.** L'avantage par demi-part passe de 2 336 € à 1 500 €. "
        f"{fr(expo['part_touches_pct'], 0)} % des couples du dernier quartile y perdent "
        f"{fr(expo['perte_touches_keur'])} k€ sur l'enfance, presque personne en dessous, sans "
        f"baisse mesurable de leurs naissances : {frs(dd['coef_pts'], 3)} point par k€ (écart-type "
        f"{fr(dd['se'], 3)}), et aucune rupture (p = {fr(qf['p_rupture'], 2)}).",
        "**Qui gagne.** En moyenne, la valeur d'un enfant de plus ne bouge presque pas : la réforme "
        "la déplace vers la moitié modeste, où elle gagne "
        f"{fr(float(mod['gain_prestations_keur']) - float(mod['perte_qf_keur']), 0)} k€ par enfant. "
        f"Cette moitié ne réagit pas davantage : {frs(mod['effet_commun_pts'], 2)} point "
        f"(± {fr(1.96 * float(mod['se_commun_pts']), 2)}).",
    ])
    s.p("Verdict : les montants des prestations et du quotient familial n'ont pas d'effet "
        "mesurable sur les naissances ; reverser l'un en l'autre ne relancerait pas la natalité. "
        "Landais (2003) trouvait déjà au quotient familial un effet positif mais extrêmement "
        "faible. Cela ne vaut ni pour l'accueil du jeune enfant et le congé parental, absents de "
        "ces mesures, ni pour l'existence même d'une politique familiale, ni pour des effets lents "
        "ou communs à toutes les familles. Limites : revenus et barème figés sur vingt ans, "
        "allocation de rentrée scolaire exclue, effet revenu des transferts sur les enfants déjà "
        "nés non compté.")


def inegalites(s, ig):
    s.h2("4.9 Inégalités entre femmes et hommes")
    t05, t23 = ig["tend"]["2005"], ig["tend"]["2023"]
    s.p("Les inégalités de revenu au sein des couples ont diminué pendant que la fécondité baissait : "
        "elles n'expliquent pas la baisse. Ce qui ressort, c'est la précarité de l'emploi des femmes, "
        "et la réforme du congé parental de 2015 n'a pas fait baisser les naissances. L'ERFS reprend "
        "pour chaque conjoint les variables de l'enquête Emploi (contrat, chômage, temps partiel et sa "
        "raison, absence pour congé parental ou de maternité), mais rien sur le partage des tâches "
        "domestiques ni sur les normes de genre.")
    s.tableau(
        ["Couples dont la femme a 15 à 49 ans", "2005", "2023"],
        [[lib, f"{fr(t05[c])} %", f"{fr(t23[c])} %"] for lib, c in (
            ("Part des femmes dans les revenus d'activité du couple", "part_femme_revenus_pct"),
            ("Femmes inactives", "femmes_inactives_pct"),
            ("Mères d'un enfant de moins de 3 ans en congé parental", "meres_conge_parental_pct"),
            ("Pères d'un enfant de moins de 3 ans en congé parental", "peres_conge_parental_pct"))],
        [11.2, 2.4, 2.4], taille=10)

    I, m = "Naissance apres l'enquete de N", ig["mod"]
    TEMP = "emploi_femmeEmploi temporaire"
    ens, conc = m[(I, "Ensemble", TEMP)], m[("Naissance concue apres l'enquete de N", "Ensemble", TEMP)]
    s.p("**L'emploi de la femme avant la naissance.** L'enquête Emploi réinterroge un tiers des ménages "
        "l'année suivante : on rapporte la situation des deux conjoints en fin d'année N à la naissance "
        f"qui suit. {fr(ens['n'], 0)} couples sont suivis, avec {fr(ens['naissances'], 0)} naissances.")
    echs = ("Ensemble", "1er enfant", "2e enfant")
    cellule = lambda e, t: f"{frs(m[(I, e, t)]['coef_pts'])} ({fr(m[(I, e, t)]['se'])})"
    s.tableau(
        ["Naissance dans l'année qui suit (points)", "Tous rangs", "1er enfant", "2e enfant"],
        [[lib, *[cellule(e, t) for e in echs]] for lib, t in (
            ("Femme en emploi temporaire (contre stable)", TEMP),
            ("Femme gagnant moins de 25 % des revenus du couple (contre 40 à 60 %)", "part_clMoins de 25 %"),
            ("Homme au chômage (contre emploi stable)", "emploi_hommeChomage"))]
        + [["Taux de naissance", *[f"{fr(m[(I, e, TEMP)]['taux_pct'])} %" for e in echs]]],
        [7.6, 2.8, 2.8, 2.8], taille=10,
        note="Écarts-types entre parenthèses ; modèles linéaires pondérés avec les contrôles de la "
             "section 4.6. Ce sont des associations : une partie de ces naissances étaient déjà en route "
             "lors de l'observation ; sur les seules naissances conçues après "
             f"({fr(conc['naissances'], 0)}), plus rien n'est significatif, la précision étant faible. Le "
             "chômage de l'homme ne joue pas, contrairement à ce que trouve la littérature européenne.")

    pe, ev = ig["pe"], ig["ev"]
    RET, NAI = "Mere en retrait (conge parental ou inactive)", "Naissance dans l'annee"
    tranches = ("12-23 mois", "24-35 mois", "36-47 mois")
    p_ret = ev["Mere en retrait, benjamin de 24-35 mois"]["p_joint_apres"]
    p_nai = ev["Naissance dans l'annee, benjamin de 12-47 mois"]["p_joint_apres"]
    groupe = pe[(NAI, "12-47 mois")]
    s.p("**La réforme du congé parental de 2015.** Pour un enfant né depuis janvier 2015, à partir de "
        "deux enfants, chaque parent peut être indemnisé 24 mois au plus : une mère seule à prendre le "
        "congé perd la troisième année, sauf si le père la prend. Pour un premier enfant, rien ne change "
        "pour la mère. On compare les familles de deux enfants ou plus à celles d'un enfant, selon que "
        "le benjamin est né avant ou depuis 2015.")
    effet = lambda iss, t: f"{frs(pe[(iss, t)]['effet_pts'])} ({fr(pe[(iss, t)]['se'])})"
    s.tableau(
        ["Deux enfants ou plus, benjamin né depuis 2015 (points)", "Benjamin de 12-23 mois",
         "24-35 mois", "36-47 mois"],
        [[lib, *[effet(iss, t) for t in tranches]] for lib, iss in (
            ("Mère en congé parental", "Mere en conge parental"),
            ("Mère en retrait (congé parental ou inactive)", RET),
            ("Père en congé parental", "Pere en conge parental"), ("Naissance dans l'année", NAI))]
        + [["Avant la réforme : mère en retrait, naissance",
            *[f"{fr(pe[(RET, t)]['moyenne_pct'])} %, {fr(pe[(NAI, t)]['moyenne_pct'])} %" for t in tranches]]],
        [6.4, 3.3, 3.3, 3.2], taille=10,
        note="Double différence avec effets d'année et d'âge du benjamin en mois, gain d'un enfant de "
             "plus en contrôle (modulation des allocations familiales de 2015). À 36-47 mois, le congé "
             "était fini dans les deux régimes : l'absence d'effet y sert de placebo. Année par année, le "
             f"retrait des mères chute dès l'enquête 2017 (test joint après 2016 : p = {fr(p_ret, 2)}), "
             f"les naissances ne bougent pas (p = {fr(p_nai, 2)}) ; les naissances groupées de 12 à 47 "
             f"mois donnent {frs(groupe['effet_pts'])} point (p = {fr(groupe['p'], 2)}), un résultat que "
             "ne confirment ni les tranches ni l'étude d'événement.")
    s.p("**Comment le lire.** La réforme de 2015 a retiré une année de congé indemnisé aux mères de deux "
        "enfants ou plus. Elles sont revenues plus tôt au travail : quand le benjamin a 2 ans, une sur "
        "trois était en retrait avant la réforme, une sur quatre après. Les pères n'ont pas pris le "
        "relais, et ces familles n'ont pas eu moins d'enfants. La troisième année de congé payé n'était "
        "donc pas ce qui décidait d'un enfant de plus. Ce qui pèse davantage semble être la sécurité de "
        "l'emploi de la femme, sans qu'on sache encore si la précarité retient les naissances ou si les "
        "femmes qui projettent un enfant cherchent d'abord un emploi stable. Les naissances sont "
        "observées six ans au plus après la réforme, et le partage des tâches domestiques reste hors de "
        "portée de ces données : il faudrait l'enquête Emploi du temps de l'Insee.")


def accueil(s, rc):
    s.h2("4.10 L'offre d'accueil du jeune enfant")
    o, a = rc["offre"], rc["acc"]
    s.p("Les places de crèche, d'assistante maternelle, de garde à domicile et d'école à deux ans (Cnaf, "
        "data.caf.fr) sont rapportées aux femmes de 20 à 39 ans du recensement, puis reliées au taux de "
        "naissance des couples, par département (96) et par commune de plus de 10 000 habitants (941 "
        "communes, 2,4 millions de couples), avec des effets d'âge × millésime et de territoire. Rapportées "
        "aux enfants, les places montent mécaniquement quand les naissances baissent (de "
        f"{fr(o['2019']['taux_couverture'], 0)} à {fr(o['2023']['taux_couverture'], 0)} places pour 100 enfants "
        "de moins de 3 ans) : le taux de couverture irait, à tort, avec moins de naissances. D'où la mesure "
        f"par femme : {fr(o['2019']['places_pour_100_femmes'], 1)} places en 2019, "
        f"{fr(o['2023']['places_pour_100_femmes'], 1)} en 2023.")
    s.tableau(["Une place de plus pour 100 femmes de 20 à 39 ans", "Départements", "Communes"],
              [["Effet sur le taux de naissance des couples (points)",
                f"{fr(a['Departement']['effet_pts'], 3)} ({fr(a['Departement']['se'], 3)})",
                f"{fr(a['Commune']['effet_pts'], 3)} ({fr(a['Commune']['se'], 3)})"],
               ["Part du recul 2019-2023 du taux des couples",
                f"{fr(a['Departement']['part_pct'], 0).lstrip('−') if abs(float(a['Departement']['part_pct'])) < 0.5 else fr(a['Departement']['part_pct'], 0)} % "
                f"({fr(a['Departement']['part_bas'], 0)} à {fr(a['Departement']['part_haut'], 0)})",
                f"{fr(a['Commune']['part_pct'], 0)} % ({fr(a['Commune']['part_bas'], 0)} à {fr(a['Commune']['part_haut'], 0)})"]],
              [8.6, 3.8, 3.8],
              note="Recensement 2019 : places de 2017 à 2020 ; recensement 2023 : places de 2021 à 2023 ; "
                   "communes avec effets département × millésime ; écarts-types entre parenthèses. Places en "
                   "métropole : 1,33 million en 2017, 1,27 million en 2023 (crèches +14 %, assistantes "
                   "maternelles −13 %, école à deux ans −26 %).")
    s.puces([
        "**Aucun effet** : ni l'offre totale ni aucun mode pris à part ne va avec plus de naissances ; "
        "l'association est même un peu plus forte chez les femmes sans emploi, à l'inverse de ce qu'on "
        "attendrait de l'accueil.",
        "**Un modèle écarté** : avec 2014, l'offre reconstruite à partir de l'ancienne série des taux de "
        "couverture suit les enfants presque un pour un ; le modèle à trois millésimes n'est pas retenu.",
    ])


def autres_pistes(s):
    s.h1("5. Vie en couple, calendrier, départ de chez les parents")
    s.puces([
        "**Vie en couple** : dans SRCV, la part des femmes de 15 à 49 ans vivant en couple passe de "
        "58,3 % à 53,4 % entre 2014 et 2025 ; au recensement, de 54,8 % à 51,6 % entre 2014 et 2023, "
        "surtout à 25-29 ans. Comme neuf naissances sur dix ont lieu en couple, ce recul explique un tiers "
        "de la baisse dans SRCV, 41 % au recensement (section 2).",
        "**Concentration urbaine** : les jeunes se concentrent dans les grandes agglomérations, "
        "mais la natalité n'y est pas plus faible ; l'effet de composition est nul.",
        "**Calendrier** : l'âge auquel la moitié des couples dispose d'au moins 80 m² recule "
        "d'environ deux ans (de 26,7 à 28,4 ans), mais ce recul coïncide avec la refonte de "
        "l'enquête en 2022. L'âge des mères à la naissance augmente à rythme régulier (de 30,3 "
        "à 31,2 ans selon l'Insee) ; ce report n'explique pas, à lui seul, la baisse.",
        "**Départ de chez les parents** : 36 à 38 % des 18-34 ans vivent chez leurs parents, "
        "sans évolution nette. La moitié est partie vers 22,7 ans pour les femmes et 23,9 ans "
        "pour les hommes, en 2014 comme en 2025, plus tard dans l'agglomération parisienne "
        "(24-25 ans). La colocation n'est pas mesurable dans SRCV.",
    ])


def reste_et_limites(s):
    s.h1("6. Ce qui reste inexpliqué")
    s.p("Près de la moitié de la baisse ne tient à aucun des facteurs mesurés : à âge, vie en "
        "couple, logement et revenu donnés, les couples font moins d'enfants qu'en 2014. Le recensement "
        "en dit la forme : à âge donné, les couples sans enfant en ont moins souvent un premier ; il en "
        "reste donc plus sans enfant à chaque âge, et le recul se répercute sur les deuxièmes et "
        "troisièmes naissances (section 2). Trois recensements ne disent pas s'il s'agit d'un report ou "
        "d'un renoncement. Deux pistes, extérieures à nos données, sont compatibles avec ce constat. Le nombre "
        "d'enfants souhaité recule : chez les femmes de moins de 30 ans, il est passé de 2,5 à "
        "1,9 en vingt ans (Bouchet-Valat et Toulemon, 2025). Et la confiance en l'avenir pèse "
        "durablement sur la fécondité dans les pays de l'OCDE (Saudubray, 2026).")
    s.h1("7. Limites et suites")
    s.puces([
        "Les parts sont des **bornes hautes** : elles lisent comme causales des associations. "
        "Pour le logement, le panel plaide plutôt contre une lecture causale ; pour la "
        "politique familiale, l'ERFS trouve au barème un effet positif mais non significatif, "
        "aucun effet des prestations ou du quotient familial pris séparément ni des plafonds de "
        "la PAJE, et la part de la baisse dépend de la manière de contrôler le report des "
        "naissances (9 à 29 % avec des effets d'année par groupe, 13 % sans).",
        "Le champ du logement et de la politique familiale est celui des **couples constitués** ; "
        "le passage à l'ensemble des femmes suppose que la natalité hors couple varie dans la "
        "même proportion.",
        "L'offre d'accueil n'est mesurée que par territoire (section 4.10), et le complément de mode "
        "de garde n'est pas simulé ; le congé parental est repéré dans l'ERFS (section 4.9), mais pas le "
        "partage des tâches domestiques. Dans SRCV, le gain simulé suppose les "
        "couples mariés et approche le revenu imposable ; dans l'ERFS, le statut conjugal et "
        "les revenus imposables de chaque conjoint sont observés.",
        "Pistes : une variation extérieure de l'offre de logement pour trancher la causalité ; "
        "suivre les mêmes personnes sur dix ans ou plus (échantillon démographique permanent) pour "
        "départager report et renoncement du premier enfant ; pour la politique familiale, des "
        "premières naissances plus nombreuses (fichiers complets au CASD) et le partage des tâches, "
        "avec l'enquête Emploi du temps.",
    ])


def donnees_documents(s):
    s.h1("8. Qualité des données et documents produits")
    s.h2("8.1 Anomalies trouvées dans SRCV")
    s.puces([
        "Les poids des vagues 2022 et 2023 sont anormalement bas pour les ménages avec "
        "nouveau-né, sans poids de remplacement dans les fichiers ; un message à l'ADISP est "
        "prêt. Les statistiques pondérées écartent ces deux vagues.",
        "Depuis 2022, la naissance est reconstruite à partir du fichier individus, et la "
        "moitié des naissances est comptée deux fois d'une vague à l'autre ; le niveau mesuré "
        "chute avec la refonte. Seuls les écarts et les compositions sont comparés dans le "
        "temps, jamais les niveaux.",
        "Corrigés en cours de route : des surfaces aberrantes dans le fichier de panel (des "
        "années saisies comme surfaces), 38 mensualités d'emprunt aberrantes, une variable de "
        "type de logement qui change de nomenclature sous le même nom, et un code de zone "
        "géographique hors nomenclature en 2014 (en fait le Sud-Ouest).",
    ])
    s.h2("8.2 Documents")
    s.tableau(
        ["Document", "Pages", "Contenu"],
        [["Étude SRCV", "42", "Logement, natalité et politique familiale"],
         ["Note de synthèse", "4", "Version courte des résultats sur le logement"],
         ["Note de modélisation", "10", "Modèle à générations imbriquées à trois périodes"],
         ["Article", "32", "« La surface fait-elle les naissances ? », 2014-2025, pour la "
          "Revue économique ou la Revue d'économie politique"],
         ["Diaporama", "55", "Bilan du projet, du logement à la politique familiale dans l'ERFS "
          "(plafonds de la PAJE, prestations ou quotient familial, offre d'accueil, emploi des femmes et "
          "congé parental) ; décomposition de la baisse au recensement, tension, voisinage et prix, par "
          "diplôme et par profession"],
         ["Note sur l'ERFS", "", "« Politique familiale et fécondité dans l'ERFS 2005-2023 », "
          "document partagé"],
         ["Page de bilan et bilan Word", "17", "Point d'étape partagé en ligne et sa version Word"]],
        [4.2, 1.6, 10.4])


def sources(s):
    s.h1("Sources")
    for ref in [
        "Insee, enquête Statistiques sur les ressources et conditions de vie (SRCV), vagues "
        "2014 à 2025 ; calculs de l'auteur.",
        "Insee-DGFiP-Cnaf-Cnav-CCMSA, enquête Revenus fiscaux et sociaux (ERFS), millésimes 2005 "
        "à 2023, fichiers de production et de recherche (Progedo-Adisp) ; calculs de l'auteur.",
        "Insee, recensements de la population 2014, 2019 et 2023, fichiers détail ; calculs de l'auteur.",
        "Cnaf, data.caf.fr : places d'accueil du jeune enfant par mode, 2017-2023 ; ministère chargé du "
        "Logement, zonage A/B/C (2022) ; Insee, table d'appartenance géographique des communes (2022).",
        "Cerema, DVF+ (demandes de valeurs foncières enrichies), ventes 2014-2024 ; IGN, Admin Express "
        "COG CARTO 2025 ; calculs de l'auteur.",
        "Insee (2026), « Bilan démographique 2025 », Insee Première n° 2087.",
        "Insee (2024), « Bilan démographique 2023 », Insee Première.",
        "Elmallakh N. (2023), Demography, vol. 60, n° 5, p. 1493-1522.",
        "Landais C. (2003), « Le quotient familial a-t-il stimulé la natalité française ? », "
        "Économie publique, n° 13.",
        "Bouchet-Valat M., Toulemon L. (2025), « Les Français·es veulent moins d'enfants », "
        "Population et Sociétés n° 635, Ined.",
        "Saudubray L. (2026), « Les déterminants économiques de la fécondité dans les pays de "
        "l'OCDE », document de travail, Chaire TDTE.",
        "Cnaf, Observatoire national de la petite enfance (Onape), L'accueil du jeune enfant, "
        "éditions 2016 et 2025.",
        "Drees, La protection sociale en France et en Europe (données 2016) ; Insee, "
        "France, portrait social (données 2023).",
        "OpenFisca-France, modèle libre de micro-simulation du système socio-fiscal, utilisé en "
        "local pour les barèmes 2005-2025.",
    ]:
        par = s.doc.add_paragraph()
        par.paragraph_format.space_after = Pt(3)
        texte(par, ref, taille=10)


def chiffres_politique_familiale():
    """Lit les sorties du script 38 sur 2014-2025 (suffixe _2014)."""
    dec = lire("politique_familiale_decomposition_2014.csv")
    mod = lire("politique_familiale_modele_2014.csv")
    ins = lire("politique_familiale_par_instrument_2014.csv")

    def ligne(bareme, ech):
        return next(r for r in dec if r["bareme"] == str(bareme) and r["echantillon"] == ech)

    def modele(ech):
        return next(r for r in mod if r["echantillon"] == ech and "retenu" in r["specification"])

    e = ligne(2014, "Ensemble")
    gain25, gain14 = float(e["gain_2025"]), float(e["gain_bareme"])
    pf = {
        "perte": gain14 - gain25, "perte_pct": 100 * (1 - gain25 / gain14),
        "part14": float(e["part_de_la_baisse_pct"]),
        "bas14": float(e["part_ic_bas"]), "haut14": float(e["part_ic_haut"]),
        "rel14": float(e["ecart_relatif_pct"]),
        "ame14": float(modele("Ensemble")["ame_pts"]), "p14": float(modele("Ensemble")["p.value"]),
        "ame14_r2": float(modele("Rang 2 et plus")["ame_pts"]),
        "p14_r2": float(modele("Rang 2 et plus")["p.value"]),
    }
    pf["ame14_rel"] = 100 * pf["ame14"] / 7.4     # taux de naissance de référence, 7,4 %
    pf["srcv"] = {ech: (float(modele(ech)["ame_pts"]), float(modele(ech)["p.value"]))
                  for ech in ("Ensemble", "1er enfant", "Rang 2 et plus")}
    gains = []
    for lib, ech in (("Tous les couples", "Ensemble"), ("Premier enfant", "1er enfant"),
                     ("Rang deux ou plus", "Rang 2 et plus")):
        r = ligne(2014, ech)
        gains.append((lib, {2014: float(r["gain_bareme"]), 2025: float(r["gain_2025"])}))
    libelles = {"Prestations monetaires (AF, CF, PAJE)": "Prestations monétaires",
                "dont PAJE (allocation de base et prime)":
                    "   dont PAJE (allocation de base et prime)",
                "dont allocations familiales et complement familial":
                    "   dont allocations familiales et complément familial",
                "Avantage fiscal (quotient familial)": "Baisse d'impôt (quotient familial)"}
    instr = [(libelles[r["instrument"].strip()],
              {k: float(r[k]) for k in ("gain_bareme", "gain_2025", "ecart_gain",
                                        "part_de_la_baisse_pct", "part_ic_bas", "part_ic_haut")})
             for r in ins if r["bareme"] == "2014"]
    return pf, gains, instr


def chiffres_erfs():
    """Lit les sorties de l'ERFS (script 57) et de la décomposition (scripts 39 et 41)."""
    r57 = lire("erfs_politique_familiale.csv")
    bloc = lambda b: [r for r in r57 if r["bloc"] == b]
    gains = {r["annee"]: r for r in bloc("Gain par annee")}
    e = {"couples": sum(float(r["couples"]) for r in gains.values()),
         "naissances": sum(float(r["naissances"]) for r in gains.values()),
         "naissances_1423": sum(float(r["naissances"]) for a, r in gains.items() if int(a) >= 2014),
         "gain14": float(gains["2014"]["gain"]), "gain23": float(gains["2023"]["gain"])}
    cor = [float(r["correlation_af_cf"]) for r in bloc("Simulation et montants observes")]
    e["cor_min"], e["cor_max"] = min(cor), max(cor)
    e["eff"] = {(r["periode"], r["echantillon"]): (float(r["effet_pts"]), float(r["p"]))
                for r in bloc("Modeles de gain") if r["mesure"] == "Gain et gain a bareme fixe"}
    e["eff_rel"] = {(r["periode"], r["echantillon"]): (float(r["effet_pts"]), float(r["p"]))
                    for r in bloc("Modeles de gain") if r["mesure"] == "Gain relatif (% du revenu)"}
    ref = next(r for r in bloc("Modeles de gain") if r["mesure"] == "Gain et gain a bareme fixe"
               and r["periode"] == "2005-2023" and r["echantillon"] == "Ensemble")
    e["mde"], e["taux"] = float(ref["mde_pts"]), float(ref["taux_pct"])
    e["probit1423"] = next(float(r["ame_pts"]) for r in bloc("Probit") if r["periode"] == "2014-2023")
    # Premier enfant, panel, revenus de l'année d'avant la naissance (script 63)
    e["premier_avant"] = next(float(r["coef_pts"]) for r in lire("erfs_bareme_verifications.csv")
                              if r["bloc"] == "Panel : modeles" and r["echantillon"] == "1er enfant"
                              and r["modele"] == "Revenus de N (avant la naissance)")
    # Effets temporels : (spécification, mesure, période) -> ligne ; placebo par (spécification, mesure)
    e["temp"] = {(r["specification"], r["mesure"], r["periode"]): r for r in bloc("Effets temporels")}
    e["age"] = {r["age_cl"]: r for r in bloc("Recul par age de la femme")}
    ev = next(r for r in bloc("Etude d'evenement") if r["exposition"] == "Reformes 2013-2018"
              and r["specification"] == "Reference" and r["echantillon"] == "Ensemble")
    e["p_avant"], e["p_apres"] = float(ev["p_joint_2005_2011"]), float(ev["p_joint_2013_2023"])
    e["part"], e["part_rel"], e["part_num"] = {}, {}, {}
    for r in bloc("Part de la baisse 2014-2023"):
        relatif = r["mesure"] == "Gain relatif (% du revenu)"
        signe = "+" if float(r["part_baisse_icf_pct"]) > 0 else ""
        (e["part_rel"] if relatif else e["part"])[(r["estimation"], r["rang"])] = (
            f"{signe}{fr(r['part_baisse_icf_pct'], 0)} % ({fr(r['ic_bas'], 0)} à {fr(r['ic_haut'], 0)})")
        e["part_num"][(relatif, r["estimation"], r["rang"])] = (
            float(r["part_baisse_icf_pct"]), float(r["ic_bas"]), float(r["ic_haut"]))
        if r["rang"] == "Ensemble, effet commun" and not relatif:
            e["recul23"] = float(r["ecart_gain_euros"])
            if r["estimation"] == "2005-2023":
                e["part_0523"] = float(r["part_baisse_icf_pct"])
        if r["rang"] == "Ensemble, effet commun" and relatif:
            e["recul23_pct"] = float(r["ecart_mesure"])
    parts = {r["facteur"]: r for r in lire("graph_parts_baisse_icf.csv")}
    e["dec_pf"] = float(parts["Politique familiale"]["part"])
    e["dec_reste"] = float(parts["Non expliqué"]["part"])
    q = {r["groupe"]: r for r in lire("decomposition_icf_par_quartile.csv")}
    ens = q["Ensemble"]
    e["dec_pf_bas"], e["dec_pf_haut"] = float(ens["pf_ic_bas"]), float(ens["pf_ic_haut"])
    e["dec_0523"], e["dec_0523_bas"], e["dec_0523_haut"] = (
        float(ens["pf_0523"]), float(ens["pf_0523_bas"]), float(ens["pf_0523_haut"]))
    qs = [q[k] for k in ("Q1", "Q2", "Q3", "Q4")]
    e["q_min"] = min(float(r["politique_familiale"]) for r in qs)
    e["q_max"] = max(float(r["politique_familiale"]) for r in qs)
    e["q0523_min"] = min(float(r["pf_0523"]) for r in qs)
    e["q0523_max"] = max(float(r["pf_0523"]) for r in qs)
    return e


def chiffres_recensement():
    """Lit les sorties des scripts 65 à 68 et 39 (offre d'accueil, vie en couple, décompositions)."""
    d68 = lire("decomposition_recensement.csv")
    syn = {r["facteur"].strip(): r for r in d68 if r["bloc"] == "Synthese"}
    v = lambda f, k="part_pct": float(syn[f][k])
    tt = next(r for r in d68 if r["bloc"] == "Trois termes")
    lo, pf, pf2, ac = ("Logement (statut x surface x place)", "Politique familiale (bareme)",
                       "Politique familiale, effet 2005-2023", "Offre d'accueil")
    rc = {"icf14": float(tt["icf_2014"]), "icf23": float(tt["icf_2023"]),
          "couple": v("Recul de la vie en couple"), "tension_bas": v("dont tension immobiliere", "bas"),
          "tension_haut": v("dont tension immobiliere", "haut"), "hors": v("Naissances hors couple"),
          "logement": v(lo), "log_bas": v(lo, "bas"), "log_haut": v(lo, "haut"),
          "pf": v(pf), "pf_bas": v(pf, "bas"), "pf_haut": v(pf, "haut"),
          "pf2": v(pf2), "pf2_bas": v(pf2, "bas"), "pf2_haut": v(pf2, "haut"),
          "accueil": v(ac), "acc_bas": v(ac, "bas"), "acc_haut": v(ac, "haut"), "reste": v("Non explique"),
          "tension_recul": sorted(float(r["part_du_recul_pct"]) for r in d68 if r["bloc"] == "Tension"),
          "diplomes": [r for r in d68 if r["bloc"] == "Par diplome"],
          "professions": [r for r in d68 if r["bloc"] == "Par groupe socioprofessionnel"]}
    v66 = lire("vie_en_couple_recensement.csv")
    rc["coh"] = {(r["sexe"], r["annee"], r["cohab"]): float(r["part_pct"]) for r in v66
                 if r["bloc"] == "Cohabitation par age" and r["age5"] == "25-29"}
    rc["parite"] = {r["rang"]: r for r in v66 if r["bloc"] == "ICF, taux des couples par parite"
                    and r["periode"] == "2014-2023"}
    brut = {r["annee"]: r for r in v66 if r["bloc"] == "Taux brut et ICF"}
    rc["age14"], rc["age23"] = float(brut["2014"]["age_moyen_couples"]), float(brut["2023"]["age_moyen_couples"])
    rc["age_parite"] = next(float(r["part_de_la_baisse_pct"]) for r in v66
                            if r["bloc"] == "Recomposition du taux brut des couples"
                            and r["cellules"] == "age dans parite (parite de 2023)")
    rc["zones"] = {(r["zone_cl"], r["annee"]): float(r["en_couple"]) for r in lire("vie_en_couple_canton.csv")
                   if r["bloc"] == "25-29 ans selon la zone A/B/C" and r["sexe"] == "Femmes"}
    a65 = lire("accueil_jeune_enfant.csv")
    rc["offre"] = {r["annee"]: r for r in a65 if r["bloc"] == "Offre par millesime"}
    rc["acc"] = {r["niveau"]: r for r in a65 if r["bloc"] == "Part de la baisse 2019-2023"
                 and r["echantillon"] == "Ensemble"}
    rc["srcv"] = {r["facteur"]: float(r["part"]) for r in lire("graph_parts_baisse_icf.csv")}
    # Tension, voisinage et prix (scripts 70 et 72) : effet uniforme, avec effets de département
    tv, pv = lire("tension_voisinage.csv"), lire("prix_voisinage.csv")
    unif = lambda rows, bloc: {(r["issue"], r["echelle"]): r for r in rows
                               if r["bloc"] == bloc and "departement" in r["specification"]
                               and r["terme"].startswith("Effet uniforme") and r.get("annee", "") in ("2023", "", "NA")}
    rc["vz"], rc["vp"] = unif(tv, "Modeles SLX"), unif(pv, "Modeles SLX, prix")
    rc["unites_mixtes"] = float(rc["vz"][("Femmes 25-29 en couple", "Mixte")]["unites"])
    rc["hausse"] = {r["annee"]: r for r in pv if r["bloc"] == "Hausse nationale des prix"}
    rc["moran_p"] = next(float(r["p"]) for r in tv if r["bloc"] == "Interdependance"
                         and r["mesure"].startswith("I de Moran, residus"))
    return rc


def chiffres_plafonds_qf():
    """Lit les sorties des scripts 59 (plafonds de la PAJE) et 60 (prestations ou QF)."""
    p59 = lire("erfs_plafonds_paje.csv")
    avec = lambda r: r["echantillon"] == "Couples avec enfant(s)" and r["fenetre"] == "+/-10 k€"
    ann = [r for r in p59 if r["bloc"] == "Saut annee par annee" and r["seuil"] == "Zero 2014"]
    sauts = [float(r["saut_pts"]) for r in ann]
    moy = sum(sauts) / len(sauts)
    dd = next(r for r in p59 if r["bloc"] == "Difference de discontinuites" and r["variante"] == "Reference")
    pl = {"rep": {r["seuil"]: r for r in p59 if r["bloc"] == "Replication Elmallakh"
                  and r["annees"] == "2014-2015" and avec(r)},
          "per": {(r["seuil"], r["periode"]): r for r in p59 if r["bloc"] == "Par periode" and avec(r)},
          "sd": (sum((x - moy) ** 2 for x in sauts) / (len(sauts) - 1)) ** 0.5,
          "bruit": (sum(float(r["se"]) ** 2 for r in ann) / len(ann)) ** 0.5,
          "saut15": next(float(r["saut_pts"]) for r in ann if r["annee"] == "2015"),
          "saut23": next(float(r["saut_pts"]) for r in ann if r["annee"] == "2023"),
          "dd": float(dd["effet_pts_keur"]), "dd_se": float(dd["se"]),
          "pente_E": float(dd["pente_elmallakh"])}

    q60 = lire("erfs_qf_prestations.csv")
    bloc = lambda b: [r for r in q60 if r["bloc"] == b]
    STRICT = "Reference | 2005-2023"   # référence : effets d'année par décile x enfants x âge
    reformes = bloc("Reforme a budget constant")
    autres = [float(r["effet_naissances_pct"]) for r in reformes
              if r["specification"] != STRICT and r["groupe"] == "Ensemble"]
    qf = {"val": {r["groupe"]: r for r in bloc("Valeur sur l'enfance")},
          "eff": {r["specification"]: r for r in bloc("Effets separes") if r["echantillon"] == "2005-2023"},
          "expo": next(r for r in bloc("Plafonnement, exposition") if r["groupe"] == "Q4"),
          "ddq": {r["specification"]: r for r in bloc("Plafonnement, effets")
                  if r["mesure"].startswith("Double difference")},
          "p_rupture": next(float(r["coef_pts"]) for r in bloc("Plafonnement, effets")
                            if r["specification"] == "Reference" and r["mesure"] == "p joint 2013-2023"),
          "ref": {(r["scenario"], r["groupe"]): r for r in reformes if r["specification"] == STRICT},
          "autres_min": min(autres), "autres_max": max(autres)}
    # Borne haute de l'effet commun (référence) et dépense qu'il faudrait pour +10 % de naissances
    ref = qf["eff"]["Reference"]
    qf["haut"] = float(ref["commun_pts"]) + 1.96 * float(ref["se_commun"])
    qf["besoin"] = 0.1 * float(ref["taux_pct"]) / qf["haut"]
    v23 = qf["val"]["2023"]
    qf["besoin_pct"] = 100 * qf["besoin"] / (float(v23["prestations_keur"]) + float(v23["qf_keur"]))
    # Part du quotient familial dans le gain de la seule première année, 2023 (script 57)
    g23 = next(r for r in lire("erfs_politique_familiale.csv")
               if r["bloc"] == "Gain par annee" and r["annee"] == "2023")
    qf["part_qf_an1"] = 100 * float(g23["quotient_familial"]) / float(g23["gain"])
    return pl, qf


def chiffres_inegalites():
    """Lit les sorties des scripts 61 (emploi des conjoints) et 62 (congé parental de 2015)."""
    e61 = lire("erfs_emploi_couple.csv")
    e62 = lire("erfs_prepare_2015.csv")
    return {"tend": {r["annee"]: r for r in e61 if r["bloc"] == "Tendances"},
            "mod": {(r["issue"], r["echantillon"], r["terme"]): r for r in e61 if r["bloc"] == "Modeles"},
            "pe": {(r["issue"], r["tranche"]): r for r in e62 if r["bloc"] in ("Premier etage", "Naissances")},
            "ev": {r["issue"]: r for r in e62 if r["bloc"] == "Etude d'evenement"}}


def main():
    pf, gains, instr = chiffres_politique_familiale()
    e = chiffres_erfs()
    pl, qf = chiffres_plafonds_qf()
    ig = chiffres_inegalites()
    quart = [{k: (v if k == "q" else float(v)) for k, v in r.items()}
             for r in lire("politique_familiale_par_quartile_2014.csv")]
    rc = chiffres_recensement()
    s = Synthese()
    s.titre("Logement, politique familiale et baisse de la fécondité",
            "Synthèse des travaux sur les enquêtes SRCV (2014-2025) et ERFS (2005-2023) et les recensements (2014-2023)",
            "Kévin Genna, Institut Louis Bachelier", "Novembre 2026")
    en_bref(s, pf, e, rc)
    contexte(s)
    vue_ensemble(s, pf, e, rc)
    logement(s)
    politique_familiale(s, pf, gains, instr, quart, e)
    plafonds_qf(s, pl, qf)
    inegalites(s, ig)
    accueil(s, rc)
    autres_pistes(s)
    reste_et_limites(s)
    donnees_documents(s)
    sources(s)
    s.enregistrer()


if __name__ == "__main__":
    main()
