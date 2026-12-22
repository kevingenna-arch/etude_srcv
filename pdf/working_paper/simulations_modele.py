# =====================================================================
#  Simulations du modèle à générations imbriquées (section 3.7 du
#  document de travail). Aucune donnée : le modèle et son calibrage seuls.
#
#  Lancer depuis la racine du projet :
#     PYTHONIOENCODING=utf-8 python pdf/working_paper/simulations_modele.py
#
#  Reprend et revérifie les simulations de la note pdf/modele_olg/
#  (septembre-octobre 2026), dont les programmes n'ont pas été conservés :
#   1. trajectoires de la taille des cohortes après un choc sur le parc
#      (construction, retrait, construction étalée) ou sur la population ;
#   2. vitesse de convergence (demi-vie en générations, linéarisation) ;
#   3. deux types de revenu (0,6 et 1,4 fois le salaire moyen) ;
#   4. deux régions : état stationnaire selon la prime urbaine, et effet à
#      l'impact d'une hausse de la prime de 10 à 30 %.
#  Sorties (pdf/working_paper/tableaux/) :
#   sim_lignee_paire.dat, sim_lignee_impaire.dat, wp_simulations.tex, wp_regions.tex
# =====================================================================
from math import log, sqrt
from pathlib import Path

DEST = Path(__file__).resolve().parent / "tableaux"
GAMMA, NBAR, XSTAR, H = 0.43, 2.3 / 2.05, 100.0, 10_000.0
PHIS = [0.10, 0.125, 0.15]


def parametres(phi):
    """eta par la fécondité désirée, sigma par l'état stationnaire x* = 100."""
    eta = phi * NBAR / (1 - phi * NBAR)
    sigma = XSTAR / (1 + GAMMA / (eta - phi / (1 - phi)))
    return phi, eta, sigma


def nu(x, phi, eta, sigma):
    """Fécondité nu(x) : racine de Psi(n; x) = 0, décroissante en n (bissection)."""
    haut = min(1 / phi, x / sigma) * (1 - 1e-12)
    bas = 1e-12
    for _ in range(200):
        n = 0.5 * (bas + haut)
        psi = eta / n - phi / (1 - phi * n) - GAMMA * sigma / (x - sigma * n)
        bas, haut = (n, haut) if psi > 0 else (bas, n)
    return 0.5 * (bas + haut)


def elasticite(x, prm):
    h = 1e-5 * x
    return x * (nu(x + h, *prm) - nu(x - h, *prm)) / (2 * h) / nu(x, *prm)


def trajectoire(prm, T=61, dH=0.0, etale=False, choc_pop=0.0):
    """Tailles de cohortes N_t, surfaces x_t, fécondités n_t pour t = -2..T.
    Etat stationnaire symétrique avant la date 0 ; le parc passe de H à
    H + dH à la date 0 (moitié en 0, moitié en 1 si étalé) ; choc_pop gonfle
    la cohorte de la date 0."""
    Nst = H / (2 * XSTAR)
    N, A, x, n = {}, {}, {}, {}
    for t in (-2, -1):
        N[t], A[t], x[t], n[t] = Nst, H / 2, XSTAR, 1.0
    for t in range(0, T + 1):
        parc = H + (dH if not etale else dH * (0.5 if t == 0 else 1.0))
        N[t] = n[t - 2] * N[t - 2] * ((1 + choc_pop) if t == 0 else 1.0)
        A[t] = parc - A[t - 1]
        x[t] = A[t] / N[t]
        n[t] = nu(x[t], *prm)
    return N, x, n


def demi_vie(prm, dH):
    """Nombre de générations (pas de deux dates dans la lignée touchée) pour que
    la moitié de l'ajustement de la taille de la lignée soit réalisée."""
    N, _, _ = trajectoire(prm, T=200, dH=dH)
    cible = (H / 2 + dH) / XSTAR
    depart = N[0]
    for k in range(0, 100):
        if abs(N[2 * k] - depart) >= 0.5 * abs(cible - depart):
            return k
    return None


def fr(v, d=1, signe=False):
    s = f"{v:+.{d}f}" if signe else f"{v:.{d}f}"
    return s.replace("-", "$-$").replace(".", "{,}")


# ── 1-3. Chocs, vitesse, types de revenu, pour chaque phi ───────────────
TL = 401                     # horizon long (dates) pour l'écho
lignes = {}
for phi in PHIS:
    prm = parametres(phi)
    eps_n = elasticite(XSTAR, prm)
    r = {"eps_n": eps_n, "vp": sqrt(1 - eps_n)}
    for nom, dH in [("constr", 0.1 * H), ("retrait", -0.1 * H)]:
        N, x, n = trajectoire(prm, T=TL, dH=dH)
        r[nom + "_n0"] = 100 * (n[0] - 1)
        r[nom + "_demi"] = demi_vie(prm, dH)
        r[nom + "_echo"] = N[TL] - N[TL - 1]           # écart entre cohortes successives, à long terme
    N, x, n = trajectoire(prm, T=TL, dH=0.1 * H, etale=True)
    r["etale_n0"] = 100 * (n[0] - 1)
    r["etale_echo"] = N[TL] - N[TL - 1]
    N, x, n = trajectoire(prm, T=TL, choc_pop=0.30)
    r["pop_n0"] = 100 * (n[0] - 1)
    r["pop_N60"] = N[TL - 1]
    r["pop_N61"] = N[TL]
    # Deux types de revenu, non hérités, proportions 1/2 ; mêmes paramètres.
    # Etat stationnaire : surface moyenne xbar telle que la fécondité moyenne vaille 1.
    wL, wH = 0.6, 1.4
    bas, haut = 1.0, 1000.0
    for _ in range(200):
        xb = 0.5 * (bas + haut)
        m = 0.5 * nu(wL * xb, *prm) + 0.5 * nu(wH * xb, *prm)
        bas, haut = (bas, xb) if m > 1 else (xb, haut)
    r["types_xbar"] = xb
    r["types_part_aises"] = 100 * 0.5 * wH / (0.5 * wL + 0.5 * wH)
    for nom, f in [("constr", 1.2), ("retrait", 0.8)]:
        for t, w in [("L", wL), ("H", wH)]:
            r[f"types_{nom}_{t}"] = 100 * (nu(f * w * xb, *prm) / nu(w * xb, *prm) - 1)
    # Variante : sigma recalé pour que l'état stationnaire à deux types garde xbar = 100
    lignes[phi] = r

print("Contrôle de la note (phi = 0,10) :")
r = lignes[0.10]
print(f"  eps_n = {r['eps_n']:.4f} ; valeurs propres ±{r['vp']:.4f} et -1")
print(f"  choc +10 % : n0 {r['constr_n0']:+.2f} % (note +1,9), demi-vie {r['constr_demi']} générations (note 7), écho {r['constr_echo']:.2f} (ΔH/x* = 10)")
print(f"  choc -10 % : n0 {r['retrait_n0']:+.2f} % (note -2,8), demi-vie {r['retrait_demi']} générations (note 5), écho {r['retrait_echo']:.2f}")
print(f"  étalé +10 % : n0 {r['etale_n0']:+.2f} %, écho {r['etale_echo']:.4f} (note : aucun)")
print(f"  population +30 % : n0 {r['pop_n0']:+.2f} %, N60 {r['pop_N60']:.3f}, N61 {r['pop_N61']:.3f} (note : s'efface)")
print(f"  types : xbar {r['types_xbar']:.1f} ; aisés {r['types_part_aises']:.0f} % des m² ; "
      f"construction L {r['types_constr_L']:+.2f} / H {r['types_constr_H']:+.2f} (note +2,7 / +1,2) ; "
      f"retrait L {r['types_retrait_L']:+.2f} / H {r['types_retrait_H']:+.2f} (note -3,9 / -1,7)")

# ── Trajectoires pour le graphique (phi = 0,10) ─────────────────────────
prm10 = parametres(0.10)
scen = {"constr": dict(dH=0.1 * H), "retrait": dict(dH=-0.1 * H),
        "etale": dict(dH=0.1 * H, etale=True), "pop": dict(choc_pop=0.30)}
traj = {k: trajectoire(prm10, T=40, **v)[0] for k, v in scen.items()}
# Un fichier par lignée (dates paires : lignée touchée par le choc de la date 0)
for nom, parite in [("paire", 0), ("impaire", 1)]:
    with open(DEST / f"sim_lignee_{nom}.dat", "w", encoding="utf-8") as f:
        f.write(f"% Engendré par pdf/working_paper/simulations_modele.py : taille des cohortes, lignée {nom}, phi = 0,10\n")
        f.write("t constr retrait etale pop\n")
        for t in range(-2, 41):
            if t % 2 == parite:
                f.write(f"{t} " + " ".join(f"{traj[k][t]:.4f}" for k in scen) + "\n")

# ── 4. Deux régions (phi = 0,10), parcs égaux ───────────────────────────
Hu = Hr = H / 2


def regions(prime, prm):
    kappa = (1 + prime) ** (-1 / GAMMA)
    bas, haut = 1.0, 1000.0
    for _ in range(200):
        xr = 0.5 * (bas + haut)
        g = (Hu / kappa) * (nu(kappa * xr, *prm) - 1) + Hr * (nu(xr, *prm) - 1)
        bas, haut = (bas, xr) if g > 0 else (xr, haut)
    xu = kappa * xr
    Nu, Nr = Hu / (2 * xu), Hr / (2 * xr)
    return dict(kappa=kappa, xu=xu, xr=xr, part_u=100 * Nu / (Nu + Nr), nu_u=nu(xu, *prm),
                nu_r=nu(xr, *prm), N=Nu + Nr)


REG = {pr: regions(pr, prm10) for pr in (0.0, 0.1, 0.2, 0.3)}
# Impact d'une hausse de la prime de 10 à 30 % sur la cohorte qui achète :
# elle garde sa taille (état stationnaire à 10 %) et achète la moitié de chaque parc.
s0 = REG[0.1]
k1 = (1.3) ** (-1 / GAMMA)
xr1 = (Hu / k1 + Hr) / (2 * s0["N"])
xu1 = k1 * xr1
pu1 = (Hu / (2 * xu1)) / s0["N"]
nu1, nr1 = nu(xu1, *prm10), nu(xr1, *prm10)
pu0 = s0["part_u"] / 100
moy0 = pu0 * s0["nu_u"] + (1 - pu0) * s0["nu_r"]
moy1 = pu1 * nu1 + (1 - pu1) * nr1
compo = (pu1 - pu0) * (s0["nu_u"] - s0["nu_r"])
impact = dict(pu1=100 * pu1, nu_u=nu1, nu_r=nr1, var=100 * (moy1 / moy0 - 1),
              part_compo=100 * compo / (moy1 - moy0))
print("Deux régions (phi = 0,10) :")
for pr, s in REG.items():
    print(f"  prime {pr:.0%} : kappa {s['kappa']:.3f}, ville {s['part_u']:.2f} %, nu_u {s['nu_u']:.3f}, nu_r {s['nu_r']:.3f}, N {s['N']:.2f}")
print(f"  impact 10 -> 30 % : ville {impact['pu1']:.1f} %, fécondité moyenne {impact['var']:+.2f} % (note -0,8), "
      f"part de la composition {impact['part_compo']:.0f} % (note ~30)")

# ── Tableaux LaTeX ───────────────────────────────────────────────────────
ENTETE = "% Engendré par pdf/working_paper/simulations_modele.py : ne pas modifier à la main.\n"
c = [lignes[p] for p in PHIS]
t = [ENTETE, "\\begin{table}[htbp]\n\\centering\\small\n\\begin{threeparttable}\n",
     "\\caption{Simulations du modèle : vitesse de convergence, écho et types de revenu}\\label{tab:simulations}\n",
     "\\begin{tabular}{@{}lccc@{}}\n\\toprule\n",
     "Coût en temps d'un enfant $\\phi$ & 0{,}10 & 0{,}125 & 0{,}15 \\\\\n\\midrule\n",
     "\\multicolumn{4}{@{}l}{\\textit{Vitesse de convergence}} \\\\\n",
     "Élasticité à l'état stationnaire $\\eps_n$ & " + " & ".join(fr(r["eps_n"], 3) for r in c) + " \\\\\n",
     "Contraction de l'écart par génération, $1-\\eps_n$ & " + " & ".join(fr(1 - r["eps_n"], 3) for r in c) + " \\\\\n",
     "Demi-vie, construction de 10\\,\\% (générations) & " + " & ".join(str(r["constr_demi"]) for r in c) + " \\\\\n",
     "Demi-vie, retrait de 10\\,\\% (générations) & " + " & ".join(str(r["retrait_demi"]) for r in c) + " \\\\\n",
     "\\addlinespace\n\\multicolumn{4}{@{}l}{\\textit{Écho : écart entre cohortes successives à long terme (ménages)}} \\\\\n",
     "Construction de 10\\,\\% en une date & " + " & ".join(fr(abs(r["constr_echo"]), 1) for r in c) + " \\\\\n",
     "Construction de 10\\,\\% étalée sur deux dates & " + " & ".join(fr(abs(r["etale_echo"]), 1) for r in c) + " \\\\\n",
     "Cohorte plus nombreuse de 30\\,\\% & " + " & ".join(fr(abs(r["pop_N61"] - r["pop_N60"]), 1) for r in c) + " \\\\\n",
     "\\addlinespace\n\\multicolumn{4}{@{}l}{\\textit{Deux types de revenu : fécondité de la cohorte touchée (\\%)}} \\\\\n",
     "Construction de 10\\,\\%, ménages modestes & " + " & ".join(fr(r["types_constr_L"], 1, True) for r in c) + " \\\\\n",
     "Construction de 10\\,\\%, ménages aisés & " + " & ".join(fr(r["types_constr_H"], 1, True) for r in c) + " \\\\\n",
     "Retrait de 10\\,\\%, ménages modestes & " + " & ".join(fr(r["types_retrait_L"], 1, True) for r in c) + " \\\\\n",
     "Retrait de 10\\,\\%, ménages aisés & " + " & ".join(fr(r["types_retrait_H"], 1, True) for r in c) + " \\\\\n",
     "\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n",
     "\\item \\textit{Calibrage} : celui du tableau~\\ref{tab:calibrage} ($\\gamma = 0{,}43$, $\\bar n = 1{,}122$, $x^* = 100$ m², parc $H$ de 10\\,000 m², soit 50 ménages par cohorte). Une génération dure deux dates : la demi-vie compte les générations de la lignée touchée nécessaires pour réaliser la moitié de l'ajustement de sa taille, de $H/(2x^*)$ à $(H/2+\\Delta H)/x^*$. Écho : écart entre deux cohortes successives à long terme (400 dates) ; il vaut $\\Delta H/x^* = 10$ ménages pour une construction en une date. Types de revenu : salaires de jeunesse à 0,6 et 1,4 fois la moyenne, tirés à chaque génération indépendamment de ceux des parents, en proportions égales ; état stationnaire recalculé (surface moyenne de "
     + fr(c[0]["types_xbar"], 0) + " m² pour $\\phi = 0{,}10$) ; les ménages aisés reçoivent "
     + fr(c[0]["types_part_aises"], 0) + "\\,\\% des mètres carrés construits.\n",
     "\\item \\textit{Source} : simulations, programme \\texttt{simulations\\_modele.py}.\n",
     "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n"]
(DEST / "wp_simulations.tex").write_text("".join(t), encoding="utf-8")

t = [ENTETE, "\\begin{table}[htbp]\n\\centering\\small\n\\begin{threeparttable}\n",
     "\\caption{État stationnaire à deux régions selon la prime urbaine}\\label{tab:regions}\n",
     "\\begin{tabular}{@{}lcccc@{}}\n\\toprule\n",
     "Prime urbaine $w_1^u/w_1^r - 1$ & " + " & ".join(f"{int(100*p)}\\,\\%" for p in REG) + " \\\\\n\\midrule\n",
     "Surface ville / campagne, $x_u/x_r$ & " + " & ".join(fr(s["kappa"], 2) for s in REG.values()) + " \\\\\n",
     "Surface en ville (m²) & " + " & ".join(fr(s["xu"], 0) for s in REG.values()) + " \\\\\n",
     "Surface à la campagne (m²) & " + " & ".join(fr(s["xr"], 0) for s in REG.values()) + " \\\\\n",
     "Part des jeunes en ville (\\%) & " + " & ".join(fr(s["part_u"], 1) for s in REG.values()) + " \\\\\n",
     "Fécondité en ville, $\\nu(x_u)$ & " + " & ".join(fr(s["nu_u"], 3) for s in REG.values()) + " \\\\\n",
     "Fécondité à la campagne, $\\nu(x_r)$ & " + " & ".join(fr(s["nu_r"], 3) for s in REG.values()) + " \\\\\n",
     "Taille d'une cohorte (ménages) & " + " & ".join(fr(s["N"], 1) for s in REG.values()) + " \\\\\n",
     "\\bottomrule\n\\end{tabular}\n\\begin{tablenotes}\\scriptsize\n",
     "\\item \\textit{Calibrage} : tableau~\\ref{tab:calibrage}, $\\phi = 0{,}10$ ; deux régions de même parc ($H_u = H_r = 5\\,000$ m²). La part des jeunes en ville et la taille des cohortes découlent de la proposition~\\ref{prop:regions} et de la condition de remplacement $N_u\\,\\nu(x_u) + N_r\\,\\nu(x_r) = N_u + N_r$, avec $N_j = H_j/(2x_j)$.\n",
     "\\item \\textit{Source} : simulations, programme \\texttt{simulations\\_modele.py}.\n",
     "\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n"]
(DEST / "wp_regions.tex").write_text("".join(t), encoding="utf-8")

# Chiffres repris dans le texte
print("Texte :", {k: round(v, 3) for k, v in impact.items()})
print("écrit :", DEST / "sim_lignee_paire.dat", DEST / "sim_lignee_impaire.dat", DEST / "wp_simulations.tex", DEST / "wp_regions.tex")
