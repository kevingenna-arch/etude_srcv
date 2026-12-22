# ============================================================================
#  SRCV — 79. Recensement : la place, d'après le sexe des enfants déjà nés
# ----------------------------------------------------------------------------
#  La norme de peuplement donne une chambre commune à deux enfants de même sexe
#  ou de moins de sept ans, une chambre chacun à un frère et une sœur dont l'un a
#  sept ans ou plus. Le sexe des enfants étant dû au hasard, il fait varier le
#  besoin de pièces sans que les parents l'aient choisi.
#   §1. Ce que le sexe des enfants change dans la norme, par fratrie :
#      - deux ou quatre enfants : le besoin ACTUEL (d'une pièce), jamais le besoin
#        après une naissance de plus ;
#      - trois enfants : le besoin APRES une naissance (d'une demi-pièce en
#        moyenne, selon le sexe du nouveau-né), jamais le besoin actuel ;
#      - un enfant : rien. Le test ne porte donc pas sur les premiers rangs.
#   §2. Quatrième enfant : pièces manquantes attendues après la naissance (D1).
#      Un enfant de plus « selon le sexe » compare des familles de même nombre
#      d'enfants par tranche d'âge et de même nombre de pièces (effets fixes
#      fratrie x pièces x millésime), et retire l'effet propre de la composition
#      par sexe (effets fixes de composition), lu dans les logements assez grands
#      pour que la norme ne joue pas. « Association » : même mesure, mais variation
#      du nombre de pièces, comme dans le reste de l'étude.
#   §3. Troisième et cinquième enfant : pièces qui manquent déjà (D0), à besoin
#      identique après la naissance. Le goût pour une fratrie mixte (Angrist et
#      Evans, 1998) est lu dans les mêmes modèles.
#   Vérifications : placebo (mêmes familles, une pièce de plus) ; équilibre (taux
#   de naissance prédit par les caractéristiques, puis propriétaires et HLM) ;
#   adaptation du logement (pièces occupées par pièce requise) ; goût pour une
#   fratrie mixte variable selon le diplôme, la catégorie sociale, le statut
#   d'occupation, la commune, l'âge et le millésime : ce goût est moins marqué
#   chez les familles modestes, plus nombreuses dans les petits logements, et un
#   goût supposé uniforme créerait un effet de la norme qui n'existe pas.
#  ⚠️ Le sexe des enfants est dû au hasard, mais rester dans son logement ne l'est
#     pas : chez les installés de longue date, le départ des familles qui projettent
#     un enfant suffit à créer un écart (script 77).
#  Modèles : probabilité linéaire (points) et Poisson (écarts relatifs ; les effets
#  de composition sont alors proportionnels, ce qui importe quand les taux diffèrent
#  d'une taille de logement à l'autre). Erreurs-types groupées par canton-ou-ville,
#  codes de Paris et de Lyon harmonisés (script 67).
#  Champ : couples de la famille principale, métropole, tous les enfants ont moins
#  de 19 ans, aucune autre personne dans le ménage. Trois millésimes empilés.
#  Durée : environ 7 min (quatre processus).
#  Sortie : Output/sexe_des_enfants.csv
# ============================================================================

source("R/00_utils.R")
source("R/00_config.R")
source("R/00_norme_peuplement.R")
suppressPackageStartupMessages({library(data.table); library(fixest); library(parallel)})

ANS <- c("2014", "2019", "2023")
harmoniser <- function(x) fcase(x == "75ZZ", "7599", x == "69ZZ", "6999", rep(TRUE, length(x)), x)

# ── §1 La norme, par fratrie ────────────────────────────────────────────────
norme <- as.data.table(expand.grid(jg = 0:4, jf = 0:4, ag = 0:4, af = 0:4))[, `:=`(n = jg + jf + ag + af, jeunes = jg + jf, aines = ag + af)][n %in% 1:4]
norme[, `:=`(avant = 2 + pieces_enfants(jg, jf, ag, af),
             apres = 2 + (pieces_enfants(jg + 1, jf, ag, af) + pieces_enfants(jg, jf + 1, ag, af)) / 2)]
norme <- norme[, .(avant_min = min(avant), avant_max = max(avant), apres_min = min(apres), apres_max = max(apres)), by = .(n, jeunes, aines)][order(n, jeunes)]
cat("§1 Pièces requises avant et après une naissance, selon le sexe des enfants :\n"); print(norme)
stopifnot(norme[n %in% c(1, 2, 4), all(apres_min == apres_max)], norme[n %in% c(1, 3), all(avant_min == avant_max)])

# ── Données ─────────────────────────────────────────────────────────────────
rangs <- list()
preparer <- function(an) {
  d <- as.data.table(readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", an, ".rds"))))
  rangs[[an]] <<- d[metrodom == "M" & naiss01 == 1, .(w = sum(poids)), keyby = .(rang = pmin(nb_enf_avant + 1L, 6L))][, .(annee = an, rang, part_pct = 100 * w / sum(w))]
  d[metrodom == "M" & nb_enf_avant %in% 2:4 & adultes == 0 & jg + jf + ag + af == nb_enf_avant & !is.na(pieces) & !is.na(diplome4),
    .(annee, w = poids, b = naiss01, age = age_femme, n = nb_enf_avant, jg, jf, ag, af, pieces, dept, canton = harmoniser(sub(" .*", "", hh)),
      dipl = as.character(diplome4), tact, tactc = coalesce(tact_conj, "Inconnu"), cs = fifelse(cs %in% as.character(1:6), cs, "Sans"),
      statut = fcase(stocd == "10", "P", stocd == "22", "H", stocd %in% c("21", "23"), "L", default = "G"), demenage = iran != "1",
      anc = fcase(anemr == "00", 0L, anemr == "01", 2L, default = 5L),
      com = fcase(commune == "75056", "Paris", dept %in% c("92", "93", "94"), "PC", is.na(pop_commune), "ND", pop_commune < 20000, "1", pop_commune < 100000, "2", default = "3"))]
}
d <- rbindlist(lapply(ANS, preparer))
d[, `:=`(jeunes = jg + jf, aines = ag + af, p = pmin(pieces, 7L))]
d <- d[(n == 3 & jeunes %in% 1:2 & pieces >= 3) | (n != 3 & aines > 0 & pieces >= 2)]      # fratries où le sexe compte
d[, `:=`(b0 = 2 + pieces_enfants(jg, jf, ag, af), bg = 2 + pieces_enfants(jg + 1, jf, ag, af), bf = 2 + pieces_enfants(jg, jf + 1, ag, af))]
d[, `:=`(D0 = pmax(b0 - pieces, 0), D1 = (pmax(bg - pieces, 0) + pmax(bf - pieces, 0)) / 2,
         D0pl = pmax(b0 - (pieces - 1), 0), D1pl = (pmax(bg - pieces + 1, 0) + pmax(bf - pieces + 1, 0)) / 2, b1 = (bg + bf) / 2,
         cellule = paste(jeunes, aines, p, annee), fratrie = paste(jeunes, aines, annee), sexes = paste(jg, jf, ag, af))]
d[, age10 := factor(pmin(pmax(age %/% 5, 5), 8))]
d[, expose := as.integer(fifelse(n == 3, b1 > 4, b0 == n / 2 + 3))]                    # composition qui exige davantage de pièces
cat("\nFamilles et naissances :\n"); print(d[, .(familles = .N, naissances = sum(b)), by = n][order(n)])
fic <- setNames(lapply(2:4, function(k) { f <- tempfile(fileext = ".rds"); saveRDS(d[n == k], f, compress = FALSE); f }), 2:4)
bruts <- d[, .(familles = .N, naissances = sum(b), taux_pct = 100 * sum(w * b) / sum(w), D0 = mean(D0), D1 = mean(D1)), by = .(n, p, expose)][order(n, p, expose)]
cat("\nTaux de naissance bruts (%), selon les pièces et la composition par sexe :\n"); print(bruts)
rangs <- rbindlist(rangs); cat("\nPart des naissances des couples selon le rang (%) :\n"); print(dcast(rangs, rang ~ annee, value.var = "part_pct"))
#  Goût pour une fratrie mixte : troisième naissance, enfants des deux sexes / de même sexe, logements où la norme est respectée
gout <- rbindlist(lapply(c("dipl", "statut"), function(z) d[n == 2 & pieces >= 4, .(variable = z, rapport = (sum(w * b * expose) / sum(w * expose)) / (sum(w * b * (1 - expose)) / sum(w * (1 - expose)))), by = .(modalite = get(z))]))
cat("\nTaux de troisième naissance, fratrie mixte rapportée à une fratrie de même sexe :\n"); print(gout)
rm(d); invisible(gc())

# ── Modèles ─────────────────────────────────────────────────────────────────
EF   <- "age^annee + dept^annee + dipl^annee + tact^annee + tactc^annee + cs^annee + com^annee + statut^annee + demenage^annee"
CTRL <- "dipl + tact + tactc + cs + com + statut + demenage"        # Poisson : contrôles en indicatrices, comme au script 76
SEXE <- "cellule + sexes"; ASSO <- "fratrie + sexes"
GOUT <- "expose:dipl + expose:cs + expose:com + expose:statut + expose:age10 + expose:annee"   # goût pour une fratrie mixte, variable
ligne <- function(m, v, k, champ, effet, modele) {
  ct <- coeftable(m)[v, ]; rel <- modele == "Poisson"; tr <- if (rel) function(x) 100 * (exp(x) - 1) else function(x) 100 * x
  data.table(bloc = "Modeles", rang = k + 1L, champ, effet, modele, variable = v, estimation = tr(ct[1]), ic_bas = tr(ct[1] - 1.96 * ct[2]),
             ic_haut = tr(ct[1] + 1.96 * ct[2]), se = 100 * ct[2], p = ct[4], n = nobs(m))
}
lin <- function(x, v, ef, k, champ, effet) ligne(feols(as.formula(paste("b ~", v, "|", EF, "+", ef)), x, weights = ~w, cluster = ~canton, lean = TRUE), v, k, champ, effet, "Lineaire")
poi <- function(x, v, ef, k, champ, effet, plus = "") ligne(fepois(as.formula(paste("b ~", v, "+", CTRL, plus, "| age + dept +", ef)), x, weights = ~w, cluster = ~canton, lean = TRUE, mem.clean = TRUE),
                                                 v, k, champ, effet, "Poisson")
ecart <- function(x, v, k) {                 # les deux variations dans un même modèle, et leur différence
  x <- copy(x); x[, moy := sum(w * get(v)) / sum(w), by = cellule][, dev := get(v) - moy]
  m <- fepois(as.formula(paste("b ~ dev + moy +", CTRL, "| age + dept +", ASSO)), x, weights = ~w, cluster = ~canton)
  V <- vcov(m)[c("dev", "moy"), c("dev", "moy")]; e <- coef(m)[["dev"]] - coef(m)[["moy"]]; s <- sqrt(V[1, 1] + V[2, 2] - 2 * V[1, 2])
  data.table(bloc = "Modeles", rang = k + 1L, champ = "Toutes", effet = "Selon le sexe moins association", modele = "Poisson", variable = v,
             estimation = 100 * (exp(e) - 1), ic_bas = 100 * (exp(e - 1.96 * s) - 1), ic_haut = 100 * (exp(e + 1.96 * s) - 1), se = 100 * s, p = 2 * pnorm(-abs(e / s)), n = nobs(m))
}
installes <- function(x, v, k) {              # l'effet diffère-t-il entre les installés de cinq ans ou plus et les autres ?
  x <- copy(x); x[, `:=`(anciens = get(v) * (anc >= 5), autres = get(v) * (anc < 5), cel2 = paste(cellule, anc >= 5), sex2 = paste(sexes, anc >= 5))]
  m <- fepois(as.formula(paste("b ~ anciens + autres +", CTRL, "| age + dept + cel2 + sex2")), x, weights = ~w, cluster = ~canton)
  V <- vcov(m)[c("anciens", "autres"), c("anciens", "autres")]; e <- coef(m)[["anciens"]] - coef(m)[["autres"]]; s <- sqrt(V[1, 1] + V[2, 2] - 2 * V[1, 2])
  data.table(bloc = "Modeles", rang = k + 1L, champ = "Installes 5 ans et plus moins les autres", effet = "Selon le sexe", modele = "Poisson", variable = v,
             estimation = 100 * (exp(e) - 1), ic_bas = 100 * (exp(e - 1.96 * s) - 1), ic_haut = 100 * (exp(e + 1.96 * s) - 1), se = 100 * s, p = 2 * pnorm(-abs(e / s)), n = nobs(m))
}
verifs <- function(x, v, besoin, k) {
  x <- copy(x); x[, predit := fitted(feols(as.formula(paste("b ~ 1 |", EF)), x, weights = ~w), na.rm = FALSE)]   # NA pour les familles écartées (cellule isolée)
  e <- feols(as.formula(paste("predit ~", v, "|", SEXE)), x, weights = ~w, cluster = ~canton)
  a <- feols(as.formula(paste("pieces ~", besoin, "| age^annee + dept^annee + dipl^annee + cs^annee + fratrie")), x, weights = ~w, cluster = ~canton)
  r <- rbind(ligne(e, v, k, "Toutes", "Equilibre : taux predit", "Lineaire"), ligne(a, besoin, k, "Toutes", "Adaptation : pieces par piece requise", "Lineaire"))
  s <- rbindlist(lapply(c("P", "H"), function(z) { x[, stat := as.numeric(statut == z)]
    ligne(feols(as.formula(paste("stat ~", v, "|", SEXE)), x, weights = ~w, cluster = ~canton), v, k, "Toutes", paste("Equilibre :", c(P = "proprietaires", H = "locataires HLM")[[z]]), "Lineaire") }))
  r[2, `:=`(estimation = estimation / 100, ic_bas = ic_bas / 100, ic_haut = ic_haut / 100, se = se / 100)]
  rbind(r, s)
}
tache <- function(t) {
  setFixest_nthreads(1); setFixest_notes(FALSE); setDTthreads(2)
  k <- t$k; x <- readRDS(fic[[as.character(k)]]); v <- if (k == 3) "D1" else "D0"; vp <- paste0(v, "pl"); seuil <- if (k == 3) 5 else 4 + (k == 4)
  switch(t$quoi,
    lineaire = rbind(lin(x, v, SEXE, k, "Toutes", "Selon le sexe"), lin(x[anc >= 2], v, SEXE, k, "Installes 2 ans et plus", "Selon le sexe"),
                     lin(x[anc >= 5], v, SEXE, k, "Installes 5 ans et plus", "Selon le sexe"), lin(x[pieces >= seuil], vp, SEXE, k, "Placebo", "Selon le sexe"),
                     lin(x, "D1", ASSO, k, "Toutes", "Association"), verifs(x, v, if (k == 3) "b1" else "b0", k)),
    poisson = rbind(poi(x, v, SEXE, k, "Toutes", "Selon le sexe"), poi(x[anc >= 5], v, SEXE, k, "Installes 5 ans et plus", "Selon le sexe"),
                    poi(x[pieces >= seuil], vp, SEXE, k, "Placebo", "Selon le sexe")),
    gout = rbind(poi(x, v, SEXE, k, "Gout variable", "Selon le sexe", paste("+", GOUT)),
                 if (k == 3) rbind(poi(x[anc < 5], v, SEXE, k, "Installes moins de 5 ans", "Selon le sexe"),
                                   poi(x[anc >= 5 & pieces >= seuil], vp, SEXE, k, "Placebo, installes 5 ans et plus", "Selon le sexe"), installes(x, v, k)),
                 if (k == 2) poi(x[pieces %in% 3:5], v, SEXE, k, "Gout variable, 3 a 5 pieces", "Selon le sexe", paste("+", GOUT))),
    association = rbind(poi(x, "D1", ASSO, k, "Toutes", "Association"), if (k == 3) ecart(x, "D1", k),
                        if (k != 3) poi(x[pieces >= seuil], "expose", "cellule", k, "Norme sans effet", "Fratrie mixte")))
}
#  Quatre processus, un seul fil dans chacun : avec les effets fixes croisés, le calcul parallèle de fixest fait
#  planter R (voir le script 57), et la mémoire ne suffit pas pour plus de deux modèles du troisième enfant à la fois.
f <- function(k, quoi) lapply(quoi, function(q) list(k = k, quoi = q))
files <- list(f(2, c("poisson", "lineaire")), f(2, c("gout", "association")), f(3, c("lineaire", "poisson", "association", "gout")),
              f(4, c("lineaire", "poisson", "association", "gout")))
cl <- makeCluster(4, outfile = "")
invisible(clusterEvalQ(cl, suppressPackageStartupMessages({library(data.table); library(fixest)})))
clusterExport(cl, c("fic", "EF", "CTRL", "GOUT", "SEXE", "ASSO", "ligne", "lin", "poi", "ecart", "installes", "verifs", "tache"))
t0 <- Sys.time()
res <- rbindlist(clusterApply(cl, files, function(f) rbindlist(lapply(f, function(t) {
  d0 <- Sys.time(); r <- tache(t); gc(); r[, secondes := as.numeric(difftime(Sys.time(), d0, units = "secs"))]; cat(format(Sys.time(), "%H:%M:%S"), "rang", t$k + 1, t$quoi, "fait\n"); r }))))
stopCluster(cl); unlink(unlist(fic))
cat("\nModèles :", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "s\n")
setorder(res, rang, effet, modele)
options(width = 200); print(res[, .(rang, champ, effet, modele, variable, est = round(estimation, 2), bas = round(ic_bas, 2), haut = round(ic_haut, 2), p = round(p, 3), n, s = round(secondes))], nrows = 100)

fwrite(rbind(res[, !"secondes"], norme[, .(bloc = "Norme", rang = n + 1L, jeunes, aines, avant_min, avant_max, apres_min, apres_max)],
             bruts[, .(bloc = "Taux bruts", rang = n + 1L, p_pieces = p, expose, familles, naissances, taux_pct, D0, D1)],
             rangs[, .(bloc = "Part des naissances", rang, champ = annee, estimation = part_pct)], gout[, .(bloc = "Gout pour une fratrie mixte", champ = variable, effet = modalite, estimation = rapport)], fill = TRUE), "Output/sexe_des_enfants.csv")
cat("\nÉcrit : Output/sexe_des_enfants.csv\n")
