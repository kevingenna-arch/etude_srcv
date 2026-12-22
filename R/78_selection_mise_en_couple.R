# ============================================================================
#  SRCV — 78. Recensement : le logement des couples s'est-il amélioré, ou les
#             couples mal logés manquent-ils ?
# ----------------------------------------------------------------------------
#  Le script 68 compare le logement des couples de 2014 et de 2023 à âge et
#  nombre d'enfants donnés : il s'est plutôt amélioré, d'où une part négative
#  dans le recul de la natalité. Mais on n'observe que les couples formés, et la
#  vie en couple a reculé. Si les couples qui ne se forment plus sont ceux qui
#  auraient été les plus à l'étroit, l'amélioration est un effet de composition.
#   1. Logement des couples à âge donné, 2014 et 2023 (structure par âge de 2023).
#   2. Couples « manquants » : ceux qui existeraient en 2023 si la part des femmes
#      en couple à chaque âge était restée celle de 2014,
#         M(a) = C_2023(a) x [p_2014(a) − p_2023(a)] / p_2023(a).
#      Seuil : part de ces couples qui devraient être sans place pour un enfant
#      pour annuler l'amélioration observée chez les couples sans enfant.
#   3. Part plausible, d'après les caractéristiques observées : on répartit les
#      couples manquants entre cellules (âge, diplôme, taille de commune,
#      département) selon le recul de la vie en couple de chaque cellule, et on
#      leur donne la part sans place des couples de la cellule en 2014.
#   4. Part du logement dans le recul de la natalité (équation du script 68, place
#      pour un enfant) quand on réintroduit les couples manquants, supposés sans
#      enfant, avec une part sans place donnée ; borne : tous sans place.
#  Intervalle du seuil : 1 000 tirages de bootstrap par canton-ou-ville. Les mêmes
#  cantons sont tirés aux deux millésimes : ce sont les mêmes territoires, et des
#  tirages séparés compteraient par exemple Paris trois fois en 2014 et zéro en
#  2023. Paris et Lyon changent de code en 2023 : codes harmonisés (script 67).
#  Les parts en couple, estimées sur toutes les femmes, sont tenues pour connues.
#  Champ : France métropolitaine, couples de la famille principale (script 48) ;
#  femmes de tous ménages pour la vie en couple (cache du script 66).
#  Durée : environ 30 s. Sortie : Output/selection_mise_en_couple.csv
# ============================================================================

source("R/00_utils.R")
source("R/00_config.R")
suppressPackageStartupMessages(library(data.table)); setDTthreads(6)

ANS <- c("2014", "2023"); AGES <- 20:34; GRAINE <- 2026L; B <- 1000L
IDF_PC <- c("92", "93", "94")
harmoniser <- function(x) fcase(x == "75ZZ", "7599", x == "69ZZ", "6999", rep(TRUE, length(x)), x)   # comme au script 67
lire_couples <- function(an) {
  d <- as.data.table(readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", an, ".rds"))))
  d[metrodom == "M" & surf %in% as.character(1:7) & !is.na(place) & !is.na(stocd),
    .(annee, w = poids, b = naiss01, age = age_femme, k = pmin(nb_enf_avant, 3L), place = as.integer(place),
      s60 = surf %in% c("1", "2", "3"), petit = pieces <= 2, dipl = as.character(diplome4), dept, cv = harmoniser(sub(" .*", "", hh)),
      com_cl = fcase(commune == "75056", "Paris", dept %in% IDF_PC, "Petite couronne", is.na(pop_commune), "Commune non decoupee en IRIS",
                     pop_commune < 20000, "Moins de 20 000 hab.", pop_commune < 100000, "20 000 a 99 999 hab.", default = "100 000 hab. ou plus"))]
}
cp <- rbindlist(lapply(ANS, lire_couples)); cp[, sp := place >= 2L]
f <- as.data.table(readRDS(file.path(DIR_RP, "_extrait", "cohabitation_cellules.rds")))[annee %in% ANS & sexe == "2"]
stopifnot(setequal(unique(cp$com_cl), unique(f$com_cl)), all(na.omit(unique(cp$dipl)) %in% unique(f$dipl)))
f[, cpl := cohab == "En couple"]

# ── §1 Logement des couples à âge donné ─────────────────────────────────────
p <- dcast(f[, .(p = sum(n * cpl) / sum(n)), by = .(annee, age)], age ~ annee, value.var = "p")
setnames(p, ANS, c("p0", "p1"))
nf <- f[annee == "2023", .(n1 = sum(n)), by = age]
a_age <- function(var, sel) {                # moyenne à structure par âge des couples de 2023
  x <- cp[age %in% AGES & eval(sel), .(m = sum(w * get(var)) / sum(w), W = sum(w)), by = .(annee, age)]
  z <- dcast(x, age ~ annee, value.var = c("m", "W")); 100 * z[, c(sum(m_2014 * W_2023), sum(m_2023 * W_2023)) / sum(W_2023)]
}
niv <- rbindlist(list(
  as.list(c("Femmes en couple", 100 * p[age %in% AGES][nf, on = "age", nomatch = 0][, c(sum(p0 * n1), sum(p1 * n1)) / sum(n1)])),
  as.list(c("Couples sans enfant : sans place pour un enfant", a_age("sp", quote(k == 0)))),
  as.list(c("Couples sans enfant : moins de 60 m2", a_age("s60", quote(k == 0)))),
  as.list(c("Tous les couples : moins de 60 m2", a_age("s60", quote(TRUE)))),
  as.list(c("Tous les couples : une ou deux pieces", a_age("petit", quote(TRUE)))),
  as.list(c("Part des couples sans enfant", {cp[, k0 := k == 0]; a_age("k0", quote(TRUE))}))))
setnames(niv, c("grandeur", "v2014", "v2023")); niv[, `:=`(v2014 = as.numeric(v2014), v2023 = as.numeric(v2023))]
cat("§1 Femmes de", min(AGES), "à", max(AGES), "ans, structure par âge de 2023 (%) :\n"); print(niv[, .(grandeur, round(v2014, 1), round(v2023, 1))])

# ── §2 Couples manquants et seuil ───────────────────────────────────────────
s <- cp[k == 0, .(s = sum(w * sp) / sum(w), W0 = sum(w)), by = .(annee, age)]
z <- dcast(s, age ~ annee, value.var = c("s", "W0"))[p, on = "age", nomatch = 0][cp[annee == "2023", .(C = sum(w)), by = age], on = "age", nomatch = 0]
z[, M := C * pmax(p0 - p1, 0) / p1]
seuil <- function(y, part_k0) {              # part sans place des manquants qui ramène l'ensemble au niveau de 2014, à âge donné
  m <- part_k0 * y$M; (sum(y$s_2014 * (y$W0_2023 + m)) - sum(y$s_2023 * y$W0_2023)) / sum(m)
}
y <- z[age %in% AGES]
manq <- 100 * sum(y$M) / sum(y$C); s14 <- 100 * weighted.mean(y$s_2014, y$M)
set.seed(GRAINE)
cantons <- sort(unique(cp$cv)); tirages <- rmultinom(B, length(cantons), rep(1, length(cantons)))
x_ca <- cp[k == 0 & age %in% AGES, .(a = sum(w * sp), t = sum(w)), by = .(annee, cv, age)]
tir <- function(an) {                        # part sans place par tirage (lignes) et par âge (colonnes)
  mat <- function(v) { m <- dcast(x_ca[annee == an], cv ~ age, value.var = v, fill = 0)
    o <- matrix(0, length(cantons), length(AGES)); o[match(m$cv, cantons), ] <- as.matrix(m[, -1]); o }
  crossprod(tirages, mat("a")) / crossprod(tirages, mat("t"))
}
b0 <- tir("2014"); b1 <- tir("2023")
ecart <- 100 * as.vector((b1 - b0) %*% y$W0_2023) / sum(y$W0_2023)
cat("\nÉcart 2023 - 2014 de la part sans place, à âge donné :", round(100 * sum((y$s_2023 - y$s_2014) * y$W0_2023) / sum(y$W0_2023), 2),
    " IC à 95 % [", paste(round(quantile(ecart, c(.025, .975)), 2), collapse = " ; "), "]\n")
bs <- sapply(seq_len(B), function(i) {v <- copy(y); v[, `:=`(s_2014 = b0[i, ], s_2023 = b1[i, ])]; c(seuil(v, 1), seuil(v, .7))})
ic <- 100 * apply(bs, 1, quantile, c(.025, .975))
res2 <- data.table(grandeur = c("Couples manquants, en % des couples observes", "Part sans place en 2014 aux memes ages",
                                "Seuil, manquants tous sans enfant", "Seuil, 70 % des manquants sans enfant", "Ecart 2023-2014, sans enfant sans place"),
                   valeur = c(manq, s14, 100 * seuil(y, 1), 100 * seuil(y, .7), 100 * sum((y$s_2023 - y$s_2014) * y$W0_2023) / sum(y$W0_2023)),
                   ic_bas = c(NA, NA, ic[1, ], quantile(ecart, .025)), ic_haut = c(NA, NA, ic[2, ], quantile(ecart, .975)))
cat("\n§2 Couples manquants et seuil d'annulation (%) :\n"); print(res2[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)])

# ── §3 Part sans place plausible, d'après les caractéristiques observées ────
cp[, age5 := cut(age, c(19, 24, 29, 34), labels = c("20-24", "25-29", "30-34"))]; f[, age5 := cut(age, c(19, 24, 29, 34), labels = c("20-24", "25-29", "30-34"))]
plausible <- function(cles) {
  e <- dcast(f[!is.na(age5), .(p = sum(n * cpl) / sum(n), n = sum(n)), by = c("annee", cles)], as.formula(paste(paste(cles, collapse = "+"), "~ annee")), value.var = c("p", "n"))
  e <- merge(e, cp[annee == "2014" & k == 0 & !is.na(age5), .(s = sum(w * sp) / sum(w), obs = .N), by = cles], by = cles)
  e <- e[!is.na(p_2014) & !is.na(p_2023)]; e[, M := n_2023 * (p_2014 - p_2023)]          # recul net : les cellules en hausse comptent en négatif
  data.table(cellules = paste(cles, collapse = " x "), part_sans_place = 100 * e[, sum(M * s) / sum(M)], n_cellules = nrow(e),
             couverture = 100 * e[, sum(M)] / f[!is.na(age5), {q <- .SD[, .(p = sum(n * cpl) / sum(n), n = sum(n)), by = c("annee", cles)]
               w <- dcast(q, as.formula(paste(paste(cles, collapse = "+"), "~ annee")), value.var = c("p", "n")); sum(w$n_2023 * (w$p_2014 - w$p_2023), na.rm = TRUE)}])
}
pl <- rbindlist(lapply(list("age", c("age", "dipl"), c("age", "com_cl"), c("age5", "dept"), c("age5", "com_cl", "dipl"), c("age5", "dept", "com_cl")), plausible))
cat("\n§3 Part sans place des couples manquants d'après leurs caractéristiques (%) :\n"); print(pl[, .(cellules, round(part_sans_place, 1), n_cellules, round(couverture, 1))])

# ── §4 Part du logement dans le recul, couples manquants réintroduits ───────
icf <- f[, .(r = sum(naiss) / sum(n)), by = .(annee, age)][, .(v = sum(r)), by = annee]
dv <- icf[annee == "2023", v] - icf[annee == "2014", v]
part_logement <- function(x23, var = "place", parite = TRUE) {
  x14 <- cp[annee == "2014"]; g <- if (parite) c("age", "k") else "age"
  a <- x14[, .(w = sum(w)), by = c(g, var)][, s0 := w / sum(w), by = g]
  b1 <- x23[, .(r1 = sum(w * b) / sum(w)), by = c(g, var)]
  kk <- x23[, .(W = sum(w), R = sum(w * b) / sum(w)), by = g][, S := W / sum(W), by = age]
  m <- merge(merge(a, b1, by = c(g, var), all.x = TRUE), kk, by = g); m[is.na(r1), r1 := R]
  q <- merge(m[, .(cf = sum(S * s0 * r1)), by = age], kk[, .(o = sum(S * R)), by = age], by = "age")[p, on = "age", nomatch = 0]
  100 * q[, sum(p1 * (o - cf))] / dv
}
x23 <- cp[annee == "2023", .(age, k, place, w, b = as.numeric(b))]
r0 <- x23[k == 0, .(b = sum(w * b) / sum(w)), by = .(age, place)]
avec_manquants <- function(part) {           # part : NULL = celle de 2014 au même âge ; sinon une part commune à tous les âges
  t <- if (is.null(part)) z$s_2014 else rep(part, nrow(z))
  add <- rbind(z[, .(age, k = 0L, place = 2L, w = M * t)], z[, .(age, k = 0L, place = 1L, w = M * (1 - t))])[r0, on = c("age", "place"), nomatch = 0]
  part_logement(rbind(x23, add[, .(age, k, place, w, b)]))
}
ob <- max(pl$part_sans_place) / 100
v0 <- avec_manquants(0); v1 <- avec_manquants(1); cinq <- (5 - v0) / (v1 - v0)   # la contribution est linéaire dans la part sans place
stopifnot(abs(avec_manquants(cinq) - 5) < 1e-6)
res4 <- data.table(hypothese = c("Reference : couples observes", "Part de 2014 au meme age", "Part maximale d'apres les caracteristiques", "Seuil", "Pour 5 % du recul", "Tous sans place",
                                 "Surface, a age et nombre d'enfants donnes", "Surface, a age donne seulement"),
                   part_sans_place = c(NA, s14, 100 * ob, 100 * seuil(y, 1), 100 * cinq, 100, NA, NA),
                   part_du_recul = c(part_logement(x23), avec_manquants(NULL), avec_manquants(ob), avec_manquants(seuil(y, 1)), avec_manquants(cinq), v1,
                                     part_logement(cp[annee == "2023", .(age, k, s60, w, b = as.numeric(b))], "s60"),
                                     part_logement(cp[annee == "2023", .(age, k, s60, w, b = as.numeric(b))], "s60", FALSE)))
cat("\n§4 Part du logement dans le recul des naissances par femme (%) :\n"); print(res4[, .(hypothese, round(part_sans_place, 1), round(part_du_recul, 1))])
ref <- read.csv("Output/decomposition_recensement.csv", encoding = "UTF-8"); ref <- ref$part_pct[which(ref$variable == "Place pour un enfant")][1]
stopifnot(abs(res4$part_du_recul[1] - ref) < 0.05)   # même calcul que le script 68

fwrite(rbind(niv[, .(bloc = "Niveaux", grandeur, valeur = v2023, valeur_2014 = v2014)],
             res2[, .(bloc = "Manquants", grandeur, valeur, ic_bas, ic_haut)],
             pl[, .(bloc = "Plausible", grandeur = cellules, valeur = part_sans_place)],
             res4[, .(bloc = "Part du recul", grandeur = hypothese, valeur = part_du_recul, part_sans_place)], fill = TRUE),
       "Output/selection_mise_en_couple.csv")
cat("\nÉcrit : Output/selection_mise_en_couple.csv\n")
