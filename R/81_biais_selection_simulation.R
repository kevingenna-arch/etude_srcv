# ============================================================================
#  Simulation — 81. Quel effet du logement reste compatible avec les données ?
# ----------------------------------------------------------------------------
#  Chaîne de Markov mensuelle de couples sans enfant, prolongement du script 77.
#  Un couple forme un projet (probabilité h), conçoit (c), et l'enfant naît neuf
#  mois plus tard ; il sort du champ aux 12 mois de l'enfant, ou par
#  vieillissement et séparation (out). Il occupe un logement sans place (S) ou
#  avec place (L). Trois mécanismes creusent l'écart de naissances :
#   - EFFET DU LOGEMENT : sans place, h et c sont multipliés par (1 - E). Pour un
#     couple donné qui ne déménage pas, le rythme des conceptions baisse de E ;
#   - DÉPARTS : un couple sans place déménage davantage quand il a un projet ou
#     attend un enfant (mp) et après la naissance (mb), et va plus souvent vers
#     un logement avec place (q). S'y ajoute une mobilité ordinaire propre aux
#     logements sans place (mS), qui ne dépend pas du projet ;
#   - PRÉFÉRENCES : une part u des couples formés n'aura jamais de projet ; elle
#     peut choisir plus souvent un logement sans place (lt).
#  Une part z des autres couples s'installe alors que l'enfant est déjà en projet
#  ou en route (étape tirée entre le projet et la fin de la grossesse), dont une
#  part szn dans un logement sans place.
#  Pour chaque valeur imposée de E, les autres paramètres sont ajustés aux
#  moments du script 80 (recensement, moyenne des trois millésimes : répartition
#  et taux relatifs par place et ancienneté ; panel SRCV : naissances et
#  déménagements à un et quatre ans des couples sans enfant, et déménagements de
#  ceux qui viennent d'avoir le premier).
#  Le panel retrouve moins souvent les couples qui déménagent : f est leur
#  probabilité d'être suivis, relativement aux autres.
#  Critère : somme des carrés des écarts au recensement, rapportés à une
#  tolérance (0,5 point pour le taux, 1 point pour les parts, 5 % pour les taux
#  relatifs), plus déviance multinomiale du panel. Ces tolérances dépassent les
#  erreurs d'échantillonnage (le plus souvent 1 à 5 % pour les taux relatifs d'un
#  millésime) : elles disent la précision demandée à un modèle aussi simple.
#  On juge compatibles les valeurs de E dont le critère dépasse le minimum de
#  moins de 3,84 (seuil usuel à 5 %) ; c'est un repère et non un test exact. Les
#  variantes doublent les tolérances et les divisent par deux.
#  Usage : Rscript R/81_biais_selection_simulation.R reference
#          puis                                      variantes
#  Sorties : Output/biais_selection_simulation_{reference,variantes}.csv (une
#  ligne par cas, modèle et valeur de E : critère, paramètres, moments simulés,
#  écarts qui resteraient sans l'un des mécanismes)
# ============================================================================

suppressPackageStartupMessages({library(dplyr); library(purrr); library(tidyr); library(readr); library(parallel)})
MODE <- c(commandArgs(TRUE), "reference")[1]; stopifnot(MODE %in% c("reference", "variantes"))

# ── §1 Moteur ───────────────────────────────────────────────────────────────
#  Étapes : 1 trop tôt, 2 sans projet, 3 projet, 4 à 12 grossesse, 13 à 24 enfant de 0 à 11 mois
K <- 24L; CASES <- c("Lr", "Lm", "Li", "Sr", "Sm", "Si")
CEL <- c("0=", "0L", "0S", "B=", "BL", "BS"); CELN <- c("N=", "NL", "NS")
BORNES <- rbind(h = c(.004, .10), c = c(.10, .25), m0 = c(.002, .03), mS = c(0, .06), mp = c(0, .30), mb = c(0, .30), q = c(.40, 1),
                sLS = c(.02, .70), sSS = c(.02, .80), s_new = c(.10, .80), out = c(.004, .015), u = c(0, .5), lt = c(0, 3), z = c(0, .6), szn = c(.01, .6), f = c(.30, 1),
                #  propres aux variantes : durée 1/a d'une étape « trop tôt » et choix du logement à cette étape (lt0) ; destination des couples
                #  avec projet ou enfant partis de L (qL ; 0 : comme q) ; E porte aussi sur la conception (ec = 1) ou sur le seul projet (ec = 0)
                a = c(.005, .5), lt0 = c(0, 4), qL = c(.6, 1), ec = c(0, 1))
NOMS <- rownames(BORNES)
decale <- function(s, lt) if (lt == 0) s else plogis(qlogis(s) + lt)
trans <- function(a, h, c, o, n) {
  G <- matrix(0, n, n); G[1, 1] <- (1 - a) * o; G[2, 1] <- a * o; G[2, 2] <- (1 - h) * o; G[3, 2] <- h * o; G[3, 3] <- (1 - c) * o; G[4, 3] <- c * o
  G[cbind(5:n, 4:(n - 1))] <- 1; G
}
transS <- function(p, E, a, o, n) trans(a, p[["h"]] * (1 - E), p[["c"]] * (1 - E * p[["ec"]]), o, n)
regles <- function(p, lt, n) {qL <- if (p[["qL"]] > 0) p[["qL"]] else p[["q"]]; list(
  dS = p[["m0"]] + p[["mS"]] + c(0, 0, rep(p[["mp"]], 10), rep(p[["mb"]], n - 12)), dL = rep(p[["m0"]], n),
  vS = c(decale(p[["sSS"]], lt), p[["sSS"]], rep(1 - p[["q"]], n - 2)), vL = c(decale(p[["sLS"]], lt), p[["sLS"]], rep(1 - qL, n - 2)))}
#  Type 2, qui n'aura jamais de projet : une seule étape, d'où un calcul direct
jamais <- function(p) {
  o <- 1 - p[["out"]]; d <- c(p[["m0"]] + p[["mS"]], p[["m0"]]); v <- c(decale(p[["sSS"]], p[["lt"]]), decale(p[["sLS"]], p[["lt"]])); sn <- decale(p[["s_new"]], p[["lt"]])
  a <- (1 - d) * o; M <- d * o / (1 - a); x <- solve(diag(2) - rbind(v * M, (1 - v) * M), c(sn, 1 - sn))      # a : maintien dans le logement ; M : départs par arrivée
  n <- function(i) {m <- matrix(0, K, 3); m[1, ] <- x[i] / (1 - a[i]) * c(1 - a[i]^13, a[i]^13 - a[i]^49, a[i]^49); m}
  list(S = n(1), L = n(2), a = 0, lt = p[["lt"]], jamais = TRUE)
}
#  État stationnaire d'un type : couples par étape et ancienneté (moins de 13 mois, 13 à 48, 49 et plus).
#  Type 1 : aura un projet ; type 2 : reste à l'étape 1.
un_type <- function(p, E, type) {
  if (type == 2) return(jamais(p))
  a <- p[["a"]]; z <- p[["z"]]; lt <- p[["lt0"]]; o <- 1 - p[["out"]]; r <- regles(p, lt, K)
  GS <- transS(p, E, a, o, K); GL <- trans(a, p[["h"]], p[["c"]], o, K); I <- diag(K); j <- 3:12
  AS <- (1 - r$dS) * GS; AL <- (1 - r$dL) * GL; TS <- solve(I - AS); TL <- solve(I - AL)
  MS <- r$dS * (GS %*% TS); ML <- r$dL * (GL %*% TL); sn <- decale(p[["s_new"]], lt); b <- numeric(2 * K)
  b[1] <- (1 - z) * sn; b[K + 1] <- (1 - z) * (1 - sn); b[j] <- z * p[["szn"]] / 10; b[K + j] <- z * (1 - p[["szn"]]) / 10
  x <- solve(diag(2 * K) - rbind(cbind(r$vS * MS, r$vL * ML), cbind((1 - r$vS) * MS, (1 - r$vL) * ML)), b)
  anc <- function(A, T, v) {t0 <- T %*% v; for (k in 1:13) v <- A %*% v; t13 <- T %*% v; for (k in 1:36) v <- A %*% v; t49 <- T %*% v; cbind(t0 - t13, t13 - t49, t49)}
  list(S = anc(AS, TS, x[1:K]), L = anc(AL, TL, x[(K + 1):(2 * K)]), a = a, lt = lt)
}
simuler <- function(p, E, types = 1:2) {
  z <- lapply(types, function(k) un_type(p, E, k)); w <- c(1 - p[["u"]], p[["u"]])[types]
  so <- function(g) Reduce(`+`, Map(function(t, w) w * g(t), z, w))
  N <- so(function(t) c(colSums(t$L), colSums(t$S))); B <- so(function(t) c(colSums(t$L[13:K, ]), colSums(t$S[13:K, ])))
  names(N) <- names(B) <- CASES; tx <- B / N
  list(taux = 100 * sum(B) / sum(N), part = 100 * N / sum(N), rel = tx / tx[["Li"]], N = N, B = B, z = z, w = w)
}
#  Devenir, aux horizons demandés (en mois), des couples encore sans enfant
#  (étapes 1 à 12) et de ceux dont l'enfant a moins d'un an (13 à 24), partis de S
#  ou de L : quatre colonnes
devenir <- function(p, E, t, H) {
  if (isTRUE(t$jamais)) {                   # deux états ; s : n'a pas déménagé, m : a déménagé ; deux départs, S et L
    d <- c(p[["m0"]] + p[["mS"]], p[["m0"]]); v <- c(decale(p[["sSS"]], t$lt), decale(p[["sLS"]], t$lt)); sS <- c(sum(t$S), 0); sL <- c(0, sum(t$L)); mS <- mL <- c(0, 0); R <- list()
    for (k in seq_len(max(H))) {fS <- d[1] * (sS + mS); fL <- d[2] * (sL + mL); mS <- (1 - d[1]) * mS + v[1] * fS + v[2] * fL; mL <- (1 - d[2]) * mL + (1 - v[1]) * fS + (1 - v[2]) * fL
      sS <- (1 - d[1]) * sS; sL <- (1 - d[2]) * sL; if (k %in% H) R[[as.character(k)]] <- cbind(rbind(sS + sL, mL, mS, 0, 0, 0), 0, 0)}
    return(R)
  }
  K1 <- K + 1L; GS <- transS(p, E, t$a, 1, K1); GL <- trans(t$a, p[["h"]], p[["c"]], 1, K1); GS[K1, K1] <- GL[K1, K1] <- 1
  r <- regles(p, t$lt, K1); S0 <- L0 <- S1 <- L1 <- matrix(0, K1, 4); n <- 1:12; b <- 13:K1; i <- 13:K; R <- list(); s <- colSums
  S0[n, 1] <- rowSums(t$S)[n]; L0[n, 2] <- rowSums(t$L)[n]; S0[i, 3] <- rowSums(t$S)[i]; L0[i, 4] <- rowSums(t$L)[i]
  for (k in seq_len(max(H))) {S0 <- GS %*% S0; S1 <- GS %*% S1; L0 <- GL %*% L0; L1 <- GL %*% L1
    aS <- r$dS * (S0 + S1); aL <- r$dL * (L0 + L1); S1 <- (1 - r$dS) * S1 + r$vS * aS + r$vL * aL; L1 <- (1 - r$dL) * L1 + (1 - r$vS) * aS + (1 - r$vL) * aL
    S0 <- (1 - r$dS) * S0; L0 <- (1 - r$dL) * L0
    if (k %in% H) R[[as.character(k)]] <- rbind(s((S0 + L0)[n, ]), s(L1[n, ]), s(S1[n, ]), s((S0 + L0)[b, ]), s(L1[b, ]), s(S1[b, ]))}
  R
}
#  Par horizon : $sans (issues CEL) et $ne (issues CELN), en parts, selon le logement de départ
transitions <- function(p, E, s, H = c(12L, 48L), f = p[["f"]]) {
  P <- Map(function(t, w) lapply(devenir(p, E, t, H), `*`, w), s$z, s$w); part <- function(x, nom) {x <- sweep(x, 2, colSums(x), "/"); dimnames(x) <- list(nom, c("S", "L")); x}
  sapply(as.character(H), function(h) {x <- Reduce(`+`, lapply(P, `[[`, h)) * c(1, f, f, 1, f, f); list(sans = part(x[, 1:2], CEL), ne = part(x[4:6, 3:4], CELN))}, simplify = FALSE)
}
#  Écart relatif sans place / avec place : tous les couples, et installés depuis cinq ans ou plus
ecart_tous <- function(s) 100 * (sum(s$B[4:6]) / sum(s$N[4:6]) / (sum(s$B[1:3]) / sum(s$N[1:3])) - 1)
ecart_5ans <- function(s) 100 * (s$rel[["Si"]] - 1)
#  Écarts aux données, dont la somme des carrés est le critère : écarts au recensement
#  rapportés à leur tolérance, puis résidus de déviance du panel
ecarts <- function(s, O, C) {
  if (isTRUE(C$sans_profil)) {o <- list(B = O$part[CASES] * c(O$rel, Li = 1)[CASES], N = O$part[CASES])   # une seule part et un seul écart
    e <- c((s$taux - O$taux) / .5, sum(s$part[4:6]) - sum(o$N[4:6]), log((1 + ecart_tous(s) / 100) / (1 + ecart_tous(o) / 100)) / .05)
  } else e <- c((s$taux - O$taux) / .5, s$part[names(O$part)] - O$part, log(s$rel[names(O$rel)] / O$rel) / .05)
  e / c(C$tol, 1)[1]
}
ecarts_panel <- function(p, E, s, P) {
  tr <- transitions(p, E, s); d <- function(n, q) {m <- sum(n) * pmax(q, 1e-12); sign(n - m) * sqrt(pmax(2 * (ifelse(n > 0, n * log(n / m), 0) - (n - m)), 0))}
  unlist(lapply(names(P), function(H) lapply(c("S", "L"), function(g) c(d(P[[H]][[g]]$sans, tr[[H]]$sans[, g]), d(P[[H]][[g]]$ne, tr[[H]]$ne[, g])))))
}

# ── §2 Contrôle du moteur : même résultat en suivant des couples un par un ──
#  Une cohorte de n couples est suivie jusqu'à sa disparition ; le temps passé
#  dans chaque case est proportionnel à l'état stationnaire.
controle <- function(p, E, n = 1e5) {
  set.seed(81); t2 <- runif(n) < p[["u"]]; anc <- integer(n); N <- B <- numeric(6); deja <- !t2 & runif(n) < p[["z"]]; e <- ifelse(deja, sample(3:12, n, TRUE), 1L)
  S <- runif(n) < ifelse(deja, p[["szn"]], ifelse(t2, decale(p[["s_new"]], p[["lt"]]), decale(p[["s_new"]], p[["lt0"]])))
  while (length(e)) {
    cl <- 1L + (anc > 12) + (anc > 48) + 3L * S; N <- N + tabulate(cl, 6); B <- B + tabulate(cl[e >= 13], 6)
    v <- !((e <= 3 & runif(length(e)) < p[["out"]]) | e == K); e <- e[v]; S <- S[v]; anc <- anc[v]; t2 <- t2[v]; n <- length(e); if (!n) break
    fr <- ifelse(S, 1 - E, 1); x <- runif(n); avance <- ifelse(e == 1, !t2 & x < p[["a"]], ifelse(e == 2, x < p[["h"]] * fr, ifelse(e == 3, x < p[["c"]] * fr, TRUE))); e <- e + as.integer(avance)
    d <- runif(n) < p[["m0"]] + S * (p[["mS"]] + p[["mp"]] * (e >= 3 & e <= 12) + p[["mb"]] * (e >= 13))
    pS <- ifelse(e >= 3, 1 - p[["q"]], plogis(qlogis(ifelse(S, p[["sSS"]], p[["sLS"]])) + (e == 1) * ifelse(t2, p[["lt"]], p[["lt0"]])))
    S <- ifelse(d, runif(n) < pS, S); anc <- ifelse(d, 0L, anc + 1L)
  }
  names(N) <- names(B) <- CASES; tx <- B / N
  list(part = 100 * N / sum(N), rel = tx / tx[["Li"]], taux = 100 * sum(B) / sum(N))
}

# ── §3 Moments observés et cas étudiés ─────────────────────────────────────
M <- read_csv("Output/biais_selection_moments.csv", show_col_types = FALSE)
ANS <- c("2014", "2019", "2023")
moments <- function(an, ch) {               # moyenne des millésimes demandés (géométrique pour les taux relatifs)
  x <- M %>% filter(bloc == "Cases", annee %in% an, champ == ch) %>% group_by(terme) %>% summarise(k = n(), part = mean(part_pct), rr = exp(mean(log(rr))), taux = mean(taux_ensemble_pct))
  stopifnot(nrow(x) == 6, x$k == length(an)); r <- setNames(x$rr, x$terme); list(taux = x$taux[1], part = setNames(x$part, x$terme)[CASES], rel = r[setdiff(CASES, "Li")])
}
panel_obs <- function(ch) {x <- M %>% filter(bloc == "Panel", champ == ch)
  map(set_names(c("12", "48")), function(H) map(set_names(c("S", "L")), function(g) {y <- filter(x, mois == as.integer(H), depart == g); n <- setNames(y$n, y$terme); list(sans = n[CEL], ne = n[CELN])}))}
BASE <- c(a = 1, lt0 = 0, qL = 0, ec = 1)   # étape « trop tôt » réduite à un mois, même destination quelle que soit l'origine, effet sur h et c
MODELES <- list("Complet" = BASE, "Sans preferences" = c(BASE, u = 0, lt = 0), "Sans departs lies a l'enfant" = c(BASE, mp = 0, mb = 0),
                "Effet du logement seul" = c(BASE, mp = 0, mb = 0, u = 0, lt = 0), "Aucun projet a la formation du couple" = c(BASE, z = 0, szn = .1),
                "Couples pas encore prets" = c(qL = 0, ec = 1), "Destination selon l'origine" = c(a = 1, lt0 = 0, ec = 1), "Effet sur le seul projet" = c(a = 1, lt0 = 0, qL = 0, ec = 0))
cas <- function(an = ANS, ch = "20-39 ans", pan = "Toutes les transitions", ...) list(O = moments(an, ch), P = if (!is.null(pan)) panel_obs(pan), ...)
CAS <- list("Reference" = cas(), "Recensement 2014" = cas("2014"), "Recensement 2019" = cas("2019"), "Recensement 2023" = cas("2023"), "Femmes de 25 a 34 ans" = cas(ch = "25-34 ans"),
            "Une transition par couple" = cas(pan = "Une transition par couple"), "Tolerances doublees" = cas(tol = 2), "Tolerances divisees par deux" = cas(tol = .5), "Sorties plus frequentes" = cas(out_min = .007), "Conception de 3 a 40 % par mois" = cas(c_bornes = c(.03, .40)),
            "Sans le panel" = cas(pan = NULL), "Sans le profil par anciennete" = cas(sans_profil = TRUE))

# ── §4 Ajustement ───────────────────────────────────────────────────────────
#  Moindres carrés non linéaires (Levenberg-Marquardt) sur l'échelle logistique des bornes
lm_ <- function(res, x, maxit = 80) {
  r <- res(x); f <- sum(r^2); lam <- 1e-2; calme <- 0
  for (it in seq_len(maxit)) {
    J <- vapply(seq_along(x), function(j) {v <- x; v[j] <- v[j] + 1e-5; (res(v) - r) / 1e-5}, r); A <- crossprod(J); g <- drop(crossprod(J, r)); f0 <- f
    repeat {
      s <- tryCatch(-solve(A + diag(lam * diag(A) + 1e-9, length(x)), g), error = function(e) NULL)
      if (!is.null(s)) {v <- pmin(pmax(x + pmin(pmax(s, -2), 2), -12), 12); rv <- res(v); if (all(is.finite(rv)) && sum(rv^2) < f) {x <- v; r <- rv; f <- sum(rv^2); lam <- max(lam / 5, 1e-9); break}}
      lam <- lam * 4; if (lam > 1e9) return(list(par = x, f = f))
    }
    calme <- if (f0 - f < 1e-4 * f0) calme + 1 else 0; if (calme >= 3) break
  }
  list(par = x, f = f)
}
ajuster <- function(g) {                    # g : cas, modele, E, essai ou depart (paramètres de départ)
  E <- g$E; C <- CAS[[g$cas]]; O <- C$O; P <- C$P; fx <- MODELES[[g$modele]]; lib <- setdiff(NOMS, c(names(fx), if (is.null(P)) "f"))
  BO <- BORNES; if (!is.null(C$out_min)) BO["out", 1] <- C$out_min; if (!is.null(C$c_bornes)) BO["c", ] <- C$c_bornes; b <- BO[lib, 1]; H <- BO[lib, 2]
  vers <- function(t) {p <- setNames(rep(0, length(NOMS)), NOMS); p["f"] <- 1; p[names(fx)] <- unlist(fx); p[lib] <- b + (H - b) * plogis(t)
    #  Sans départs liés à l'enfant, la destination n'en dépend pas non plus
    if (all(c("mp", "mb") %in% names(fx))) p["q"] <- 1 - p[["sSS"]]; p}
  nr <- length(O$part) + length(O$rel) + 1; if (isTRUE(C$sans_profil)) nr <- 3; if (!is.null(P)) nr <- nr + 36
  res <- function(t) {p <- vers(t); r <- try({s <- simuler(p, E); c(ecarts(s, O, C), if (!is.null(P)) ecarts_panel(p, E, s, P))}, silent = TRUE); if (inherits(r, "try-error") || any(!is.finite(r))) rep(1e3, nr) else unname(r)}
  if (is.null(g$depart)) {set.seed(sum(utf8ToInt(paste(g$cas, g$modele))) + round(1000 * E) + 7919 * g$essai)
    X <- lapply(1:30, function(j) rnorm(length(lib), 0, 1.3)); x <- X[[which.min(sapply(X, function(x) sum(res(x)^2)))]]
  } else x <- qlogis(pmin(pmax((g$depart[lib] - b) / (H - b), .01), .99))
  o <- lm_(res, x); p <- vers(o$par); s <- simuler(p, E); rp <- sum(ecarts(s, O, C)^2)
  data.frame(cas = g$cas, modele = g$modele, E = E, critere = o$f, rp = rp, panel = o$f - rp, t(p), row.names = NULL)
}
#  Ce que donnent les paramètres retenus, et ce que deviendrait l'écart si l'on retirait un seul des mécanismes
bilan <- function(l) {
  p <- unlist(l[NOMS]); E <- l$E; s <- simuler(p, E); s0 <- simuler(p, 0); pd <- p; pd[c("mp", "mb")] <- 0; pd["q"] <- 1 - p[["sSS"]]; sd <- simuler(pd, E); s1 <- simuler(p, E, 1)
  tr <- transitions(p, E, s, f = 1); trf <- transitions(p, E, s)      # tous les couples ; couples retrouvés par le panel
  futur <- function(H) {v <- colSums(tr[[H]]$sans[4:6, ]); 100 * (v[["S"]] / v[["L"]] - 1)}; g <- c("Sr", "Sm", "Si"); lg <- c("Lr", "Lm", "Li")
  #  Part des couples sans place qui déménagent dans l'année, selon qu'ils ont ou non un projet (étape 3) au départ
  dem <- function(e) {r <- regles(p, 0, K + 1); G <- transS(p, E, p[["a"]], 1, K + 1); G[K + 1, K + 1] <- 1; v <- numeric(K + 1); v[e] <- 1; for (k in 1:12) v <- (1 - r$dS) * drop(G %*% v); 100 * (1 - sum(v))}
  data.frame(ecart_tous = ecart_tous(s), ecart_5ans = ecart_5ans(s), tous_sans_logement = ecart_tous(s0), sans_logement = ecart_5ans(s0), sans_departs = ecart_5ans(sd), sans_preferences = ecart_5ans(s1),
             #  taux annuel de première naissance ; premières naissances par couple formé (les arrivées de couples sont fixes)
             hausse_naissances = 100 * (s0$taux / s$taux - 1), hausse_par_couple = 100 * (sum(s0$B) / sum(s$B) - 1), futur_1an = futur("12"), futur_4ans = futur("48"), part_apres = 100 * (1 - tr[["12"]]$ne["N=", "S"]),
             demenage_projet = dem(3), demenage_sans_projet = dem(2),
             taux = s$taux, t(setNames(s$part, paste0("part_", CASES))), t(setNames(s$rel, paste0("rel_", CASES))),
             naiss_1an_S = 100 * sum(trf[["12"]]$sans[4:6, "S"]), naiss_1an_L = 100 * sum(trf[["12"]]$sans[4:6, "L"]), naiss_4ans_S = 100 * sum(trf[["48"]]$sans[4:6, "S"]), naiss_4ans_L = 100 * sum(trf[["48"]]$sans[4:6, "L"]),
             dem_1an_S = 100 * (1 - sum(trf[["12"]]$sans[c("0=", "B="), "S"])), dem_1an_L = 100 * (1 - sum(trf[["12"]]$sans[c("0=", "B="), "L"])),
             dem_apres_S = 100 * (1 - trf[["12"]]$ne["N=", "S"]), dem_apres_L = 100 * (1 - trf[["12"]]$ne["N=", "L"]),
             jamais_sans_place = 100 * s$w[2] * sum(s$z[[2]]$S) / sum(s$N[g]), jamais_avec_place = 100 * s$w[2] * sum(s$z[[2]]$L) / sum(s$N[lg]))
}
ref <- if (MODE == "variantes") read_csv("Output/biais_selection_simulation_reference.csv", show_col_types = FALSE)
EG <- (0:7) / 10
GR <- if (MODE == "reference") bind_rows(expand_grid(cas = "Reference", modele = "Complet", E = EG, essai = 1:4), expand_grid(cas = "Reference", modele = names(MODELES)[2:5], E = EG[1:7], essai = 1:2)) else
  bind_rows(expand_grid(cas = names(CAS)[-1], modele = "Complet", E = EG, essai = 1), expand_grid(cas = "Reference", modele = names(MODELES)[6:8], E = EG, essai = 1),
            expand_grid(cas = "Tolerances divisees par deux", modele = "Couples pas encore prets", E = EG, essai = 1))
lancer <- function(G) bind_rows(clusterApplyLB(cl, G, ajuster))
cl <- makeCluster(16); clusterExport(cl, setdiff(ls(), "cl")); t0 <- Sys.time()
G1 <- transpose(as.list(GR))
if (MODE == "variantes") G1 <- c(G1, pmap(distinct(GR, cas, modele, E), function(cas, modele, E) {p <- unlist(ref[ref$modele == "Complet" & near(ref$E, E), NOMS])
  if (modele == "Couples pas encore prets") p[c("a", "lt0")] <- c(.1, .5); if (modele == "Destination selon l'origine") p["qL"] <- .95; list(cas = cas, modele = modele, E = E, depart = p)}))
r <- lancer(G1)
#  Passes suivantes : chaque valeur de E repart des meilleurs paramètres trouvés aux valeurs voisines
meilleur <- function(r) r %>% group_by(cas, modele, E) %>% slice_min(critere, n = 1, with_ties = FALSE) %>% ungroup()
for (passe in 1:2) {
  m <- meilleur(r); G2 <- list()
  for (i in seq_len(nrow(m))) for (v in which(m$cas == m$cas[i] & m$modele == m$modele[i] & m$E != m$E[i] & abs(m$E - m$E[i]) < .11))
    G2 <- c(G2, list(list(cas = m$cas[i], modele = m$modele[i], E = m$E[i], depart = unlist(m[v, NOMS]))))
  r <- bind_rows(r, lancer(G2))
}
m2 <- meilleur(r); cat("Gain de la dernière passe, au plus :", round(max(m$critere - m2$critere), 2), "\n"); m <- m2
b <- bind_rows(clusterApplyLB(cl, transpose(as.list(m)), bilan)); stopCluster(cl)
cat("Durée :", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "s ;", nrow(r), "ajustements\n")
#  Plus petite et plus grande valeurs de E dont le critère dépasse le minimum de moins de 3,84 (interpolation linéaire ; NA : non bornée sur la grille)
borne <- function(E, d) {i <- max(which(d <= 3.84)); if (i == length(E)) return(NA_real_); E[i] + (E[i + 1] - E[i]) * (3.84 - d[i]) / (d[i + 1] - d[i])}
borne_basse <- function(E, d) {i <- min(which(d <= 3.84)); if (i == 1) return(0); E[i] - (E[i] - E[i - 1]) * (3.84 - d[i]) / (d[i - 1] - d[i])}
m <- bind_cols(m, b) %>% arrange(cas, modele, E) %>% group_by(cas, modele) %>% mutate(ecart_critere = critere - min(critere), E_max = borne(E, ecart_critere), E_min = borne_basse(E, ecart_critere)) %>% ungroup()
cat("\nCritère selon E, et valeurs de E compatibles :\n")
print(as.data.frame(m %>% transmute(cas, modele, E, v = round(critere, 1), E_min = round(E_min, 2), E_max = round(E_max, 2)) %>% pivot_wider(names_from = E, values_from = v)), row.names = FALSE)
cat("\nÉcart qui resterait sans l'un des mécanismes, hausse des premières naissances si le logement n'avait pas d'effet :\n")
print(as.data.frame(m %>% filter(ecart_critere <= 12) %>% select(cas, modele, E, ecart_critere, rp, panel, ecart_tous:hausse_naissances) %>% mutate(across(where(is.double) & !E, ~ round(.x, 1)))), row.names = FALSE)
cat("\nNaissances à venir (sans place contre avec place), déménagements (sans place) dans l'année qui suit la naissance, dans l'année avec ou sans projet, couples qui n'auront jamais de projet :\n")
print(as.data.frame(m %>% filter(ecart_critere <= 12) %>% select(cas, modele, E, futur_1an:jamais_avec_place) %>% mutate(across(where(is.double) & !E, ~ round(.x, 1)))), row.names = FALSE)
if (MODE == "reference") {cat("\nParamètres :\n"); print(as.data.frame(m %>% filter(modele == "Complet") %>% select(E, all_of(NOMS[1:16])) %>% mutate(across(all_of(NOMS[1:16]), ~ round(.x, 3)))), row.names = FALSE)}
#  L'écart des installés ne majore pas l'effet du logement : couples répartis au
#  hasard entre les logements, aucun départ lié à l'enfant, aucun projet à la
#  formation, autres paramètres du modèle complet à E = 0,5
if (MODE == "reference") {
  p <- unlist(m[m$modele == "Complet" & near(m$E, .5), NOMS]); S <- sum(CAS$Reference$O$part[c("Sr", "Sm", "Si")]) / 100
  p[c("mp", "mb", "mS", "lt", "z")] <- 0; p[c("sLS", "sSS", "s_new")] <- S; p["q"] <- 1 - S
  h <- expand_grid(modele = "Repartition au hasard", E = c(0, .3, .5), u = c(0, .05, .10)) %>% mutate(cas = "Reference", s = map2(E, u, function(E, u) simuler(replace(p, "u", u), E)), ecart_tous = map_dbl(s, ecart_tous), ecart_5ans = map_dbl(s, ecart_5ans)) %>% select(-s)
  stopifnot(max(abs(h$ecart_5ans[h$E == 0])) < 1e-6)
  cat("\nÉcart selon l'effet et la part de couples sans désir d'enfant, couples répartis au hasard :\n"); print(as.data.frame(h %>% mutate(across(starts_with("ecart"), ~ round(.x, 1)))), row.names = FALSE)
  m <- bind_rows(m, h)
}
write_csv(m, paste0("Output/biais_selection_simulation_", MODE, ".csv")); cat("\nÉcrit : Output/biais_selection_simulation_", MODE, ".csv\n", sep = "")
if (MODE == "reference") {
  p <- unlist(m[m$modele == "Complet" & near(m$E, .3), NOMS]); p[c("a", "lt0")] <- c(.1, .5); x <- simuler(p, .3); y <- controle(p, .3)
  cat("\nContrôle, couples suivis un par un (E = 0,3 ; étape « trop tôt » de dix mois) : calcul puis tirage\n")
  print(round(rbind(part = x$part, part_t = y$part, rel = x$rel, rel_t = y$rel), 2)); cat("taux :", round(x$taux, 2), round(y$taux, 2), "\n")
  stopifnot(max(abs(x$part - y$part)) < .3, max(abs(log(x$rel / y$rel))) < .05)
}
