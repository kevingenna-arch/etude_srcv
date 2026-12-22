# ============================================================================
#  SRCV — 77. Un monde où le logement n'a aucun effet : que donnent les tests
#             d'ancienneté et de naissances à venir ?
# ----------------------------------------------------------------------------
#  Le document lit l'écart qui subsiste chez les couples installés de longue
#  date comme de la contrainte ou des préférences durables. Cette lecture oublie
#  les départs : les couples qui projettent un enfant quittent les logements sans
#  place, et ceux qui y restent sont ceux qui n'ont pas de projet. On simule donc
#  des couples sans enfant IDENTIQUES, dont la conception ne dépend JAMAIS du
#  logement, et on leur applique les tests du recensement et de SRCV.
#
#  Chaîne de Markov mensuelle, dont l'état stationnaire est résolu exactement (pas de tirage de couples).
#  État : logement (sans place S / avec place L) x étape (1 sans projet ;
#  2 projet ; 3-11 grossesse ; 12-23 enfant de 0 à 11 mois) x ancienneté en mois.
#    h     arrivée d'un projet d'enfant          c     conception une fois le projet formé
#    m0    déménagement ordinaire                mp    déménagement en plus, projet ou grossesse, sans place
#    mb    idem après la naissance               q     part des déménagements avec projet ou enfant vers L
#    s_mv  part des autres déménagements vers S  s_new part des nouveaux couples logés en S
#    out   sortie (séparation, vieillissement), remplacée par un nouveau couple
#  h et c sont les mêmes en S et en L : l'effet du logement est nul par construction.
#
#  Calage : tirages uniformes des paramètres, on retient ceux qui reproduisent les
#  moments du recensement chez les couples sans enfant de 20 à 39 ans (script 76,
#  moyenne des trois millésimes) : taux de première naissance, part sans place,
#  part « moins de 2 ans » et « 5 ans ou plus », écarts relatifs d'ensemble et chez
#  les arrivés récents. Les écarts chez les couples installés et les naissances à
#  venir ne sont PAS visés.
#  Ancienneté : ANEMR est une différence d'années civiles, collecte en janvier-
#  février ; « moins de 2 ans » = 13 mois au plus, « 5 ans ou plus » = plus de 49 mois.
#  Durée : environ 1 min. Sortie : Output/simulation_sans_contrainte.csv
# ============================================================================

source("R/00_utils.R")
source("R/00_config.R")
suppressPackageStartupMessages(library(parallel))

N_TIRAGES <- 200000L; GRAINE <- 2026L; HORIZON <- 36L
K <- 23L                                    # étapes

regles <- function(p) {
  G <- matrix(0, K, K)                       # projet, conception, grossesse, âge de l'enfant ; sorties
  o <- 1 - p[["out"]]
  G[1, 1] <- (1 - p[["h"]]) * o; G[2, 1] <- p[["h"]] * o; G[2, 2] <- (1 - p[["c"]]) * o; G[3, 2] <- p[["c"]] * o
  for (k in 4:K) G[k, k - 1] <- 1
  list(G = G, dS = p[["m0"]] + c(0, rep(p[["mp"]], 10), rep(p[["mb"]], 12)), dL = rep(p[["m0"]], K),
       vS = c(p[["s_mv"]], rep(1 - p[["q"]], K - 1)))
}
#  Masses à l'ancienneté 0 (s0, l0) : arrivées par déménagement et nouveaux couples ; à l'ancienneté j,
#  A^j s0, où A = (1 - départs) x G ; au total (I - A)^-1 s0. D'où un système linéaire de 46 équations.
simuler <- function(p) {
  r <- regles(p); I <- diag(K); G <- r$G
  AS <- (1 - r$dS) * G; AL <- (1 - r$dL) * G
  TS <- solve(I - AS); TL <- solve(I - AL)
  MS <- r$dS * (G %*% TS); ML <- r$dL * (G %*% TL)
  B <- rbind(cbind(r$vS * MS, r$vS * ML), cbind((1 - r$vS) * MS, (1 - r$vS) * ML))
  b <- numeric(2 * K); b[1] <- p[["s_new"]]; b[K + 1] <- 1 - p[["s_new"]]
  x <- solve(diag(2 * K) - B, b)
  s <- x[1:K]; l <- x[(K + 1):(2 * K)]; S <- drop(TS %*% s); L <- drop(TL %*% l)
  total <- sum(S) + sum(L); s <- s / total; l <- l / total; S <- S / total; L <- L / total
  Sr <- Lr <- numeric(K)                     # ancienneté de 0 à 12 mois : « moins de 2 ans »
  for (j in 0:48) {                          # après 49 mois : « 5 ans ou plus »
    if (j <= 12) {Sr <- Sr + s; Lr <- Lr + l}
    if (j == 0) {S5 <- S; L5 <- L}
    S5 <- S5 - s; L5 <- L5 - l
    s <- drop(AS %*% s); l <- drop(AL %*% l)
  }
  # probabilité d'une naissance dans les HORIZON mois, selon l'étape de départ (sans enfant)
  fut <- numeric(11); fut[3:11] <- 1; u <- numeric(12); u[12] <- 1
  for (t in seq_len(HORIZON)) u <- c((1 - p[["h"]]) * u[1] + p[["h"]] * u[2], (1 - p[["c"]]) * u[2] + p[["c"]] * u[3], u[4:12], 1)
  fut <- u[1:11]
  ec  <- function(a, z) 100 * ((sum(a[12:K]) / sum(a)) / (sum(z[12:K]) / sum(z)) - 1)
  av  <- function(a) sum(a[1:11] * fut) / sum(a[1:11])
  c(taux = 100 * (sum(S[12:K]) + sum(L[12:K])), part_S = 100 * sum(S), part_rec = 100 * (sum(Sr) + sum(Lr)),
    part_inst5 = 100 * (sum(S5) + sum(L5)), part_rec_S = 100 * sum(Sr) / sum(S),
    ecart_tous = ec(S, L), ecart_moins2 = ec(Sr, Lr), ecart_2plus = ec(S - Sr, L - Lr), ecart_5plus = ec(S5, L5),
    ecart_futur = 100 * (av(S) / av(L) - 1), ecart_futur_inst2 = 100 * (av(S - Sr) / av(L - Lr) - 1))
}

# ── Contrôles du calcul ─────────────────────────────────────────────────────
#  1. Sans déménagement lié au projet ni à l'enfant (mp = mb = 0, q = 1 − s_mv), aucun écart ne doit apparaître.
p0 <- c(h = .03, c = .06, m0 = .02, mp = 0, mb = 0, q = .65, s_mv = .35, s_new = .35, out = .005)
z0 <- simuler(p0)
stopifnot(max(abs(z0[c("ecart_tous", "ecart_moins2", "ecart_2plus", "ecart_5plus", "ecart_futur")])) < 1e-6)
#  2. La solution du système est bien l'état stationnaire : on itère la chaîne mois par mois pendant 50 ans.
iterer <- function(p, mois = 600L) {
  r <- regles(p); S <- L <- matrix(0, K, 61); L[1, 1] <- 1
  for (t in seq_len(mois)) {
    S <- r$G %*% S; L <- r$G %*% L
    arr <- rowSums(r$dS * S) + rowSums(r$dL * L); S <- (1 - r$dS) * S; L <- (1 - r$dL) * L
    n <- 1 - sum(S) - sum(L) - sum(arr)
    S <- cbind(r$vS * arr, S[, 1:59], S[, 60] + S[, 61]); L <- cbind((1 - r$vS) * arr, L[, 1:59], L[, 60] + L[, 61])
    S[1, 1] <- S[1, 1] + n * p[["s_new"]]; L[1, 1] <- L[1, 1] + n * (1 - p[["s_new"]])
  }
  e <- function(j) 100 * (sum(S[12:K, j]) / sum(S[, j]) / (sum(L[12:K, j]) / sum(L[, j])) - 1)
  c(part_S = 100 * sum(S), part_rec = 100 * (sum(S[, 1:13]) + sum(L[, 1:13])), part_inst5 = 100 * (sum(S[, 50:61]) + sum(L[, 50:61])),
    ecart_tous = e(1:61), ecart_moins2 = e(1:13), ecart_5plus = e(50:61))
}
p1 <- replace(p0, c("mp", "mb", "q"), c(.04, .02, .85))
z1 <- iterer(p1)
stopifnot(max(abs(simuler(p1)[names(z1)] - z1)) < 1e-3)

# ── Tirages et calage ───────────────────────────────────────────────────────
set.seed(GRAINE)
u <- function(a, b) runif(N_TIRAGES, a, b)
PAR <- tibble(h = u(.014, .040), c = u(.03, .20), m0 = u(.002, .016), mp = u(0, .15), mb = u(0, .08),
              q = u(.60, 1), s_mv = u(.10, .60), s_new = u(.15, .60), out = u(.002, .012))
cl <- makeCluster(max(2L, min(8L, detectCores() - 4L)))
M <- as.matrix(PAR)
clusterExport(cl, c("simuler", "regles", "M", "K", "HORIZON"))
SIM <- as_tibble(t(parSapply(cl, seq_len(N_TIRAGES), function(i) simuler(M[i, ]))))
stopCluster(cl)

rel <- read.csv("Output/ecarts_relatifs_poisson.csv", encoding = "UTF-8")
moy <- function(x) x %>% pull(ecart_pct) %>% mean()
mom <- function(t) moy(rel %>% filter(bloc == "Moments 20-39 ans", terme == t))
obs <- function(sc) moy(rel %>% filter(bloc == "Femmes de 20 a 39 ans", terme == "Pas de place", sous_champ == sc))
CIBLES <- tribble(~moment, ~cible, ~tolerance,
  "taux", mom("Taux de premiere naissance"), 2, "part_S", mom("Part sans place"), 4,
  "part_rec", mom("Part moins de 2 ans"), 4, "part_inst5", mom("Part 5 ans et plus"), 4,
  "part_rec_S", mom("Part moins de 2 ans, sans place"), 5, "ecart_tous", obs("Tous les couples"), 5,
  "ecart_moins2", obs("Arrives depuis moins de 2 ans"), 8)
garde <- reduce(pmap(CIBLES, function(moment, cible, tolerance) abs(SIM[[moment]] - cible) <= tolerance), `&`)
cat("Tirages retenus :", sum(garde), "sur", N_TIRAGES, "\n")
stopifnot(sum(garde) >= 50)

hz <- read.csv("Output/norme_peuplement_2014.csv", encoding = "UTF-8") %>%
  filter(bloc == "Test prospectif", echantillon == "1er enfant", startsWith(naissance, "Suivantes"), startsWith(contraste, "Pas de place"))
stopifnot(nrow(hz) == 1)
bilan <- map_dfr(names(SIM), ~ tibble(grandeur = .x, mediane = median(SIM[[.x]][garde]), q05 = quantile(SIM[[.x]][garde], .05),
                                      q95 = quantile(SIM[[.x]][garde], .95), min = min(SIM[[.x]][garde]), max = max(SIM[[.x]][garde]))) %>%
  left_join(bind_rows(CIBLES %>% transmute(grandeur = moment, observe = cible, role = "vise"),
                      tibble(grandeur = c("ecart_2plus", "ecart_5plus", "ecart_futur"),
                             observe = c(obs("Installes 2 ans et plus"), obs("Installes 5 ans et plus"),
                                         hz$effet_pct_du_taux), role = "non vise")), by = "grandeur") %>%
  mutate(n_retenus = sum(garde), n_tirages = N_TIRAGES)
print(as.data.frame(bilan %>% mutate(across(where(is.double), ~ round(.x, 1)))), row.names = FALSE)
cat("\nParamètres retenus (médiane, 5 %, 95 %) :\n")
print(as.data.frame(map_dfr(names(PAR), ~ tibble(parametre = .x, mediane = median(PAR[[.x]][garde]),
  q05 = quantile(PAR[[.x]][garde], .05), q95 = quantile(PAR[[.x]][garde], .95))) %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)
write_csv(bilan, "Output/simulation_sans_contrainte.csv")
cat("\nÉcrit : Output/simulation_sans_contrainte.csv\n")
