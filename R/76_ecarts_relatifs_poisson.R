# ============================================================================
#  SRCV — 76. Recensement : écarts relatifs de natalité, à caractéristiques
#             données (modèle de Poisson)
# ----------------------------------------------------------------------------
#  Le script 53 estime des écarts en points. Les rapporter au taux de naissance
#  OBSERVÉ du groupe de référence (script 75) compare des couples d'âges très
#  différents : chez les couples sans enfant installés depuis 5 ans ou plus, la
#  femme a 38 à 40 ans en moyenne quand le couple a la place d'un enfant, 34 ans
#  quand il ne l'a pas. Le taux de référence y est bas parce que les couples y
#  sont plus âgés, ce qui gonfle l'écart relatif des couples installés.
#
#  On estime donc directement l'écart relatif par un modèle de Poisson
#  (pseudo-maximum de vraisemblance), E[B | X] = exp(X'b), avec les contrôles
#  et effets fixes du script 53 : 100 x (exp(b) − 1) est l'écart de probabilité
#  de naissance, en %, entre couples de mêmes caractéristiques. Les écarts en
#  points restent ceux du script 53.
#   1. Par millésime, rang et ancienneté : place ; surface en tranches.
#      Contrôle : taux du groupe de référence repondéré sur l'âge des couples
#      comparés (ecart_a_age_egal_pct), sans autre contrôle.
#   2. Premier enfant, par âge de la femme (tableau du script 55).
#   3. Couples sans enfant, femme de 20 à 39 ans : moments et écarts qui servent
#      à la simulation sans effet du logement (script 77).
#   4. Que mesure « moins de 2 ans » ? L'ancienneté (ANEMR) est une différence
#      d'années civiles et la collecte a lieu en janvier-février : croisement
#      avec le logement un an auparavant (IRAN).
#  Champ, filtres et contrôles : scripts 53 et 55 (France métropolitaine).
#  Six tâches (millésime x rang), trois à la fois : compter 1,5 Go de mémoire
#  par tâche. Durée : environ 4 min.
#  Sortie : Output/ecarts_relatifs_poisson.csv
# ============================================================================

source("R/00_utils.R")
source("R/00_config.R")
suppressPackageStartupMessages({library(fixest); library(parallel)})

ANS <- c("2014", "2019", "2023")
COLONNES <- c("hh", "annee", "poids", "naiss01", "nb_enf_avant", "age_femme", "diplome4", "tact", "tact_conj", "cs",
              "stocd", "iran", "anemr", "commune", "pop_commune", "dept", "inper", "place", "surf", "pieces", "metrodom")

charger <- function(an, rg) {
  readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", an, ".rds")))[COLONNES] %>%
    filter(metrodom == "M", !is.na(pieces), surf %in% as.character(1:7), !is.na(diplome4),
           (nb_enf_avant == 0) == (rg == "1er enfant")) %>%
    transmute(cantville = sub(" .*", "", hh), annee, poids, naiss01, age_femme, dept, anemr, iran, diplome4, tact,
              place = factor(as.integer(place), 1:3, c("Place", "Pas de place", "Piece manquante")),
              surf_cl = relevel(factor(surf), ref = "5"),
              statut = case_when(stocd == "10" ~ "P", stocd == "22" ~ "H", stocd %in% c("21", "23") ~ "L", TRUE ~ "G"),
              cs6 = if_else(cs %in% as.character(1:6), cs, "Sans"), demenage = iran != "1",
              com_cl = case_when(commune == "75056" ~ "Paris", dept %in% c("92", "93", "94") ~ "PC",
                                 is.na(pop_commune) ~ "ND", pop_commune < 20000 ~ "1", pop_commune < 100000 ~ "2", TRUE ~ "3"),
              enfants = factor(pmin(nb_enf_avant, 3)), taille_avant = pmin(inper - naiss01, 10),
              tact_conj = coalesce(tact_conj, "Inconnu")) %>%
    mutate(across(where(is.character) & !anemr & !iran & !annee, as.factor))
}
SOUS <- list("Tous les couples" = function(x) x,
             "Installes 2 ans et plus" = function(x) filter(x, anemr != "00"),
             "Installes 5 ans et plus" = function(x) filter(x, !anemr %in% c("00", "01")),
             "Arrives depuis moins de 2 ans" = function(x) filter(x, anemr == "00"))
pond <- function(x, w) 100 * sum(x * w) / sum(w)
#  Contrôles en indicatrices, comme au script 53 : absorber les onze variables en effets fixes converge très mal au rang 2.
CTRL    <- "diplome4 + tact + tact_conj + cs6 + statut + demenage + com_cl"
CTRL_R2 <- paste(CTRL, "+ enfants + taille_avant")
FE      <- "age_femme + dept"
relatif <- function(m, motif) {
  ct <- coeftable(m); ct <- ct[grepl(motif, rownames(ct)), , drop = FALSE]
  tibble(terme = rownames(ct), ecart_pct = 100 * (exp(ct[, 1]) - 1), ic_bas = 100 * (exp(ct[, 1] - 1.96 * ct[, 2]) - 1),
         ic_haut = 100 * (exp(ct[, 1] + 1.96 * ct[, 2]) - 1), p = ct[, 4], n = nobs(m))
}
poisson <- function(x, rhs, ctrl, fe = FE) fepois(as.formula(paste("naiss01 ~", rhs, "+", ctrl, "|", fe)), data = x, weights = ~poids, cluster = ~cantville,
                                        lean = TRUE, mem.clean = TRUE)

# ── §1 Par millésime, rang et ancienneté ────────────────────────────────────
a_age_egal <- function(x, g, ref) {
  t <- x[ref, ] %>% group_by(age_femme) %>% summarise(r = sum(naiss01 * poids) / sum(poids), .groups = "drop")
  s <- x[g, ] %>% group_by(age_femme) %>% summarise(w = sum(poids), .groups = "drop") %>% inner_join(t, by = "age_femme")
  tibble(taux_ref_pct = pond(x$naiss01[ref], x$poids[ref]), taux_groupe_pct = pond(x$naiss01[g], x$poids[g]),
         taux_ref_a_age_egal_pct = 100 * sum(s$w * s$r) / sum(s$w),
         age_ref = sum(x$age_femme[ref] * x$poids[ref]) / sum(x$poids[ref]),
         age_groupe = sum(x$age_femme[g] * x$poids[g]) / sum(x$poids[g])) %>%
    mutate(ecart_a_age_egal_pct = 100 * (taux_groupe_pct / taux_ref_a_age_egal_pct - 1))
}
une_tache <- function(tache) {
  an <- tache[["an"]]; rg <- tache[["rg"]]
  setFixest_notes(FALSE); setFixest_nthreads(5)
  d <- charger(an, rg); gc()
  ctrl <- if (rg == "1er enfant") CTRL else CTRL_R2
  coupe <- imap_dfr(SOUS, function(f, sc) {
    x <- f(d); cat(format(Sys.time(), "%H:%M:%S"), an, rg, sc, nrow(x), "\n")
    bind_rows(
      relatif(poisson(x, "place", ctrl), "^place") %>% mutate(modele = "Place", terme = sub("^place", "", terme)) %>%
        bind_cols(map_dfr(sub("^place", "", .$terme), ~ a_age_egal(x, x$place == .x, x$place == "Place"))),
      relatif(poisson(x, "surf_cl", ctrl), "^surf_cl") %>% mutate(modele = "Surface", terme = sub("^surf_cl", "", terme)) %>%
        bind_cols(map_dfr(sub("^surf_cl", "", .$terme), ~ a_age_egal(x, x$surf_cl == .x, x$surf_cl == "5")))) %>%
      mutate(bloc = "Coupe et anciennete", annee = an, rang = rg, sous_champ = sc, .before = 1)
  })
  if (rg != "1er enfant") return(list(res = coupe, y = NULL))
  y20 <- filter(d, age_femme >= 20, age_femme <= 39)
  ecarts20 <- imap_dfr(SOUS, ~ relatif(poisson(.x(y20), "place", CTRL), "^place") %>%
    mutate(bloc = "Femmes de 20 a 39 ans", annee = an, rang = rg, sous_champ = .y, modele = "Place",
           terme = sub("^place", "", terme), .before = 1))
  z <- filter(y20, place != "Piece manquante"); sp <- z$place == "Pas de place"
  mom <- tribble(~terme, ~ecart_pct,
    "Taux de premiere naissance", pond(z$naiss01, z$poids), "Part sans place", pond(sp, z$poids),
    "Part moins de 2 ans", pond(z$anemr == "00", z$poids), "Part 5 ans et plus", pond(!z$anemr %in% c("00", "01"), z$poids),
    "Part moins de 2 ans, sans place", pond(z$anemr[sp] == "00", z$poids[sp])) %>%
    mutate(bloc = "Moments 20-39 ans", annee = an, rang = rg, .before = 1)
  anc <- d %>% group_by(anemr = pmin(anemr, "02")) %>%
    summarise(ecart_pct = pond(iran != "1", poids), n = n(), .groups = "drop") %>%
    transmute(bloc = "Autre logement un an avant, selon ANEMR", annee = an, rang = rg, terme = anemr, ecart_pct, n)
  list(res = bind_rows(coupe, ecarts20, mom, anc), y = select(d, -surf_cl, -enfants, -taille_avant, -iran))
}
taches <- c(map(ANS, ~ c(an = .x, rg = "Rang 2 et plus")), map(ANS, ~ c(an = .x, rg = "1er enfant")))
cl <- makeCluster(3, outfile = "")
invisible(clusterEvalQ(cl, {source("R/00_utils.R"); source("R/00_config.R"); suppressPackageStartupMessages(library(fixest)); NULL}))
clusterExport(cl, c("COLONNES", "charger", "SOUS", "pond", "CTRL", "CTRL_R2", "FE", "relatif", "poisson", "a_age_egal", "une_tache"))
r <- clusterApplyLB(cl, taches, function(x) {z <- une_tache(x); gc(); z})
stopCluster(cl)
res <- map_dfr(r, "res")
sans_enf <- map_dfr(r, "y"); rm(r); invisible(gc())

cat("\n§1 Écart relatif de natalité (%, Poisson), et à âge égal entre parenthèses :\n")
print(as.data.frame(res %>% filter(bloc == "Coupe et anciennete", terme %in% c("Pas de place", "3")) %>%
  transmute(rang, sous_champ, mesure = if_else(modele == "Place", "Pas de place", "40-59 m2"), annee,
            lib = sprintf("%.0f [%.0f ; %.0f] (%.0f)", ecart_pct, ic_bas, ic_haut, ecart_a_age_egal_pct)) %>%
  pivot_wider(names_from = annee, values_from = lib)), row.names = FALSE)
print(as.data.frame(res %>% filter(modele == "Place", terme == "Pas de place", rang == "1er enfant", !is.na(age_ref)) %>%
  transmute(sous_champ, annee, taux_ref = round(taux_ref_pct, 1), a_age_egal = round(taux_ref_a_age_egal_pct, 1),
            taux_groupe = round(taux_groupe_pct, 1), age_ref = round(age_ref, 1), age_groupe = round(age_groupe, 1))), row.names = FALSE)

# ── §2 Premier enfant, par âge de la femme (trois millésimes réunis) ────────
setFixest_notes(FALSE); setFixest_nthreads(6)
sans_enf <- sans_enf %>% mutate(age5 = cut(age_femme, c(14, 24, 29, 34, 39, 49), labels = c("15-24", "25-29", "30-34", "35-39", "40-49")),
                                sans_place = as.integer(place != "Place"))
par_age <- imap_dfr(list("Tous les couples sans enfant" = function(x) x,
                         "Installes depuis 2 ans ou plus" = function(x) filter(x, anemr != "00")), function(f, sc)
  relatif(poisson(f(sans_enf), "i(age5, sans_place)", CTRL, "age_femme^annee + dept^annee"), "^age5::") %>%
    mutate(bloc = "Par age", annee = "2014-2023", rang = "1er enfant", sous_champ = sc, modele = "Place",
           terme = sub("^age5::(.*):sans_place$", "\\1", terme), .before = 1))
cat("\n§2 Absence de place, écart relatif par âge (%) :\n")
print(as.data.frame(par_age %>% transmute(sous_champ, age = terme, lib = sprintf("%.0f [%.0f ; %.0f]", ecart_pct, ic_bas, ic_haut)) %>%
  pivot_wider(names_from = sous_champ, values_from = lib)), row.names = FALSE)

cat("\n§3 Femmes de 20 à 39 ans : écarts relatifs et moments (%) :\n")
print(as.data.frame(res %>% filter(bloc == "Femmes de 20 a 39 ans", terme == "Pas de place") %>%
  transmute(sous_champ, annee, e = round(ecart_pct, 1)) %>% pivot_wider(names_from = annee, values_from = e)), row.names = FALSE)
print(as.data.frame(res %>% filter(bloc == "Moments 20-39 ans") %>% transmute(terme, annee, v = round(ecart_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = v)), row.names = FALSE)
cat("\n§4 Part des couples sans enfant qui vivaient dans un autre logement un an avant, selon l'ancienneté (00 : moins de 2 ans ; 01 : 2 à 4 ans ; 02 : 5 ans ou plus) :\n")
print(as.data.frame(res %>% filter(startsWith(bloc, "Autre logement")) %>% transmute(anemr = terme, annee, v = round(ecart_pct, 1)) %>%
  pivot_wider(names_from = annee, values_from = v)), row.names = FALSE)

write_csv(bind_rows(res, par_age), "Output/ecarts_relatifs_poisson.csv")
cat("\nÉcrit : Output/ecarts_relatifs_poisson.csv\n")
