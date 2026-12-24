# ============================================================================
#  SRCV et recensement — 80. Biais de sélection : ce que montrent les données
# ----------------------------------------------------------------------------
#  Les couples sans enfant qui n'ont pas la place d'en loger un ont moins de
#  premières naissances. Quelle part de cet écart peut venir de ce que les
#  couples désirent, et non du logement ? Ce script réunit les mesures ; le
#  script 81 les confronte à une simulation.
#   1. Recensement, trois millésimes. L'écart relatif (Poisson, script 76) est
#      réestimé en retirant un bloc de contrôles ou en ajoutant le statut
#      conjugal. Le rapport des deux estimations est le FACTEUR DE BIAIS de ce
#      bloc : ce que la répartition inégale de la caractéristique entre logements
#      ajoute à l'écart. Il se compare au facteur qu'il faudrait pour l'annuler.
#   2. Recensement, femmes de 20 à 39 ans (et de 25 à 34) : répartition des
#      couples et taux de naissance relatif, à caractéristiques données, selon la
#      place et l'ancienneté (six cases ; référence : place, 5 ans ou plus).
#   3. Panel SRCV : couples sans enfant (femme de 20 à 39 ans) à la première
#      vague, suivis un an (2022 à 2025) ou quatre ans (2014-2018). Naissance,
#      déménagement et logement d'arrivée, selon la place au départ. De même
#      pour les couples qui viennent d'avoir leur premier enfant : combien
#      déménagent ensuite ? C'est ce qui sépare un petit logement où l'on a peu
#      d'enfants d'un petit logement que l'on quitte sitôt l'enfant né.
#  « Sans place » : une ou deux pièces pour un couple sans enfant. Les couples à
#  qui une pièce manque déjà (moins de 1 % à 2 %) sont écartés des points 2 et 3.
#  Trois tâches en parallèle (une par millésime), 1,5 Go chacune. Durée : 1 à 2 min.
#  Sortie : Output/biais_selection_moments.csv
# ============================================================================

source("R/00_prepa_fecondite.R")
source("R/00_norme_peuplement.R")
suppressPackageStartupMessages({library(fixest); library(parallel)})
activer_cache_prepa()

# ── §1-2 Recensement ────────────────────────────────────────────────────────
charger <- function(an) {
  readRDS(file.path(DIR_RP, "_extrait", paste0("couples_RP", an, ".rds"))) %>%
    filter(metrodom == "M", !is.na(pieces), surf %in% as.character(1:7), !is.na(diplome4), nb_enf_avant == 0) %>%
    transmute(cantville = sub(" .*", "", hh), poids, naiss01, age_femme, dept, diplome4, tact, stat_conj,
              place = factor(as.integer(place), 1:3, c("Place", "Pas de place", "Piece manquante")),
              anc = case_when(anemr == "00" ~ "r", anemr == "01" ~ "m", TRUE ~ "i"), demenage = iran != "1",
              statut = case_when(stocd == "10" ~ "P", stocd == "22" ~ "H", stocd %in% c("21", "23") ~ "L", TRUE ~ "G"),
              cs6 = if_else(cs %in% as.character(1:6), cs, "Sans"),
              com_cl = case_when(commune == "75056" ~ "Paris", dept %in% c("92", "93", "94") ~ "PC",
                                 is.na(pop_commune) ~ "ND", pop_commune < 20000 ~ "1", pop_commune < 100000 ~ "2", TRUE ~ "3"),
              tact_conj = coalesce(tact_conj, "Inconnu"))
}
BLOCS <- list("Diplome" = "diplome4", "Activite et profession" = c("tact", "tact_conj", "cs6"), "Statut d'occupation" = "statut",
              "Taille de la commune" = "com_cl", "Demenagement dans l'annee" = "demenage")
poisson <- function(x, var, ctrl, fe = "age_femme + dept")
  fepois(as.formula(paste("naiss01 ~", paste(c(var, ctrl), collapse = " + "), "|", fe)), data = x, weights = ~poids,
         cluster = ~cantville, lean = TRUE, mem.clean = TRUE)
ligne <- function(m, terme) {ct <- coeftable(m)[terme, ]; tibble(rr = exp(ct[1]), rr_bas = exp(ct[1] - 1.96 * ct[2]), rr_haut = exp(ct[1] + 1.96 * ct[2]))}
cases <- function(d, champ) {
  z <- filter(d, place != "Piece manquante") %>%
    mutate(case = factor(paste0(if_else(place == "Place", "L", "S"), anc), levels = c("Li", "Lm", "Lr", "Si", "Sm", "Sr")))
  m <- poisson(z, "case", c("diplome4", "tact", "tact_conj", "cs6", "statut", "com_cl"))
  z %>% group_by(case) %>% summarise(n = n(), part_pct = 100 * sum(poids) / sum(z$poids), taux_pct = 100 * weighted.mean(naiss01, poids), .groups = "drop") %>%
    mutate(rr = c(1, exp(coef(m)[paste0("case", levels(z$case)[-1])])), se_log = c(NA, se(m)[paste0("case", levels(z$case)[-1])]),
           rr_bas = rr * exp(-1.96 * se_log), rr_haut = rr * exp(1.96 * se_log), taux_ensemble_pct = 100 * weighted.mean(z$naiss01, z$poids),
           bloc = "Cases", champ = champ, terme = as.character(case)) %>% select(-case)
}
une_annee <- function(an) {
  setFixest_nthreads(5); setFixest_notes(FALSE)
  d <- charger(an); tous <- unlist(BLOCS, use.names = FALSE)
  facteurs <- imap_dfr(list("Tous les couples" = d, "Installes 5 ans et plus" = filter(d, anc == "i")), function(x, champ) {
    f <- function(ctrl) ligne(poisson(x, "place", ctrl), "placePas de place")
    bind_rows(f(tous) %>% mutate(terme = "Modele complet"), f(character(0)) %>% mutate(terme = "Age et departement seuls"),
              f(c(tous, "stat_conj")) %>% mutate(terme = "Avec le statut conjugal"),
              imap_dfr(BLOCS, ~ f(setdiff(tous, .x)) %>% mutate(terme = paste("Sans :", .y)))) %>% mutate(bloc = "Facteurs", champ = champ)
  })
  conj <- d %>% filter(place != "Piece manquante", age_femme >= 20, age_femme <= 39) %>% group_by(place, terme = stat_conj) %>%
    summarise(n = n(), p = sum(poids), taux_pct = 100 * weighted.mean(naiss01, poids), .groups = "drop_last") %>%
    mutate(part_pct = 100 * p / sum(p), bloc = "Statut conjugal", champ = as.character(place)) %>% ungroup() %>% select(-p, -place)
  bind_rows(facteurs, cases(filter(d, age_femme >= 20, age_femme <= 39), "20-39 ans"),
            cases(filter(d, age_femme >= 25, age_femme <= 34), "25-34 ans"), conj) %>% mutate(annee = an, .before = 1)
}
ANS <- c("2014", "2019", "2023")
cl <- makeCluster(3)
invisible(clusterEvalQ(cl, {source("R/00_utils.R"); source("R/00_config.R"); suppressPackageStartupMessages(library(fixest)); NULL}))
clusterExport(cl, c("charger", "BLOCS", "poisson", "ligne", "cases", "une_annee"))
rp <- bind_rows(clusterApplyLB(cl, ANS, une_annee)); stopCluster(cl)

# Contrôle : le modèle complet est celui du script 76
ref <- read_csv("Output/ecarts_relatifs_poisson.csv", show_col_types = FALSE) %>%
  filter(bloc == "Coupe et anciennete", rang == "1er enfant", terme == "Pas de place", sous_champ %in% c("Tous les couples", "Installes 5 ans et plus")) %>%
  transmute(annee = as.character(annee), champ = sous_champ, r76 = 1 + ecart_pct / 100)
ctl <- rp %>% filter(terme == "Modele complet") %>% inner_join(ref, by = c("annee", "champ")); stopifnot(nrow(ctl) == 6, max(abs(ctl$rr - ctl$r76)) < 1e-3)

fact <- rp %>% filter(bloc == "Facteurs") %>% group_by(annee, champ) %>%
  mutate(complet = rr[terme == "Modele complet"],
         #  > 1 : la caractéristique creuse l'écart quand on l'omet ; < 1 : elle le masque
         facteur = if_else(terme == "Avec le statut conjugal", rr / complet, complet / rr), requis = 1 / complet) %>% ungroup()
cat("\n§1 Facteur de biais des caractéristiques observées, et facteur requis pour annuler l'écart :\n")
print(as.data.frame(fact %>% transmute(champ, terme, annee, v = sprintf("%.2f -> %.3f (requis %.2f)", rr, facteur, requis)) %>%
  pivot_wider(names_from = annee, values_from = v)), row.names = FALSE)
cat("\n§1 Statut conjugal (1 marié, 2 pacsé, 3 union libre ; 2014 : A marié, B autre) :\n")
print(as.data.frame(rp %>% filter(bloc == "Statut conjugal", terme %in% c("1", "2", "3", "A", "B")) %>%
  transmute(annee, champ, terme, part = round(part_pct, 1), taux = round(taux_pct, 1))), row.names = FALSE)
cat("\n§2 Répartition et taux de naissance relatif :\n")
print(as.data.frame(rp %>% filter(bloc == "Cases") %>% transmute(champ, terme, annee, v = sprintf("%.1f %% ; %.2f [%.2f ; %.2f]", part_pct, rr, rr_bas, rr_haut)) %>%
  pivot_wider(names_from = annee, values_from = v)), row.names = FALSE)

# ── §3 Panel SRCV ───────────────────────────────────────────────────────────
VG <- c("2014", "2018", "2022", "2023", "2024", "2025")
base <- bind_rows(millesimes_prepares(restreindre = TRUE)[VG]) %>% select(any_of(c(VARS_INTERET, "datent", "naissance"))) %>%
  mutate(an = as.integer(annee), id_n = normaliser_id(id)) %>%
  filter(!is.na(pieces), pieces >= 1, !is.na(datent), nb_enf_avant == 0, age_femme >= 20, age_femme <= 39) %>%
  mutate(etat = if_else(naissance == "Oui", "Nouveau-ne", "Sans enfant"))
enfants <- imap_dfr(VAGUES[VG], function(cfg, a) {
  i <- lire_srcv(cfg$ind)
  tibble(an = as.integer(a), id_n = cle_menage_ind(i), anais = as.integer(a) - ages_individus(i, a), lien = trimws(as.character(i$LIENPREF)))
}) %>% filter(lien %in% c("02", "2"))
menages <- imap_dfr(VAGUES[VG], function(cfg, a) {
  m <- lire_srcv(cfg$men)
  tibble(an = as.integer(a), id_n = normaliser_id(m[[cfg$vars[["id"]]]]), pieces1 = num(m[[cfg$vars[["pieces"]]]]), datent1 = num(m[[cfg$vars[["datent"]]]]))
})
suivre <- function(t0, t1) base %>% filter(an == t0) %>% select(id_n, etat, pieces, datent, age_femme) %>%
  inner_join(menages %>% filter(an == t1, !is.na(pieces1), !is.na(datent1)) %>% select(-an), by = "id_n") %>%
  mutate(naiss = id_n %in% enfants$id_n[enfants$an == t1 & enfants$anais >= t0], mois = 12L * (t1 - t0), t0 = t0,
         depart = if_else(pieces < 3, "S", "L"),
         issue = paste0(case_when(etat == "Nouveau-ne" ~ "N", naiss ~ "B", TRUE ~ "0"), case_when(datent1 <= datent ~ "=", pieces1 >= 3 ~ "L", TRUE ~ "S")))
suivis <- bind_rows(suivre(2022, 2023), suivre(2023, 2024), suivre(2024, 2025), suivre(2014, 2018))
panel <- bind_rows(suivis %>% mutate(champ = "Toutes les transitions"),
                   suivis %>% arrange(t0) %>% group_by(mois, etat, id_n) %>% slice(1) %>% ungroup() %>% mutate(champ = "Une transition par couple")) %>%
  count(champ, mois, etat, depart, issue) %>%
  complete(champ, mois, depart, nesting(etat, issue), fill = list(n = 0L))
cat("\n§3 Couples suivis : sans enfant au départ, puis naissance (B) ou non (0) ; premier enfant né dans l'année au départ (N) ; déménagement (= non ; L ou S : logement d'arrivée avec ou sans place), en % :\n")
for (e in c("Sans enfant", "Nouveau-ne")) print(as.data.frame(panel %>% filter(etat == e) %>% group_by(champ, mois, depart) %>%
  mutate(total = sum(n), v = round(100 * n / total, 1)) %>% ungroup() %>% select(-n) %>% pivot_wider(names_from = issue, values_from = v)), row.names = FALSE)
x <- panel %>% filter(champ == "Toutes les transitions", etat == "Nouveau-ne", mois == 12L, depart == "S")
cat("  Premier enfant né sans place : part ayant déménagé un an après,", paste(round(100 * binom.test(sum(x$n[x$issue != "N="]), sum(x$n))$conf.int), collapse = " à "), "% (IC exact)\n")
avenir <- map_dfr(c(12L, 48L), function(h) {
  z <- filter(suivis, mois == h, etat == "Sans enfant"); f <- naiss ~ I(depart == "S") + age_femme + I(age_femme^2); if (h == 12L) f <- update(f, . ~ . + factor(t0))
  ct <- coeftable(fepois(f, z, cluster = ~id_n, notes = FALSE))[2, ]
  tibble(bloc = "Naissances a venir", terme = "Ecart a age egal", mois = h, n = nrow(z), rr = exp(ct[1]), rr_bas = exp(ct[1] - 1.96 * ct[2]), rr_haut = exp(ct[1] + 1.96 * ct[2]))
})
cat("\n§3 Naissances à venir, sans place contre avec place, à âge égal :\n"); print(as.data.frame(avenir %>% mutate(across(where(is.double), ~ round(.x, 2)))), row.names = FALSE)

write_csv(bind_rows(rp %>% left_join(fact %>% select(annee, champ, terme, facteur, requis), by = c("annee", "champ", "terme")),
                    panel %>% mutate(bloc = "Panel", terme = issue) %>% select(-issue), avenir), "Output/biais_selection_moments.csv")
cat("\nÉcrit : Output/biais_selection_moments.csv\n")
