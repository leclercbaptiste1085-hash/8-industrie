# La France et l'industrie : de la révolution médiévale à l'âge de la connaissance
# Sources : Eurostat (nama_10_a10, nama_10_a10_e, rd_e_gerdtot), IFR World Robotics 2025
# Lancer depuis le dossier du projet : Rscript analyse.R

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(scales)
})

brut <- "donnees/brut/"
dir.create("sorties", showWarnings = FALSE)
res <- file("sorties/resultats.txt", "w", encoding = "UTF-8")
note <- function(...) { cat(sprintf(...), "\n", file = res); cat(sprintf(...), "\n") }

# Style commun aux projets mer et terre : fond blanc, bleu et vert, Calibri
encre <- "#1B2A3A"; vert <- "#2E8B57"; bleu <- "#1F5A8C"; gris <- "#9AA9B8"
theme_set(theme_minimal(base_size = 12, base_family = "Calibri") +
  theme(plot.background  = element_rect(fill = "white", colour = NA),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.title    = element_text(face = "bold", colour = encre, size = 16, margin = margin(b = 4)),
        plot.subtitle = element_text(colour = "#4A5568", margin = margin(b = 12)),
        plot.caption  = element_text(colour = "#6B7280", size = 8, hjust = 0, margin = margin(t = 10)),
        axis.text     = element_text(colour = "#4A5568"),
        panel.grid.major.y = element_line(colour = "#E3E8EE"),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "none", plot.margin = margin(16, 24, 12, 16)))
enregistrer <- function(g, f, l = 8, h = 5) ggsave(file.path("sorties", f), g, width = l, height = h, dpi = 300)

noms <- c(FR = "France", DE = "Allemagne", IT = "Italie", ES = "Espagne",
          EU27_2020 = "UE à 27", SE = "Suède", FI = "Finlande")
couleurs <- c(France = vert, Allemagne = bleu, Italie = gris, Espagne = gris,
              `UE à 27` = "#4A5568", Suède = gris, Finlande = gris)

lire_eurostat <- function(f, cle) {
  read.csv(paste0(brut, f)) |>
    filter(!is.na(OBS_VALUE)) |>
    transmute(pays = unname(noms[geo]), cle = .data[[cle]], annee = TIME_PERIOD, valeur = OBS_VALUE)
}

# Part de l'industrie manufacturière (branche C) dans le total
part_c <- function(f) {
  lire_eurostat(f, "nace_r2") |>
    pivot_wider(names_from = cle, values_from = valeur) |>
    filter(!is.na(C), !is.na(TOTAL)) |>
    mutate(part = 100 * C / TOTAL)
}

courbes <- function(d, y, titre, sous_titre, source, refs = NULL) {
  der <- max(d$annee)
  g <- ggplot(d, aes(annee, .data[[y]], colour = pays, group = pays))
  if (!is.null(refs)) g <- g + refs
  g + geom_line(aes(linewidth = pays == "France")) +
    geom_text(data = d |> group_by(pays) |> slice_max(annee) |> ungroup() |>
                mutate(yl = .data[[y]] + ifelse(pays == "Espagne", 0.04 * diff(range(d[[y]])), 0)),
              aes(y = yl, label = pays), hjust = -0.1,
              family = "Calibri", size = 3.8) +
    scale_colour_manual(values = couleurs) +
    scale_linewidth_manual(values = c(`TRUE` = 1.6, `FALSE` = 0.7)) +
    scale_x_continuous(expand = expansion(mult = c(0.01, 0.16))) +
    labs(title = titre, subtitle = sous_titre, x = NULL, y = NULL, caption = source)
}

# ---------------------------------------------------------------------------
# 1. Part de l'industrie manufacturière dans la valeur ajoutée
# ---------------------------------------------------------------------------
va <- part_c("va_branches.csv")
for (p in c("France", "Allemagne", "Italie", "Espagne", "UE à 27")) {
  x <- filter(va, pays == p)
  note("VA manufacturière %s : %.1f %% (1995) -> %.1f %% (2008) -> %.1f %% (%d)", p,
       x$part[x$annee == 1995], x$part[x$annee == 2008], x$part[x$annee == max(x$annee)], max(x$annee))
}
enregistrer(courbes(va, "part",
  "La France a perdu un tiers de son poids industriel",
  "Part de l'industrie manufacturière dans la valeur ajoutée, en %",
  "Source : Eurostat, nama_10_a10 (prix courants).") +
  scale_y_continuous(labels = label_number(suffix = " %", decimal.mark = ","), limits = c(8, 24)),
  "1_part_industrie_va.png")

# ---------------------------------------------------------------------------
# 2. Part dans l'emploi
# ---------------------------------------------------------------------------
emp <- part_c("emploi_branches.csv")
for (p in c("France", "Allemagne", "UE à 27")) {
  x <- filter(emp, pays == p)
  note("Emploi manufacturier %s : %.1f %% (1995) -> %.1f %% (%d) ; %.0f milliers -> %.0f milliers", p,
       x$part[x$annee == 1995], x$part[x$annee == max(x$annee)], max(x$annee),
       x$C[x$annee == 1995], x$C[x$annee == max(x$annee)])
}
enregistrer(courbes(emp, "part",
  "Moins d'un emploi sur dix est encore dans l'usine",
  "Part de l'industrie manufacturière dans l'emploi total, en %",
  "Source : Eurostat, nama_10_a10_e (personnes employées).") +
  scale_y_continuous(labels = label_number(suffix = " %", decimal.mark = ","), limits = c(8, 22)),
  "2_part_industrie_emploi.png")

# ---------------------------------------------------------------------------
# 3. L'âge de la connaissance promis : la R&D face à l'objectif de 3 % (Barcelone 2002)
# ---------------------------------------------------------------------------
rd <- lire_eurostat("dird_totale.csv", "sectperf") |> filter(annee >= 2000)
rde <- lire_eurostat("dird_entreprises.csv", "sectperf")
for (p in c("France", "Allemagne", "UE à 27", "Suède")) {
  x <- filter(rd, pays == p)
  note("DIRD totale %s : %.2f %% du PIB (%d) -> %.2f %% (%d)", p,
       x$valeur[x$annee == min(x$annee)], min(x$annee), x$valeur[x$annee == max(x$annee)], max(x$annee))
}
for (p in c("France", "Allemagne")) {
  x <- filter(rde, pays == p)
  note("DIRD des entreprises %s : %.2f %% (1995) -> %.2f %% (%d)", p,
       x$valeur[x$annee == 1995], x$valeur[x$annee == max(x$annee)], max(x$annee))
}
cible <- list(geom_hline(yintercept = 3, linetype = "dashed", colour = encre),
              annotate("text", x = 2000, y = 3.12, label = "Objectif européen : 3 % du PIB (Lisbonne 2000, Barcelone 2002)",
                       hjust = 0, family = "Calibri", size = 3.5, colour = encre))
enregistrer(courbes(filter(rd, pays %in% c("France", "Allemagne", "Italie", "Espagne", "UE à 27", "Suède")), "valeur",
  "L'économie de la connaissance promise en 2000 n'a pas eu lieu en France",
  "Dépense intérieure de recherche et développement, en % du PIB",
  "Source : Eurostat, rd_e_gerdtot (tous secteurs).", refs = cible) +
  scale_y_continuous(labels = label_number(suffix = " %", accuracy = 0.5, decimal.mark = ","), limits = c(0.5, 3.8)),
  "3_rd_objectif_lisbonne.png")

# ---------------------------------------------------------------------------
# 4. Robots installés en 2024 pour 10 000 emplois manufacturiers
#    Installations : IFR World Robotics 2025 (résumé). La France n'y est pas chiffrée :
#    on sait seulement que l'Espagne (5 086) l'a dépassée, donc France < 5 086 (borne haute).
# ---------------------------------------------------------------------------
robots <- tibble(pays = c("Allemagne", "Italie", "Espagne", "France"),
                 installes = c(26982, 8783, 5086, 5086), borne = c(FALSE, FALSE, FALSE, TRUE))
emp24 <- emp |> filter(annee == 2024) |> select(pays, C)
robots <- robots |> left_join(emp24, by = "pays") |>
  mutate(taux = installes / (C * 1000) * 10000,
         etiq = ifelse(borne, sub(".", ",", sprintf("moins de %.1f", taux), fixed = TRUE), sub(".", ",", sprintf("%.1f", taux), fixed = TRUE)),
         pays = reorder(pays, taux))
for (i in seq_len(nrow(robots)))
  note("Robots installés 2024 %s : %s pour 10 000 emplois manufacturiers (%.0f milliers d'emplois)",
       as.character(robots$pays[i]), robots$etiq[i], robots$C[i])
g4 <- ggplot(robots, aes(taux, pays, fill = pays == "France")) +
  geom_col(width = 0.6, aes(alpha = borne)) +
  geom_text(aes(label = etiq), hjust = -0.1, family = "Calibri", size = 4, colour = encre) +
  scale_fill_manual(values = c(`TRUE` = vert, `FALSE` = bleu)) +
  scale_alpha_manual(values = c(`TRUE` = 0.55, `FALSE` = 1)) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = "L'usine française s'équipe moins que ses voisines",
       subtitle = "Robots industriels installés en 2024 pour 10 000 emplois manufacturiers",
       x = NULL, y = NULL,
       caption = paste0("Sources : IFR, World Robotics 2025 (installations) ; Eurostat (emploi 2024).\n",
                        "La France n'est pas chiffrée par l'IFR : l'Espagne (5 086 robots) l'a dépassée, la barre est une borne haute.")) +
  theme(panel.grid.major.y = element_blank())
enregistrer(g4, "4_robots_installes.png", h = 4)

# ---------------------------------------------------------------------------
# 5. Le plafonnement : croissance annuelle de la productivité globale des facteurs (PGF)
#    Base Bergeaud, Cette et Lecat (Banque de France), v2.7, PGF par heure travaillée.
#    CSV extrait de la feuille « TFP » du fichier Excel (sans retouche des valeurs).
# ---------------------------------------------------------------------------
ptf <- read.csv(paste0(brut, "bcl_ptf.csv"), check.names = FALSE)
zones <- c(USA = "États-Unis", ZE = "Zone euro", GBR = "Royaume-Uni", JPN = "Japon", FRA = "France")
bornes <- c(1890, 1913, 1950, 1973, 1995, 2005, 2019, 2024)
croissance <- function(c, a, z) {
  v <- ptf[[c]]; va <- v[ptf$annee == a]; vz <- v[ptf$annee == z]
  if (length(va) == 0 || length(vz) == 0 || is.na(va) || is.na(vz)) NA else 100 * ((vz / va)^(1 / (z - a)) - 1)
}
rythme <- expand.grid(i = seq_len(length(bornes) - 1), code = names(zones), stringsAsFactors = FALSE) |>
  mutate(debut = bornes[i], fin = bornes[i + 1],
         periode = factor(paste0(debut, "-", fin), levels = paste0(head(bornes, -1), "-", bornes[-1])),
         zone = factor(zones[code], levels = zones),
         taux = mapply(croissance, code, debut, fin))
for (z in zones) {
  x <- filter(rythme, zone == z)
  note("PGF %s : %s", z, paste(sprintf("%s %+.2f %%", x$periode, x$taux), collapse = " | "))
}
g5 <- ggplot(filter(rythme, !is.na(taux)), aes(periode, taux, fill = zone)) +
  annotate("rect", xmin = 2.5, xmax = 3.5, ymin = -Inf, ymax = Inf, fill = "#E3E8EE", alpha = 0.6) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_hline(yintercept = 0, colour = encre, linewidth = 0.3) +
  scale_fill_manual(values = c(`États-Unis` = encre, `Zone euro` = bleu, `Royaume-Uni` = gris,
                               Japon = "#C9D3DD", France = vert)) +
  scale_y_continuous(labels = label_number(suffix = " %", decimal.mark = ",")) +
  labs(title = "Depuis 1973, aucun pays avancé n'a retrouvé le rythme d'après-guerre",
       subtitle = "Croissance annuelle moyenne de la productivité globale des facteurs, par période",
       x = NULL, y = NULL, fill = NULL,
       caption = "Source : Bergeaud, Cette et Lecat, Long-Term Productivity Database v2.7 (Banque de France), PGF par heure travaillée.") +
  theme(legend.position = "top", legend.justification = "left", legend.text = element_text(colour = "#4A5568"))
enregistrer(g5, "5_plafonnement_ptf.png", l = 9, h = 5.2)

close(res)
