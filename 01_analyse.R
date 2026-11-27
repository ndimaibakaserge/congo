# ============================================================
# Analyse de donnees - Sante publique Cameroun
# Workflow: Import > Exploration > Nettoyage > Transformation >
#           Analyse metier > Statistiques > Visualisation
# Lancer depuis la racine du projet : Rscript 01_analyse.R
# ============================================================
source("cleaning.R")
suppressPackageStartupMessages(library(scales))
dir.create("outputs", showWarnings = FALSE)

# 1-2. Import & exploration
brut <- charger_brut(); glimpse(brut)
cat("\nValeurs manquantes (brut):\n"); print(colSums(is.na(brut)))

# 3-4. Nettoyage & transformation
res <- nettoyer(brut, log = TRUE); sante <- res$data
cat("\n--- Rapport de nettoyage ---\n"); str(res$rapport)
write_csv(sante, "data/sante_clean.csv")
saveRDS(res$rapport, "data/rapport_nettoyage.rds")

# 5. Analyse metier
q <- list()
q$top_diag    <- sante |> filter(!is.na(diagnostic)) |> count(diagnostic, sort = TRUE) |> mutate(pct = n/sum(n))
q$region      <- sante |> group_by(region) |> summarise(consultations = n(), cout_moyen = mean(cout, na.rm=TRUE),
                   taux_rupture = mean(rupture), pct_assures = mean(assurance=="Assuré", na.rm=TRUE)) |> arrange(desc(consultations))
q$diag_cout   <- sante |> group_by(diagnostic) |> summarise(cout_moyen = mean(cout,na.rm=TRUE), cout_median = median(cout,na.rm=TRUE), n=n()) |> arrange(desc(cout_moyen))
q$rupture_reg <- sante |> group_by(region) |> summarise(taux_rupture = mean(rupture)) |> arrange(desc(taux_rupture))
q$assurance   <- sante |> filter(!is.na(assurance)) |> group_by(assurance) |> summarise(n=n(), cout_moyen=mean(cout,na.rm=TRUE), cout_median=median(cout,na.rm=TRUE))
q$mensuel     <- sante |> count(mois)
q$type_cons   <- sante |> count(type_consultation, sort = TRUE)
q$etab        <- sante |> group_by(type_etablissement) |> summarise(n=n(), cout_moyen=mean(cout,na.rm=TRUE), taux_rupture=mean(rupture))
cat("\n--- Analyses metier ---\n"); print(q)

# 7. Statistiques descriptives
cat("\n--- Stats descriptives ---\n")
stats <- tibble(variable = c("age","cout"),
  n = c(sum(!is.na(sante$age)), sum(!is.na(sante$cout))),
  moyenne = c(mean(sante$age,na.rm=T), mean(sante$cout,na.rm=T)),
  mediane = c(median(sante$age,na.rm=T), median(sante$cout,na.rm=T)),
  ecart_type = c(sd(sante$age,na.rm=T), sd(sante$cout,na.rm=T)),
  variance = c(var(sante$age,na.rm=T), var(sante$cout,na.rm=T)),
  min = c(min(sante$age,na.rm=T), min(sante$cout,na.rm=T)),
  q1 = c(quantile(sante$age,.25,na.rm=T), quantile(sante$cout,.25,na.rm=T)),
  q3 = c(quantile(sante$age,.75,na.rm=T), quantile(sante$cout,.75,na.rm=T)),
  max = c(max(sante$age,na.rm=T), max(sante$cout,na.rm=T)))
print(as.data.frame(stats)); write_csv(stats, "outputs/stats_descriptives.csv")

cat("\nChi2 rupture ~ assurance:\n");  print(chisq.test(table(sante$rupture, sante$assurance)))
cat("\nChi2 diagnostic ~ region:\n");  print(chisq.test(table(sante$diagnostic, sante$region)))
cat("\nKruskal cout ~ diagnostic:\n"); print(kruskal.test(cout ~ diagnostic, data = sante))
cat("\nWilcoxon cout ~ assurance:\n"); print(wilcox.test(cout ~ assurance, data = sante))
cat("\nSpearman age-cout:\n");         print(cor.test(sante$age, sante$cout, method="spearman", exact=FALSE))

# 6. Visualisations (theme sante)
bleu <- "#0B5C8E"; vert <- "#1B998B"; rouge <- "#D1495B"
th <- theme_minimal(base_size = 12) + theme(plot.title = element_text(face="bold", colour="#0B3C5D"), panel.grid.minor = element_blank())
sv <- function(p, f) ggsave(file.path("outputs", f), p, width = 9, height = 5, dpi = 150, bg = "white")
sv(ggplot(q$top_diag, aes(reorder(diagnostic, n), n)) + geom_col(fill = bleu) + coord_flip() +
   labs(title="Consultations par diagnostic", x=NULL, y="Consultations") + th, "01_diagnostics.png")
sv(ggplot(q$mensuel, aes(mois, n)) + geom_line(colour = bleu, linewidth = 1.1) + geom_point(colour = bleu) +
   labs(title="Évolution mensuelle des consultations", x=NULL, y="Consultations") + th, "02_evolution.png")
sv(ggplot(q$rupture_reg, aes(reorder(region, taux_rupture), taux_rupture)) + geom_col(fill = rouge) + coord_flip() +
   scale_y_continuous(labels = percent) + labs(title="Taux de rupture de médicaments par région", x=NULL, y=NULL) + th, "03_ruptures.png")
sv(ggplot(sante, aes(age)) + geom_histogram(binwidth = 5, fill = vert, colour="white", na.rm=TRUE) +
   labs(title="Distribution de l'âge des patients", x="Âge", y="Effectif") + th, "04_age.png")
sv(ggplot(filter(sante, !is.na(diagnostic)), aes(reorder(diagnostic, cout, median, na.rm=TRUE), cout)) +
   geom_boxplot(fill = "#BFE3F2", colour = bleu, na.rm = TRUE) + coord_flip() +
   labs(title="Coût de traitement par diagnostic", x=NULL, y="Coût (USD)") + th, "05_cout_diag.png")
cat("\nGraphiques enregistres dans outputs/\n")
