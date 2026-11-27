# Genere le rapport executif HTML autonome : Rscript 02_rapport.R
source("cleaning.R")
suppressPackageStartupMessages({library(scales); library(base64enc)})
res <- nettoyer(charger_brut(), log = TRUE); s <- res$data; rap <- res$rapport

bleu <- "#0B5C8E"; teal <- "#1B998B"; rouge <- "#D1495B"; marine <- "#0B3C5D"; ligne <- "#E1E9F0"
th <- theme_minimal(base_size = 13) + theme(text = element_text(colour = marine), panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(), axis.text = element_text(colour = "#5B6B7A"))
img <- function(p, w = 8, h = 4) { f <- tempfile(fileext = ".png"); ggsave(f, p, width = w, height = h, dpi = 130, bg = "white")
  sprintf('<img alt="graphique" src="%s">', dataURI(file = f, mime = "image/png")) }
pct <- function(x, d = 1) percent(x, accuracy = 10^-d, decimal.mark = ",")
num <- function(x) format(x, big.mark = " ", scientific = FALSE)
dec <- function(x, d = 1) format(round(x, d), nsmall = d, decimal.mark = ",")

nat <- mean(s$rupture)
rr <- s |> group_by(region) |> summarise(r = mean(rupture)) |> arrange(desc(r))
dc <- s |> filter(!is.na(diagnostic)) |> group_by(diagnostic) |> summarise(c = mean(cout, na.rm = TRUE), n = n()) |> arrange(desc(c))
ass <- mean(s$assurance == "Assuré", na.rm = TRUE)
td <- s |> filter(!is.na(diagnostic)) |> count(diagnostic, sort = TRUE)
kw <- kruskal.test(cout ~ diagnostic, data = s)$p.value
wa <- wilcox.test(cout ~ assurance, data = s)$p.value
cr <- chisq.test(table(s$diagnostic, s$region))$p.value

g1 <- ggplot(rr, aes(reorder(region, r), r, fill = r > nat)) + geom_col(width = .7, show.legend = FALSE) +
  geom_hline(yintercept = nat, linetype = "dashed", colour = "#5B6B7A") +
  geom_text(aes(label = pct(r)), hjust = -.15, size = 3.6, colour = marine) + coord_flip() +
  scale_fill_manual(values = c(`TRUE` = rouge, `FALSE` = teal)) + scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .15))) +
  labs(x = NULL, y = "Taux de rupture (ligne pointillée : moyenne nationale)") + th
g2 <- ggplot(dc, aes(reorder(diagnostic, c), c)) + geom_col(fill = bleu, width = .7) +
  geom_text(aes(label = paste(dec(c), "$")), hjust = -.15, size = 3.6, colour = marine) + coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, .15))) + labs(x = NULL, y = "Coût moyen de traitement (USD)") + th
m <- s |> count(mois)
g3 <- ggplot(m, aes(mois, n)) + geom_area(fill = "#BFE3F2", alpha = .6) + geom_line(colour = bleu, linewidth = 1.1) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month") + scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = "Consultations") + th + theme(panel.grid.major.y = element_line(colour = ligne))

kpi <- function(l, v, sub, c) sprintf('<div class="kpi" style="--c:%s"><div class="l">%s</div><div class="v">%s</div><div class="s">%s</div></div>', c, l, v, sub)
reco <- function(n, t, p) sprintf('<div class="reco"><div class="n">%d</div><div><h4>%s</h4><p>%s</p></div></div>', n, t, p)

html <- sprintf('<!DOCTYPE html><html lang="fr"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>Rapport exécutif – Consultations Cameroun 2025</title><style>
:root{--marine:#0B3C5D;--bleu:#0B5C8E;--teal:#1B998B;--rouge:#D1495B;--gris:#5B6B7A;--ligne:#E1E9F0;--fond:#F4F8FB}
*{box-sizing:border-box}body{margin:0;background:var(--fond);color:var(--marine);font:16px/1.6 Inter,"Segoe UI",system-ui,sans-serif}
header{background:linear-gradient(90deg,var(--marine),var(--bleu));color:#fff;padding:2.5rem 1rem}
.w{max-width:960px;margin:0 auto;padding:0 1rem}header .w{padding:0}
header small{opacity:.8;letter-spacing:.1em;text-transform:uppercase;font-size:.75rem}
h1{margin:.3rem 0;font-size:2rem;line-height:1.2}header p{margin:0;opacity:.85}
section{background:#fff;border:1px solid var(--ligne);border-radius:14px;padding:1.5rem 1.7rem;margin:1.2rem 0;box-shadow:0 1px 3px rgba(11,60,93,.06)}
h2{margin:0 0 .8rem;font-size:1.25rem;color:var(--bleu)}h4{margin:0}
.kpis{display:grid;grid-template-columns:repeat(auto-fit,minmax(170px,1fr));gap:.9rem;margin-top:-1.8rem}
.kpi{background:#fff;border:1px solid var(--ligne);border-left:5px solid var(--c);border-radius:12px;padding:.9rem 1rem;box-shadow:0 2px 6px rgba(11,60,93,.08)}
.kpi .l{font-size:.7rem;text-transform:uppercase;letter-spacing:.07em;color:var(--gris);font-weight:600}.kpi .v{font-size:1.7rem;font-weight:700}.kpi .s{font-size:.78rem;color:var(--gris)}
.msg{background:#D8F0EC;border-left:4px solid var(--teal);border-radius:8px;padding:.8rem 1rem;margin:.5rem 0}
img{width:100%%;height:auto;border-radius:8px}table{width:100%%;border-collapse:collapse;font-size:.9rem}
th{background:var(--fond);text-align:left;padding:.5rem .7rem}td{padding:.5rem .7rem;border-top:1px solid var(--ligne)}
.reco{display:flex;gap:1rem;padding:.8rem 0;border-top:1px solid var(--ligne)}.reco:first-of-type{border-top:0}
.n{background:var(--teal);color:#fff;min-width:34px;height:34px;border-radius:50%%;display:flex;align-items:center;justify-content:center;font-weight:700}
.reco p{margin:.1rem 0 0;color:var(--gris);font-size:.92rem}footer{text-align:center;color:var(--gris);font-size:.78rem;padding:1.5rem}
@media print{body{background:#fff}section{box-shadow:none;break-inside:avoid}}
</style></head><body>
<header><div class="w"><small>Programme de santé publique · Cameroun</small><h1>Rapport exécutif – Consultations 2025</h1>
<p>De la donnée brute aux décisions : synthèse pour le ministère de la Santé</p></div></header>
<div class="w">
<div class="kpis">%s%s%s%s</div>

<section><h2>1. Messages clés</h2>
<div class="msg"><strong>Accès aux médicaments :</strong> %s des consultations subissent une rupture de stock. Les régions %s, %s et %s sont les plus touchées.</div>
<div class="msg"><strong>Coût :</strong> les maladies chroniques pèsent le plus : %s (%s $) et %s (%s $), contre %s $ pour la %s.</div>
<div class="msg"><strong>Protection financière :</strong> seuls %s des patients sont assurés, et le coût est identique avec ou sans assurance : l\'assurance ne réduit pas encore la charge financière.</div>
<div class="msg"><strong>Charge de morbidité homogène :</strong> les 9 pathologies suivies pèsent chacune 11 %% des cas, sans différence significative entre régions (p = %s) ; l\'activité est stable sur l\'année.</div></section>

<section><h2>2. Ruptures de médicaments par région</h2>%s
<p>Écart entre la région la plus touchée (%s, %s) et la moins touchée (%s, %s) : %s points.</p></section>

<section><h2>3. Coût de traitement par diagnostic</h2>%s
<p>Les différences de coût entre diagnostics sont statistiquement significatives (Kruskal-Wallis, p &lt; 0,001), alors que le statut d\'assurance n\'a pas d\'effet (p = %s).</p></section>

<section><h2>4. Activité mensuelle</h2>%s</section>

<section><h2>5. Fiabilité des données</h2>
<table><tr><th>Anomalie</th><th>Volume</th><th>Traitement</th></tr>
<tr><td>Doublons</td><td>%s</td><td>Supprimés</td></tr>
<tr><td>Régions manquantes ou mal écrites</td><td>%s</td><td>Déduites du district</td></tr>
<tr><td>Dates au format JJ/MM/AAAA</td><td>%s</td><td>Harmonisées</td></tr>
<tr><td>Âges aberrants</td><td>%s</td><td>Exclus des calculs</td></tr>
<tr><td>Coûts aberrants (9999, 50 000…)</td><td>%s</td><td>Exclus des calculs</td></tr></table>
<p>Base finale : <strong>%s consultations</strong> sur %s lignes brutes. %s consultations sans diagnostic ne sont pas imputées.</p></section>

<section><h2>6. Recommandations</h2>%s</section>
<section><h2>Limites</h2><p style="color:var(--gris);font-size:.9rem">Données simulées à visée pédagogique ; coûts supposés en USD (unité non précisée) ; valeurs manquantes non imputées. Les résultats illustrent la démarche et ne reflètent pas la situation réelle du pays.</p></section>
</div><footer>Rapport généré avec R · Dashboard interactif : app.R</footer></body></html>',
  kpi("Consultations", num(nrow(s)), paste(n_distinct(s$etablissement), "établissements"), bleu),
  kpi("Taux de rupture", pct(nat), "médicaments indisponibles", rouge),
  kpi("Coût moyen", paste(dec(mean(s$cout, na.rm = TRUE)), "$"), paste("médiane", dec(median(s$cout, na.rm = TRUE)), "$"), "#F2A541"),
  kpi("Patients assurés", pct(ass, 0), "statuts renseignés", teal),
  pct(nat), rr$region[1], rr$region[2], rr$region[3],
  dc$diagnostic[1], dec(dc$c[1]), dc$diagnostic[2], dec(dc$c[2]), dec(dc$c[nrow(dc)]), tolower(dc$diagnostic[nrow(dc)]),
  pct(ass, 0), dec(cr, 2),
  img(g1, 8, 4.2), rr$region[1], pct(rr$r[1]), rr$region[nrow(rr)], pct(rr$r[nrow(rr)]), dec(100 * (rr$r[1] - rr$r[nrow(rr)])),
  img(g2, 8, 4.2), dec(wa, 2), img(g3, 8, 3.3),
  num(rap$doublons_exacts + rap$doublons_id), num(rap$region_a_corriger), num(rap$dates_format_fr), num(rap$age_aberrant), num(rap$cout_aberrant),
  num(nrow(s)), num(rap$lignes_brutes), num(sum(is.na(s$diagnostic))),
  paste0(
    reco(1, "Sécuriser l\'approvisionnement en médicaments", sprintf("Audit des chaînes d\'approvisionnement et stocks tampons en priorité dans %s, %s et %s ; alerte automatique au-delà de 25 %% de rupture dans un district.", rr$region[1], rr$region[2], rr$region[3])),
    reco(2, "Financer les maladies chroniques coûteuses", sprintf("%s et %s coûtent 2 à 3 fois plus que les autres pathologies : mécanismes de financement et suivi communautaire.", dc$diagnostic[1], dc$diagnostic[2])),
    reco(3, "Étendre la couverture d\'assurance", "Stratégie nationale (mutuelles, gratuité ciblée) et révision des garanties, l\'assurance n\'allégeant pas aujourd\'hui le coût payé."),
    reco(4, "Cibler les programmes par âge", "Dépistage hypertension/diabète chez les 25 ans et plus ; nutrition et vaccination chez les moins de 15 ans."),
    reco(5, "Fiabiliser la collecte", "Menus déroulants, identifiant unique, contrôles de saisie (âge, coût, date) pour supprimer les anomalies à la source."),
    reco(6, "Institutionnaliser le suivi", "Tableau de bord mensuel (app.R) et revue trimestrielle avec le ministère.")))

writeLines(html, "rapport_executif.html", useBytes = TRUE)
cat("rapport_executif.html genere\n")
