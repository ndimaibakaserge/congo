# ============================================================
# Dashboard Shiny - Surveillance des consultations (Cameroun)
# Lancer : shiny::runApp()  (depuis la racine du projet)
# ============================================================
library(shiny); library(bslib); library(tidyverse); library(lubridate)
library(reactable); library(scales)
source("cleaning.R")

# ---- Donnees (pipeline de nettoyage partage avec 01_analyse.R) ----
brut <- charger_brut()
res  <- nettoyer(brut, log = TRUE)
sante <- res$data; rap <- res$rapport
na_brut <- colSums(is.na(brut))

# ---- Charte graphique sante ----
C <- list(bleu = "#0B5C8E", marine = "#0B3C5D", teal = "#1B998B", menthe = "#D8F0EC",
          ciel = "#BFE3F2", rouge = "#D1495B", ambre = "#F2A541", gris = "#5B6B7A",
          fond = "#F4F8FB", ligne = "#E1E9F0")
pal_diag <- c("#0B5C8E","#1B998B","#3E7CB1","#81A4CD","#2EC4B6","#D1495B","#F2A541","#6C757D","#8E6BBF")

theme_sante <- function() {
  theme_minimal(base_size = 13) +
    theme(text = element_text(colour = C$marine),
          plot.title = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = C$ligne),
          axis.text = element_text(colour = C$gris),
          axis.title = element_text(colour = C$gris, size = 11),
          legend.position = "bottom", legend.title = element_blank(),
          plot.background = element_rect(fill = "transparent", colour = NA),
          panel.background = element_rect(fill = "transparent", colour = NA))
}
theme_h <- function() theme_sante() + theme(panel.grid.major.x = element_line(colour = C$ligne),
                                            panel.grid.major.y = element_blank())

theme_app <- bs_theme(
  version = 5, bg = "#FFFFFF", fg = C$marine, primary = C$bleu, secondary = C$teal,
  success = C$teal, danger = C$rouge, warning = C$ambre,
  base_font = font_collection(font_google("Inter", local = FALSE), "Segoe UI", "system-ui", "sans-serif"),
  heading_font = font_collection(font_google("Inter", local = FALSE), "Segoe UI", "system-ui", "sans-serif"),
  "border-radius" = "0.75rem", "card-border-color" = C$ligne, "card-cap-bg" = "#FFFFFF"
)

css <- sprintf("
body{background:%s}
.navbar{background:linear-gradient(90deg,%s,%s)!important;box-shadow:0 2px 10px rgba(11,60,93,.25)}
.navbar .navbar-brand,.navbar .nav-link{color:#fff!important}
.navbar .nav-link{opacity:.8;font-weight:500;padding:.9rem 1rem}
.navbar .nav-link.active{opacity:1;border-bottom:3px solid #fff}
.brand-wrap{display:flex;align-items:center;gap:.6rem;font-weight:700;letter-spacing:.2px}
.brand-cross{background:#fff;color:%s;width:30px;height:30px;border-radius:8px;display:inline-flex;align-items:center;justify-content:center;font-size:18px}
.brand-sub{font-weight:400;opacity:.8;font-size:.8rem;margin-left:.4rem}
.bslib-sidebar-layout>.sidebar{background:#fff;border-right:1px solid %s}
.sb-title{font-size:.72rem;text-transform:uppercase;letter-spacing:.08em;color:%s;font-weight:700;margin:.4rem 0 .2rem}
.card{border:1px solid %s;box-shadow:0 1px 3px rgba(11,60,93,.06)}
.card-header{font-weight:600;color:%s;border-bottom:1px solid %s;font-size:.95rem}
.kpi{background:#fff;border:1px solid %s;border-radius:.85rem;padding:1rem 1.15rem;border-left:5px solid var(--c);box-shadow:0 1px 3px rgba(11,60,93,.06);height:100%%}
.kpi .lbl{font-size:.72rem;text-transform:uppercase;letter-spacing:.07em;color:%s;font-weight:600}
.kpi .val{font-size:1.9rem;font-weight:700;color:%s;line-height:1.15}
.kpi .sub{font-size:.78rem;color:%s}
.kpi .ico{float:right;font-size:1.4rem;color:var(--c);opacity:.85}
.insight{background:%s;border-left:4px solid %s;border-radius:.6rem;padding:.8rem 1rem;color:%s;font-size:.92rem}
.reco{display:flex;gap:1rem;align-items:flex-start;padding:.9rem 0;border-bottom:1px solid %s}
.reco:last-child{border-bottom:0}
.reco .n{background:%s;color:#fff;border-radius:50%%;min-width:34px;height:34px;display:flex;align-items:center;justify-content:center;font-weight:700}
.reco h6{margin:0 0 .2rem;font-weight:700;color:%s}
.reco p{margin:0;color:%s;font-size:.9rem}
.badge-soft{background:%s;color:%s;border-radius:2rem;padding:.2rem .65rem;font-size:.75rem;font-weight:600}
.footer{color:%s;font-size:.75rem;text-align:center;padding:1rem}
.btn-reset{width:100%%}
.kpi-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(190px,1fr));gap:1rem}
", C$fond, C$marine, C$bleu, C$bleu, C$ligne, C$gris, C$ligne, C$marine, C$ligne, C$ligne,
  C$gris, C$marine, C$gris, C$menthe, C$teal, C$marine, C$ligne, C$teal, C$marine, C$gris,
  C$menthe, C$teal, C$gris)

kpi <- function(label, value, sub, icon, color)
  div(class = "kpi", style = paste0("--c:", color),
      span(class = "ico", icon(icon)), div(class = "lbl", label),
      div(class = "val", value), div(class = "sub", sub))

fmt_n <- function(x) format(x, big.mark = " ", scientific = FALSE)
lv_reg <- sort(unique(sante$region)); lv_diag <- levels(sante$diagnostic)
lv_type <- sort(unique(sante$type_consultation))

# ============================ UI ============================
ui <- page_navbar(
  title = div(class = "brand-wrap", span(class = "brand-cross", "+"),
              "SantéCam", span(class = "brand-sub", "Observatoire des consultations · Cameroun")),
  theme = theme_app, fillable = FALSE, window_title = "SantéCam – Dashboard",
  header = tags$head(tags$style(HTML(css))),
  sidebar = sidebar(
    width = 285, open = "desktop",
    div(class = "sb-title", icon("filter"), " Filtres"),
    dateRangeInput("f_date", "Période", start = min(sante$date_consultation), end = max(sante$date_consultation),
                   min = min(sante$date_consultation), max = max(sante$date_consultation), language = "fr", separator = " → "),
    selectizeInput("f_region", "Région", lv_reg, multiple = TRUE, options = list(placeholder = "Toutes les régions")),
    selectizeInput("f_diag", "Diagnostic", lv_diag, multiple = TRUE, options = list(placeholder = "Tous les diagnostics")),
    selectizeInput("f_type", "Type de consultation", lv_type, multiple = TRUE, options = list(placeholder = "Tous les types")),
    radioButtons("f_sexe", "Sexe", c("Tous" = "all", "Féminin" = "Féminin", "Masculin" = "Masculin"), inline = TRUE),
    radioButtons("f_ass", "Assurance", c("Tous" = "all", "Assuré" = "Assuré", "Non assuré" = "Non assuré"), inline = TRUE),
    actionButton("reset", "Réinitialiser les filtres", icon = icon("rotate-left"), class = "btn btn-outline-primary btn-sm btn-reset"),
    hr(), uiOutput("n_sel")
  ),

  # ------------------ Vue d'ensemble ------------------
  nav_panel("Vue d'ensemble", icon = icon("chart-line"),
    div(class = "kpi-grid", uiOutput("k1"), uiOutput("k2"), uiOutput("k3"), uiOutput("k4"), uiOutput("k5")),
    layout_columns(col_widths = c(8, 4), class = "mt-3",
      card(card_header("Évolution mensuelle des consultations"), plotOutput("p_mois", height = 300)),
      card(card_header("Répartition par type de consultation"), plotOutput("p_type", height = 300))),
    layout_columns(col_widths = c(7, 5),
      card(card_header("Pyramide des âges"), plotOutput("p_pyr", height = 320)),
      card(card_header("Lecture rapide"), uiOutput("insights")))
  ),

  # ------------------ Pathologies ------------------
  nav_panel("Pathologies", icon = icon("virus"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Consultations par diagnostic"), plotOutput("p_diag", height = 340)),
      card(card_header("Coût de traitement par diagnostic (USD)"), plotOutput("p_cout", height = 340))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Profil d'âge par diagnostic (% des cas du diagnostic)"), plotOutput("p_heat_age", height = 340)),
      card(card_header("Diagnostics par région (% des consultations de la région)"), plotOutput("p_heat_reg", height = 340)))
  ),

  # ------------------ Territoire ------------------
  nav_panel("Territoire", icon = icon("location-dot"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Consultations par région"), plotOutput("p_reg", height = 360)),
      card(card_header("Taux de rupture de médicaments par région"), plotOutput("p_rup_reg", height = 360))),
    card(card_header("Classement des districts"), reactableOutput("t_dist"))
  ),

  # ------------------ Accès & équité ------------------
  nav_panel("Accès & équité", icon = icon("scale-balanced"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Ruptures de médicaments par diagnostic"), plotOutput("p_rup_diag", height = 340)),
      card(card_header("Ruptures par type d'établissement"), plotOutput("p_rup_etab", height = 340))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Couverture d'assurance par région"), plotOutput("p_ass_reg", height = 340)),
      card(card_header("Coût selon le statut d'assurance (USD)"), plotOutput("p_ass_cout", height = 340)))
  ),

  # ------------------ Qualité des données ------------------
  nav_panel("Qualité des données", icon = icon("shield-halved"),
    div(class = "insight mb-3", icon("circle-info"),
        " Le jeu de données brut contenait volontairement des anomalies. Voici le traitement appliqué avant analyse."),
    layout_columns(col_widths = c(3, 3, 3, 3), fill = FALSE,
      kpi("Lignes brutes", fmt_n(rap$lignes_brutes), "avant nettoyage", "database", C$gris),
      kpi("Doublons supprimés", fmt_n(rap$doublons_exacts + rap$doublons_id), paste(rap$doublons_exacts, "exacts +", rap$doublons_id, "même identifiant"), "clone", C$rouge),
      kpi("Lignes fiables", fmt_n(rap$lignes_propres), "après nettoyage", "circle-check", C$teal),
      kpi("Dates harmonisées", fmt_n(rap$dates_format_fr), "format JJ/MM/AAAA → ISO", "calendar-check", C$bleu)),
    layout_columns(col_widths = c(6, 6), class = "mt-3",
      card(card_header("Anomalies traitées"), reactableOutput("t_clean")),
      card(card_header("Valeurs manquantes : avant / après"), plotOutput("p_na", height = 330)))
  ),

  # ------------------ Recommandations ------------------
  nav_panel("Recommandations", icon = icon("clipboard-check"),
    layout_columns(col_widths = c(7, 5),
      card(card_header("Recommandations opérationnelles"), uiOutput("recos")),
      card(card_header("Méthodologie"),
        tags$ul(class = "small", style = "color:#5B6B7A",
          tags$li("Import → exploration → nettoyage → transformation → analyse → visualisation → dashboard."),
          tags$li("Région déduite du district (référentiel) ; variantes orthographiques fusionnées (SW, CENTER, litoral…)."),
          tags$li("Âge hors 0–110 ans et coûts ≤ 0 ou > 1 000 (codes 9999 / 50 000) traités comme manquants."),
          tags$li("Valeurs manquantes conservées (non imputées) : exclues des moyennes, visibles comme « Non renseigné »."),
          tags$li("Coûts exprimés en USD (hypothèse ; unité non précisée dans la source)."),
          tags$li("Données simulées à des fins pédagogiques : les résultats illustrent la démarche."))))
  ),

  # ------------------ Données ------------------
  nav_panel("Données", icon = icon("table"),
    card(card_header(div(class = "d-flex justify-content-between align-items-center",
           "Consultations filtrées", downloadButton("dl", "Exporter CSV", class = "btn-sm btn-primary"))),
         reactableOutput("t_data"))
  ),
  footer = div(class = "footer", "SantéCam · Dashboard R/Shiny · Source : consultations 2025, données simulées (Cameroun)")
)

# ============================ SERVER ============================
server <- function(input, output, session) {

  observeEvent(input$reset, {
    updateDateRangeInput(session, "f_date", start = min(sante$date_consultation), end = max(sante$date_consultation))
    updateSelectizeInput(session, "f_region", selected = character(0))
    updateSelectizeInput(session, "f_diag", selected = character(0))
    updateSelectizeInput(session, "f_type", selected = character(0))
    updateRadioButtons(session, "f_sexe", selected = "all"); updateRadioButtons(session, "f_ass", selected = "all")
  })

  d <- reactive({
    x <- sante |> filter(date_consultation >= input$f_date[1], date_consultation <= input$f_date[2])
    if (length(input$f_region)) x <- filter(x, region %in% input$f_region)
    if (length(input$f_diag))   x <- filter(x, diagnostic %in% input$f_diag)
    if (length(input$f_type))   x <- filter(x, type_consultation %in% input$f_type)
    if (input$f_sexe != "all")  x <- filter(x, sexe == input$f_sexe)
    if (input$f_ass != "all")   x <- filter(x, assurance == input$f_ass)
    x
  })
  vide <- function() validate(need(nrow(d()) > 0, "Aucune donnée pour ces filtres."))
  nat_rup <- mean(sante$rupture)

  output$n_sel <- renderUI(div(class = "small", style = paste0("color:", C$gris),
    strong(fmt_n(nrow(d()))), " consultations sélectionnées sur ", fmt_n(nrow(sante))))

  # ---- KPI ----
  output$k1 <- renderUI(kpi("Consultations", fmt_n(nrow(d())), paste(n_distinct(d()$etablissement), "établissements"), "stethoscope", C$bleu))
  output$k2 <- renderUI(kpi("Âge moyen", if (nrow(d())) paste(round(mean(d()$age, na.rm = TRUE), 1), "ans") else "–",
                            paste("médiane", round(median(d()$age, na.rm = TRUE)), "ans"), "users", C$teal))
  output$k3 <- renderUI(kpi("Coût moyen", if (nrow(d())) paste0(format(round(mean(d()$cout, na.rm = TRUE), 1), decimal.mark = ","), " $") else "–",
                            paste("médiane", round(median(d()$cout, na.rm = TRUE), 1), "$"), "coins", C$ambre))
  output$k4 <- renderUI({
    r <- if (nrow(d())) mean(d()$rupture) else NA
    kpi("Taux de rupture", if (is.na(r)) "–" else percent(r, .1, decimal.mark = ","),
        if (is.na(r)) "" else sprintf("%s pt vs national", sprintf("%+.1f", 100 * (r - nat_rup))), "pills", C$rouge)
  })
  output$k5 <- renderUI({
    a <- if (nrow(d())) mean(d()$assurance == "Assuré", na.rm = TRUE) else NA
    kpi("Patients assurés", if (is.na(a)) "–" else percent(a, .1, decimal.mark = ","), "parmi statuts renseignés", "shield-heart", C$bleu)
  })

  # ---- Vue d'ensemble ----
  output$p_mois <- renderPlot({ vide()
    x <- d() |> count(mois)
    ggplot(x, aes(mois, n)) + geom_area(fill = C$ciel, alpha = .55) +
      geom_line(colour = C$bleu, linewidth = 1.2) + geom_point(colour = C$bleu, size = 2.6, fill = "white", shape = 21, stroke = 1.3) +
      scale_x_date(date_labels = "%b", date_breaks = "1 month") + scale_y_continuous(limits = c(0, NA), labels = label_number(big.mark = " ")) +
      labs(x = NULL, y = "Consultations") + theme_sante()
  }, res = 100, bg = "transparent")

  output$p_type <- renderPlot({ vide()
    x <- d() |> count(type_consultation) |> mutate(p = n / sum(n))
    ggplot(x, aes(reorder(type_consultation, n), p)) + geom_col(fill = C$teal, width = .65) +
      geom_text(aes(label = percent(p, 1)), hjust = -.2, colour = C$marine, size = 4) + coord_flip() +
      scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .2))) + labs(x = NULL, y = NULL) + theme_h()
  }, res = 100, bg = "transparent")

  output$p_pyr <- renderPlot({ vide()
    x <- d() |> filter(!is.na(sexe), !is.na(tranche_age)) |> count(tranche_age, sexe) |>
      mutate(n2 = if_else(sexe == "Masculin", -n, n))
    validate(need(nrow(x) > 0, "Données insuffisantes."))
    lim <- max(x$n)
    ggplot(x, aes(tranche_age, n2, fill = sexe)) + geom_col(width = .75) + coord_flip() +
      scale_fill_manual(values = c("Féminin" = C$rouge, "Masculin" = C$bleu)) +
      scale_y_continuous(labels = ~ label_number(big.mark = " ")(abs(.x)), limits = c(-lim, lim) * 1.05) +
      labs(x = NULL, y = "Consultations") + theme_h()
  }, res = 100, bg = "transparent")

  output$insights <- renderUI({
    x <- d(); req(nrow(x) > 0)
    td <- x |> filter(!is.na(diagnostic)) |> count(diagnostic, sort = TRUE) |> slice(1)
    rr <- x |> group_by(region) |> summarise(r = mean(rupture), n = n()) |> filter(n >= 20) |> slice_max(r, n = 1, with_ties = FALSE)
    cd <- x |> filter(!is.na(diagnostic)) |> group_by(diagnostic) |> summarise(c = mean(cout, na.rm = TRUE)) |> slice_max(c, n = 1, with_ties = FALSE)
    pm <- x |> count(mois) |> slice_max(n, n = 1, with_ties = FALSE)
    tagList(
      div(class = "insight mb-2", icon("virus"), " Diagnostic le plus fréquent : ", strong(as.character(td$diagnostic)), sprintf(" (%s cas)", fmt_n(td$n))),
      div(class = "insight mb-2", icon("pills"), " Rupture la plus élevée : ", strong(rr$region), sprintf(" (%s)", percent(rr$r, .1, decimal.mark = ","))),
      div(class = "insight mb-2", icon("coins"), " Traitement le plus coûteux : ", strong(as.character(cd$diagnostic)), sprintf(" (%.1f $ en moyenne)", cd$c)),
      div(class = "insight", icon("calendar"), " Pic d'activité : ", strong(format(pm$mois, "%B %Y")), sprintf(" (%s consultations)", fmt_n(pm$n))))
  })

  # ---- Pathologies ----
  output$p_diag <- renderPlot({ vide()
    x <- d() |> mutate(diagnostic = fct_na_value_to_level(diagnostic, "Non renseigné")) |> count(diagnostic)
    ggplot(x, aes(reorder(diagnostic, n), n, fill = diagnostic == "Non renseigné")) + geom_col(width = .7, show.legend = FALSE) +
      geom_text(aes(label = fmt_n(n)), hjust = -.15, colour = C$marine, size = 3.8) + coord_flip() +
      scale_fill_manual(values = c(`FALSE` = C$bleu, `TRUE` = "#B8C4CF")) +
      scale_y_continuous(expand = expansion(mult = c(0, .15))) + labs(x = NULL, y = "Consultations") + theme_h()
  }, res = 100, bg = "transparent")

  output$p_cout <- renderPlot({ vide()
    x <- d() |> filter(!is.na(diagnostic), !is.na(cout))
    validate(need(nrow(x) > 0, "Données insuffisantes."))
    ggplot(x, aes(reorder(diagnostic, cout, median), cout)) +
      geom_boxplot(fill = C$ciel, colour = C$bleu, outlier.colour = C$ambre, outlier.size = 1, width = .6) +
      coord_flip() + labs(x = NULL, y = "Coût (USD)") + theme_h()
  }, res = 100, bg = "transparent")

  heat <- function(x, rowv, colv, lab) {
    ggplot(x, aes({{ colv }}, {{ rowv }}, fill = p)) + geom_tile(colour = "white", linewidth = 1) +
      geom_text(aes(label = percent(p, 1), colour = p > .17), size = 3.3, show.legend = FALSE) +
      scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = C$marine)) +
      scale_fill_gradient(low = "#EAF4FA", high = C$bleu, labels = percent, name = lab) +
      labs(x = NULL, y = NULL) + theme_sante() + theme(panel.grid = element_blank(), legend.position = "right")
  }
  output$p_heat_age <- renderPlot({ vide()
    x <- d() |> filter(!is.na(diagnostic), !is.na(tranche_age)) |> count(diagnostic, tranche_age) |>
      group_by(diagnostic) |> mutate(p = n / sum(n)) |> ungroup()
    validate(need(nrow(x) > 0, "Données insuffisantes."))
    heat(x, diagnostic, tranche_age, "") + theme(axis.text.x = element_text(angle = 25, hjust = 1))
  }, res = 100, bg = "transparent")
  output$p_heat_reg <- renderPlot({ vide()
    x <- d() |> filter(!is.na(diagnostic)) |> count(region, diagnostic) |> group_by(region) |> mutate(p = n / sum(n)) |> ungroup()
    heat(x, diagnostic, region, "") + theme(axis.text.x = element_text(angle = 35, hjust = 1))
  }, res = 100, bg = "transparent")

  # ---- Territoire ----
  output$p_reg <- renderPlot({ vide()
    x <- d() |> count(region)
    ggplot(x, aes(reorder(region, n), n)) + geom_col(fill = C$bleu, width = .7) +
      geom_text(aes(label = fmt_n(n)), hjust = -.15, colour = C$marine, size = 3.8) + coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, .15))) + labs(x = NULL, y = "Consultations") + theme_h()
  }, res = 100, bg = "transparent")

  output$p_rup_reg <- renderPlot({ vide()
    x <- d() |> group_by(region) |> summarise(r = mean(rupture), n = n())
    ggplot(x, aes(reorder(region, r), r, fill = r > nat_rup)) + geom_col(width = .7, show.legend = FALSE) +
      geom_hline(yintercept = nat_rup, linetype = "dashed", colour = C$gris) +
      annotate("text", x = .6, y = nat_rup, label = paste("moyenne nationale", percent(nat_rup, .1, decimal.mark = ",")),
               hjust = -.05, vjust = -.6, size = 3.3, colour = C$gris) +
      geom_text(aes(label = percent(r, .1, decimal.mark = ",")), hjust = -.15, colour = C$marine, size = 3.8) +
      coord_flip() + scale_fill_manual(values = c(`TRUE` = C$rouge, `FALSE` = C$teal)) +
      scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .18))) + labs(x = NULL, y = NULL) + theme_h()
  }, res = 100, bg = "transparent")

  output$t_dist <- renderReactable({
    x <- d() |> group_by(Région = region, District = district) |>
      summarise(Consultations = n(), `Âge moyen` = round(mean(age, na.rm = TRUE), 1), `Coût moyen ($)` = round(mean(cout, na.rm = TRUE), 1),
                `Taux de rupture` = mean(rupture), `% assurés` = mean(assurance == "Assuré", na.rm = TRUE), .groups = "drop") |>
      arrange(desc(Consultations))
    reactable(x, searchable = TRUE, defaultPageSize = 8, highlight = TRUE, compact = TRUE, borderless = TRUE,
      theme = reactableTheme(headerStyle = list(background = C$fond, color = C$marine, fontWeight = 600), searchInputStyle = list(width = "100%")),
      columns = list(
        Consultations = colDef(cell = function(v) fmt_n(v), align = "left",
          style = function(v) list(background = sprintf("linear-gradient(90deg,%s %s%%,transparent %s%%)", C$ciel, round(100 * v / max(x$Consultations)), round(100 * v / max(x$Consultations))))),
        `Taux de rupture` = colDef(format = colFormat(percent = TRUE, digits = 1),
          style = function(v) list(color = if (v > nat_rup) C$rouge else C$teal, fontWeight = 600)),
        `% assurés` = colDef(format = colFormat(percent = TRUE, digits = 1))))
  })

  # ---- Accès & équité ----
  output$p_rup_diag <- renderPlot({ vide()
    x <- d() |> filter(!is.na(diagnostic)) |> group_by(diagnostic) |> summarise(r = mean(rupture))
    ggplot(x, aes(reorder(diagnostic, r), r)) + geom_col(fill = C$rouge, width = .7) +
      geom_text(aes(label = percent(r, .1, decimal.mark = ",")), hjust = -.15, colour = C$marine, size = 3.8) + coord_flip() +
      scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .18))) + labs(x = NULL, y = NULL) + theme_h()
  }, res = 100, bg = "transparent")
  output$p_rup_etab <- renderPlot({ vide()
    x <- d() |> group_by(type_etablissement) |> summarise(r = mean(rupture))
    ggplot(x, aes(reorder(type_etablissement, r), r)) + geom_col(fill = C$ambre, width = .7) +
      geom_text(aes(label = percent(r, .1, decimal.mark = ",")), hjust = -.15, colour = C$marine, size = 3.8) + coord_flip() +
      scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .18))) + labs(x = NULL, y = NULL) + theme_h()
  }, res = 100, bg = "transparent")
  output$p_ass_reg <- renderPlot({ vide()
    x <- d() |> filter(!is.na(assurance)) |> group_by(region) |> summarise(r = mean(assurance == "Assuré"))
    ggplot(x, aes(reorder(region, r), r)) + geom_col(fill = C$teal, width = .7) +
      geom_text(aes(label = percent(r, 1)), hjust = -.15, colour = C$marine, size = 3.8) + coord_flip() +
      scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .15))) + labs(x = NULL, y = "% de patients assurés") + theme_h()
  }, res = 100, bg = "transparent")
  output$p_ass_cout <- renderPlot({ vide()
    x <- d() |> filter(!is.na(assurance), !is.na(cout))
    validate(need(nrow(x) > 0, "Données insuffisantes."))
    ggplot(x, aes(cout, fill = assurance)) + geom_density(alpha = .55, colour = NA) +
      scale_fill_manual(values = c("Assuré" = C$bleu, "Non assuré" = C$ambre)) + labs(x = "Coût (USD)", y = "Densité") +
      theme_sante() + theme(axis.text.y = element_blank())
  }, res = 100, bg = "transparent")

  # ---- Qualité ----
  output$t_clean <- renderReactable({
    x <- tibble(Anomalie = c("Doublons exacts", "Doublons d'identifiant", "Régions manquantes / mal écrites", "Dates au format JJ/MM/AAAA",
                             "Âges aberrants (< 0 ou > 110)", "Coûts aberrants (≤ 0 ou > 1 000)", "Sexe : modalités hétérogènes"),
                Nombre = c(rap$doublons_exacts, rap$doublons_id, rap$region_a_corriger, rap$dates_format_fr, rap$age_aberrant, rap$cout_aberrant,
                           sum(brut$gender %in% c("male","female","M","F","Feminin","Masculin"))),
                Traitement = c("Supprimés", "Supprimés (1ère occurrence gardée)", "Déduite du district / harmonisée", "Converties en date ISO",
                               "Mis à NA", "Mis à NA", "Standardisées (Féminin / Masculin)"))
    reactable(x, compact = TRUE, borderless = TRUE, theme = reactableTheme(headerStyle = list(background = C$fond, color = C$marine)),
              columns = list(Nombre = colDef(cell = function(v) fmt_n(v), width = 90)))
  })
  output$p_na <- renderPlot({
    lab <- c(region = "Région", gender = "Sexe", diagnosis = "Diagnostic", treatment_cost = "Coût", insurance_status = "Assurance", patient_age = "Âge")
    ap <- c(region = rap$na[["region"]], gender = rap$na[["sexe"]], diagnosis = rap$na[["diagnostic"]],
            treatment_cost = rap$na[["cout"]], insurance_status = rap$na[["assurance"]], patient_age = rap$na[["age"]])
    x <- tibble(v = names(lab), Variable = unname(lab), Avant = na_brut[names(lab)] , Après = ap[names(lab)]) |>
      pivot_longer(c(Avant, Après), names_to = "Etat", values_to = "n") |> mutate(Etat = factor(Etat, c("Avant", "Après")))
    ggplot(x, aes(reorder(Variable, n, sum), n, fill = Etat)) + geom_col(position = position_dodge(.75), width = .7) + coord_flip() +
      geom_text(aes(label = n), position = position_dodge(.75), hjust = -.2, size = 3.3, colour = C$marine) +
      scale_fill_manual(values = c(Avant = "#B8C4CF", Après = C$teal)) + scale_y_continuous(expand = expansion(mult = c(0, .15))) +
      labs(x = NULL, y = "Valeurs manquantes") + theme_h()
  }, res = 100, bg = "transparent")

  # ---- Recommandations (calculees sur l'ensemble des donnees) ----
  output$recos <- renderUI({
    rr <- sante |> group_by(region) |> summarise(r = mean(rupture)) |> arrange(desc(r))
    dc <- sante |> filter(!is.na(diagnostic)) |> group_by(diagnostic) |> summarise(c = mean(cout, na.rm = TRUE)) |> arrange(desc(c))
    ass <- mean(sante$assurance == "Assuré", na.rm = TRUE)
    nn <- sum(is.na(sante$diagnostic)); rec <- function(n, t, p) div(class = "reco", div(class = "n", n), div(h6(t), p))
    tagList(
      rec(1, "Sécuriser l'approvisionnement en médicaments",
          sprintf("%s des consultations subissent une rupture. Prioriser %s, %s et %s (> %s) : audit des chaînes d'approvisionnement et stocks tampons.",
                  percent(nat_rup, .1, decimal.mark = ","), rr$region[1], rr$region[2], rr$region[3], percent(rr$r[3], .1, decimal.mark = ","))),
      rec(2, "Renforcer la prise en charge des maladies chroniques coûteuses",
          sprintf("%s (%.0f $) et %s (%.0f $) coûtent 2 à 3 fois plus que %s (%.0f $). Prévoir mécanismes de financement et suivi communautaire.",
                  dc$diagnostic[1], dc$c[1], dc$diagnostic[2], dc$c[2], dc$diagnostic[nrow(dc)], dc$c[nrow(dc)])),
      rec(3, "Étendre la couverture d'assurance",
          sprintf("Seuls %s des patients sont assurés, de façon homogène entre régions : une stratégie nationale (mutuelles, gratuité ciblée) est préférable à des actions locales.", percent(ass, 1))),
      rec(4, "Cibler les publics selon l'âge",
          "Adapter les programmes : dépistage hypertension/diabète chez les 25+ ans, nutrition et vaccination chez les moins de 15 ans, paludisme et anémie en priorité chez les enfants."),
      rec(5, "Améliorer la qualité de la collecte",
          sprintf("%s consultations sans diagnostic, ~%s doublons, dates et libellés hétérogènes : menus déroulants obligatoires, identifiant unique, contrôles de saisie (âge, coût) à la source.",
                  fmt_n(nn), fmt_n(rap$doublons_exacts + rap$doublons_id))),
      rec(6, "Institutionnaliser le tableau de bord",
          "Mise à jour mensuelle, alertes automatiques quand le taux de rupture d'un district dépasse un seuil (ex. 25 %), revue trimestrielle avec le ministère."))
  })

  # ---- Donnees ----
  output$t_data <- renderReactable({
    x <- d() |> transmute(ID = patient_id, Date = date_consultation, Région = region, District = district, Établissement = etablissement,
                          Âge = age, Sexe = sexe, Diagnostic = diagnostic, `Coût ($)` = cout, Médicament = medicament,
                          Consultation = type_consultation, Assurance = assurance)
    reactable(x, filterable = TRUE, searchable = TRUE, defaultPageSize = 12, striped = TRUE, highlight = TRUE, compact = TRUE, borderless = TRUE,
              theme = reactableTheme(headerStyle = list(background = C$fond, color = C$marine, fontWeight = 600)),
              columns = list(Date = colDef(format = colFormat(date = TRUE, locales = "fr-FR")),
                             Médicament = colDef(style = function(v) list(color = if (identical(v, "Rupture")) C$rouge else C$teal, fontWeight = 600))))
  })
  output$dl <- downloadHandler(filename = function() paste0("consultations_filtrees_", Sys.Date(), ".csv"),
                               content = function(f) write_csv(d(), f))
}

shinyApp(ui, server)
