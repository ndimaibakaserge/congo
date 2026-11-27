# Analyse santé publique – Cameroun (R)

Projet d'analyse de données de consultations (données simulées, 2025) : de la donnée brute au dashboard et au rapport exécutif.
Workflow : **Import → Exploration → Nettoyage → Transformation → Analyse métier → Visualisation → Statistiques → Dashboard → Reporting → Recommandations**.

## Contexte
Analyste junior dans un programme de santé publique au Cameroun, en collaboration avec le ministère de la Santé. Le jeu de données contient volontairement des anomalies (manquants, doublons, fautes de frappe, catégories et dates incohérentes, valeurs aberrantes).

## Structure du projet

```
projet sante/
├── data/
│   ├── sante_raw.csv            # données brutes (10 300 lignes, 12 colonnes)
│   ├── sante_clean.csv          # données nettoyées (10 000 lignes)
│   └── rapport_nettoyage.rds    # compteurs du nettoyage
├── cleaning.R                 # fonctions de nettoyage/transformation (partagées)
├── 01_analyse.R                 # pipeline d'analyse, stats, tests, graphiques
├── 02_rapport.R                 # génère rapport_executif.html
├── app.R                        # dashboard Shiny « SantéCam »
├── run_app.R                    # installe les packages manquants et lance l'app
├── manifest.json                # déploiement Posit Connect (rsconnect)
├── outputs/                     # graphiques PNG + stats_descriptives.csv
├── rapport_executif.html        # rapport exécutif autonome
└── README.md
```

## Prérequis
- R ≥ 4.x
- Packages : `tidyverse`, `lubridate`, `scales`, `shiny`, `bslib`, `reactable`, `base64enc`

```r
install.packages(c("tidyverse","lubridate","scales","shiny","bslib","reactable","base64enc"))
```

## Utilisation
Depuis la racine du projet :

| Action | Commande |
|---|---|
| Analyse complète (nettoyage, stats, tests, graphiques) | `Rscript 01_analyse.R` |
| Rapport exécutif HTML | `Rscript 02_rapport.R` |
| Dashboard (le plus simple : installe + lance) | `Rscript run_app.R` |
| Dashboard interactif | `shiny::runApp()` (ou `Rscript -e "shiny::runApp('app.R')"`) |

Le fichier de données `data/sante_raw.csv` est **inclus** dans le projet. S'il est absent, l'application le télécharge automatiquement depuis le lien Google Drive de l'énoncé. Les chemins sont relatifs : conservez `app.R`, `cleaning.R` et `data/` ensemble.

## Données

| Variable | Description |
|---|---|
| patient_id | Identifiant de consultation |
| consultation_date | Date (ISO ou JJ/MM/AAAA) |
| region, district, facility_name | Localisation et établissement |
| patient_age, gender | Âge, sexe |
| diagnosis | 9 diagnostics (paludisme, tuberculose, diabète…) |
| treatment_cost | Coût du traitement (supposé en USD, unité non précisée) |
| medication_available | Available / Stockout |
| consultation_type | Outpatient, Emergency, Prenatal, Vaccination, Follow-up |
| insurance_status | Insured / Uninsured |

Variables créées : `mois`, `trimestre`, `tranche_age`, `rupture` (booléen), `type_etablissement`.

## Nettoyage (10 300 → 10 000 lignes)

| Problème | Volume | Traitement |
|---|---|---|
| Doublons exacts | 232 | Supprimés |
| Doublons d'identifiant | 68 | 1ère occurrence conservée |
| Régions manquantes / variantes (SW, CENTER, litoral, Ctr…) | 749 | Déduites du district, libellés harmonisés |
| Dates au format JJ/MM/AAAA | 197 | Converties en date ISO |
| Sexe (male, M, Feminin, Masculin…) | ~1 000 | Standardisé Féminin / Masculin |
| Âges aberrants (< 0 ou > 110) | 49 | Mis à NA |
| Coûts aberrants (≤ 0, 9999, 50 000) | 50 | Mis à NA |
| Diagnostic, coût, assurance, sexe manquants | ~500 chacun | Conservés (non imputés) |

## Résultats principaux
- **Ruptures de médicaments** : 18 % des consultations ; de 15,3 % (Nord-Ouest) à 20,1 % (Est).
- **Coût de traitement** : de 8,1 $ (diarrhée) à 29,7 $ (diabète) ; différence significative (Kruskal-Wallis, p < 0,001).
- **Assurance** : 35 % de patients assurés ; aucun effet sur le coût (p = 0,44) ni sur les ruptures (p = 0,42).
- **Diagnostics par région** : pas de différence significative (χ², p = 0,10).
- **Âge / coût** : corrélation négligeable (Spearman ρ = 0,02).
- Activité stable sur l'année (≈ 800–880 consultations par mois).

## Dashboard « SantéCam »
Charte santé (bleu médical, vert d'eau, rouge pour les alertes), interface claire et responsive (bslib).
- **Filtres** : période, région, diagnostic, type de consultation, sexe, assurance.
- **KPI** : consultations, âge moyen, coût moyen, taux de rupture, % assurés.
- **Onglets** : Vue d'ensemble · Pathologies · Territoire · Accès & équité · Qualité des données · Recommandations · Données (export CSV).

## Recommandations
1. Sécuriser l'approvisionnement en médicaments (Est, Centre, Sud en priorité ; alerte > 25 % par district).
2. Financer les maladies chroniques coûteuses (diabète, tuberculose).
3. Étendre la couverture d'assurance et revoir les garanties.
4. Cibler les programmes par tranche d'âge.
5. Fiabiliser la collecte (menus déroulants, identifiant unique, contrôles de saisie).
6. Institutionnaliser le suivi (tableau de bord mensuel, revue trimestrielle).

## Limites
Données simulées à visée pédagogique ; coûts supposés en USD ; valeurs manquantes non imputées ; graphiques statiques (plotly non installé) ; pas de carte géographique (pas de fichier de contours).
