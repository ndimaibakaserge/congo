# ============================================================
# Nettoyage & transformation - Consultations Cameroun
# ============================================================
suppressPackageStartupMessages({library(tidyverse); library(lubridate)})

# Le fichier data/sante_raw.csv est livre avec l'application.
# Securite : s'il est absent, il est telecharge depuis le lien Google Drive de l'enonce.
URL_DONNEES <- "https://drive.usercontent.google.com/download?id=12MRRbRapIwtxCfXa7IKq42tbn-GHWM6c&export=download&confirm=t"
charger_brut <- function(path = "data/sante_raw.csv") {
  if (!file.exists(path)) {
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
    utils::download.file(URL_DONNEES, path, mode = "wb", quiet = TRUE, method = "libcurl")
  }
  read_csv(path, col_types = cols(.default = "c"), show_col_types = FALSE)
}

# Region de reference par district (le district est toujours renseigne et fiable)
ref_region <- function(d) {
  d |> filter(region %in% c("Adamaoua","Centre","Est","Extrême-Nord","Littoral","Nord",
                            "Nord-Ouest","Ouest","Sud","Sud-Ouest")) |>
    count(district, region) |> group_by(district) |> slice_max(n, n = 1, with_ties = FALSE) |>
    ungroup() |> select(district, region_ref = region)
}

nettoyer <- function(brut, log = FALSE) {
  n0 <- nrow(brut); rapport <- list(lignes_brutes = n0)
  ref <- ref_region(brut)
  rapport$region_a_corriger <- sum(is.na(brut$region) |
    brut$region %in% c("LITTORAL","SW","sud ouest","litoral","centre","CENTER","Ctr"))

  d <- brut |> mutate(across(where(is.character), str_squish))

  # 1. Doublons : exacts puis doublons d'identifiant (meme consultation saisie 2x)
  d <- d |> distinct(); rapport$doublons_exacts <- n0 - nrow(d)
  n1 <- nrow(d)
  d <- d |> distinct(patient_id, .keep_all = TRUE); rapport$doublons_id <- n1 - nrow(d)

  # 2. Dates : deux formats (ISO AAAA-MM-JJ et JJ/MM/AAAA)
  rapport$dates_format_fr <- sum(grepl("/", d$consultation_date))
  d <- d |> mutate(date_consultation = coalesce(ymd(consultation_date, quiet = TRUE),
                                                dmy(consultation_date, quiet = TRUE)))
  rapport$dates_invalides <- sum(is.na(d$date_consultation) | d$date_consultation > Sys.Date())

  # 3. Categories : harmonisation (fautes, anglais/francais, abreviations)
  d <- d |> left_join(ref, by = "district") |>
    mutate(
      region = coalesce(region_ref, region),
      sexe = case_when(str_to_lower(gender) %in% c("male","m","masculin") ~ "Masculin",
                       str_to_lower(gender) %in% c("female","f","feminin","féminin") ~ "Féminin",
                       TRUE ~ NA_character_),
      diagnostic = na_if(diagnosis, ""),
      assurance = unname(c(Insured = "Assuré", Uninsured = "Non assuré")[insurance_status]),
      medicament = unname(c(Available = "Disponible", Stockout = "Rupture")[medication_available]),
      type_consultation = unname(c(Outpatient = "Ambulatoire", Emergency = "Urgence", Prenatal = "Prénatale",
        Vaccination = "Vaccination", `Follow-up` = "Suivi")[consultation_type]),
      type_etablissement = case_when(
        str_detect(facility_name, "^District Hospital") ~ "Hôpital de district",
        str_detect(facility_name, "^Hôpital Régional") ~ "Hôpital régional",
        str_detect(facility_name, "^Centre Médical") ~ "Centre médical intégré",
        str_detect(facility_name, "^Centre de Santé") ~ "Centre de santé urbain",
        str_detect(facility_name, "^Clinique") ~ "Clinique communautaire", TRUE ~ "Autre"))

  # 4. Valeurs aberrantes -> NA (age hors 0-110 ; cout <=0 ou > 1000 : codes 9999 / 50000)
  age <- suppressWarnings(as.numeric(d$patient_age)); cout <- suppressWarnings(as.numeric(d$treatment_cost))
  rapport$age_aberrant  <- sum(age < 0 | age > 110, na.rm = TRUE)
  rapport$cout_aberrant <- sum(cout <= 0 | cout > 1000, na.rm = TRUE)
  d <- d |> mutate(age = if_else(age < 0 | age > 110, NA_real_, age),
                   cout = if_else(cout <= 0 | cout > 1000, NA_real_, cout))

  # 5. Transformation : nouvelles variables
  d <- d |> mutate(
    mois = floor_date(date_consultation, "month"),
    trimestre = paste0("T", quarter(date_consultation)),
    tranche_age = cut(age, c(-Inf, 4, 14, 24, 49, 64, Inf),
                      labels = c("0-4 ans","5-14 ans","15-24 ans","25-49 ans","50-64 ans","65+ ans")),
    rupture = medicament == "Rupture",
    sexe = factor(sexe), diagnostic = factor(diagnostic))

  out <- d |> transmute(patient_id, date_consultation, mois, trimestre, region, district,
                        etablissement = facility_name, type_etablissement,
                        age, tranche_age, sexe, diagnostic, cout, medicament, rupture,
                        type_consultation, assurance)
  rapport$lignes_propres <- nrow(out)
  rapport$na <- colSums(is.na(out))
  if (log) return(list(data = out, rapport = rapport))
  out
}
