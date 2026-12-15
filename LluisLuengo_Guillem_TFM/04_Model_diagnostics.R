library(tidyverse)
library(readxl)
library(tidymodels)
library(gglm)
library(car)


# ---- Càrrega de dades ----

data_04 <- read_excel("CARC_ database.xls") |> 
  
  # Conversió de caràcters a factors
  mutate(across(where(is.character), as.factor)) |> 
  
  # Gestió de registres erronis
  mutate(
    mets_in = if_else(row_number() == 174, 6.7, mets_in),
    `6MWT_out` = if_else(row_number() == 174, NA_real_, `6MWT_out`)
  ) |> 
  
  # Gestió de factors
  mutate(
    # Edat
    `Age group` = `Age group` |> 
      fct_relevel("<50 years", "51-60 years", "61-70 years", ">70 years") |> 
      fct_relabel(~ str_replace(., "years", "anys")),
    
    # Sexe
    Sex = fct_recode(Sex, "F" = "W"),
    
    # Diagnòstic
    `Diagnosis/intervention` = `Diagnosis/intervention` |> 
      fct_collapse("Others" = c("Intervention on large vessles", "Others")) |> 
      fct_recode(
        "Síndrome coronària aguda" = "ACS +/- PCI", 
        "Insuficiència cardíaca" = "Heart insufficiency", 
        "Cirurgia valvular" = "Heart valve surgery", 
        "Altres" = "Others"
      )
  )


# ---- Creació de variables ----

data_04 <- data_04 |> 
  # Diferències en resultats clínics
  mutate(
    # Capacitat funcional
    dif_6MWT = `6MWT_out` - `6MWT_in`,
    dif_QIS_left = QIS_left_out - QIS_left_in,
    dif_QIS_right = QIS_right_out - QIS_right_in,
    dif_MSEC = MSEC_out - MSEC_in,
    dif_mets = mets_out - mets_in,
    
    # Salut mental i QdV
    dif_had_depression = had_depression_out - had_depression_in,
    dif_had_anxiety = had_anxiety_out - had_anxiety_in,
    dif_hqol_physical = heart_quality_physical_out - heart_quality_physical_in,
    dif_hqol_emotion = heart_quality_emotion_out - heart_quality_emotion_in,
    
    # Activitat física
    dif_baecke_work = baecke_work_out - baecke_work_in,
    dif_baecke_sport = baceke_sport_out - baecke_sport_in,
    dif_baecke_leisure = baecke_leisure_out - baecke_leisure_in, 
    
    # Millora en 6MWT segonc MCID
    imp_6MWT = factor(
      if_else(dif_6MWT >= 25, "Yes", "No"), 
      levels = c("Yes", "No")
    )
  )


# ---- Preprocessament ----

set.seed(827)

# Transformacions i selecció de variables
data_04 <- data_04 |> 
  # Mitjana de QIS i factor d'estratificació
  mutate(
    avg_QIS_in = (QIS_right_in + QIS_left_in) / 2, 
    strata_var = interaction(Sex, imp_6MWT, drop = TRUE)
  ) |>
  
  # Filtratge de valors faltants en la resposta
  drop_na(dif_6MWT) |> 
  
  # Selecció de variables per als models
  select(
    `Age group`, Sex, `Diagnosis/intervention`, `Smoking entry`, `6MWT_in`, 
    avg_QIS_in, MSEC_in, mets_in, had_depression_in, had_anxiety_in, 
    heart_quality_physical_in, heart_quality_emotion_in, baecke_work_in, 
    baecke_sport_in, baecke_leisure_in, dif_6MWT, imp_6MWT, strata_var
  )


# ---- Regressió lineal ----

# Preprocessament
lm_recipe_04 <- recipe(
  dif_6MWT ~ `6MWT_in` + MSEC_in + mets_in + had_depression_in + 
    baecke_work_in + `Age group` + Sex + heart_quality_emotion_in, 
  data = data_04
) |> 
  step_impute_median(all_numeric_predictors()) |> 
  step_impute_mode(all_nominal_predictors())
  
# Model
lm_model_04 <- linear_reg() |> 
  set_engine("lm") |> 
  set_mode("regression")

# Ajust
lm_fit_04 <- workflow() |> 
  add_model(lm_model_04) |> 
  add_recipe(lm_recipe_04) |> 
  fit(data = data_04) |> 
  extract_fit_engine()


# ---- Regressió logística ----

# Preprocessament
glm_recipe_04 <- recipe(
  imp_6MWT ~ `6MWT_in` + MSEC_in + mets_in + `Age group` + had_depression_in + 
    heart_quality_emotion_in + baecke_work_in + Sex + `Diagnosis/intervention`, 
  data = data_04
) |> 
  step_impute_median(all_numeric_predictors()) |> 
  step_impute_mode(all_nominal_predictors()) |> 
  step_dummy(all_nominal_predictors())

# Model
glm_model_04 <- logistic_reg() |> 
  set_engine("glm") |> 
  set_mode("classification")

# Ajust
glm_fit_04 <- workflow() |> 
  add_model(glm_model_04) |> 
  add_recipe(glm_recipe_04) |> 
  fit(data = data_04) |> 
  extract_fit_engine()


# ---- Diagnòstic ----

# Gràfics
lm_plot_04 <- gglm(lm_fit_04)
lm_influence_04 <- influencePlot(lm_fit_04, fill = FALSE)

# Factors d'inflació de la variància
lm_vif_04 <- vif(lm_fit_04)
glm_vif_04 <- vif(glm_fit_04)


rm(list = ls(pattern = "_04$"))