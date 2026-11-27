library(tidyverse)
library(nhanesA)


# 1. IMPORTATION DES TABLES (Cycle 2017-2018 : suffixe _J)
# Note : cleanse_numeric = TRUE convertit automatiquement les codes "Refused/Don't know" en NA
demo <- nhanes("DEMO_J", cleanse_numeric = TRUE) %>%
  dplyr::select(SEQN, WTINT2YR, WTMEC2YR, SDMVPSU, SDMVSTRA, RIAGENDR, RIDAGEYR, RIDRETH3, DMDEDUC2)

bmx  <- nhanes("BMX_J", cleanse_numeric = TRUE) %>%
  dplyr::select(SEQN, BMXWT, BMXHT, BMXBMI, BMXWAIST)

dpq  <- nhanes("DPQ_J", cleanse_numeric = TRUE) %>%
  dplyr::select(SEQN, DPQ010:DPQ090)

slq  <- nhanes("SLQ_J", cleanse_numeric = TRUE) %>%
  dplyr::select(SEQN, SLD012, SLQ050)

smq  <- nhanes("SMQ_J", cleanse_numeric = TRUE) %>%
  dplyr::select(SEQN, SMQ020, SMQ040)

# 2. FUSION DES TABLES PAR IDENTIFIANT UNIQUE (SEQN)
# On conserve la base demographique comme table de reference (left_join)
nhanes_raw <- list(demo, bmx, dpq, slq, smq) %>%
  reduce(left_join, by = "SEQN")

# 3. NETTOYAGE, RECODAGE ET CREATION DE VARIABLES DERIVEES
nhanes_clean <- nhanes_raw %>%
  # Filtrer sur la population adulte (>= 20 ans) examinee
  filter(RIDAGEYR >= 20, !is.na(WTMEC2YR), WTMEC2YR > 0) %>%
  mutate(
    # Recodage des variables sociodemographiques
    sexe = factor(RIAGENDR),
    education = factor(DMDEDUC2,
                       levels = c("Less than 9th grade",
                                  "9-11th grade (Includes 12th grade with no diploma)",
                                  "High school graduate/GED or equivalent",
                                  "Some college or AA degree",
                                  "College graduate or above"),
                       labels = c("< 9e annee", "9-11e annee", "Lycee/GED", "Universite (1-3 ans)", "Diplome sup.")),
    
    # Exemple 1 : Construction du score de depression PHQ-9 (items codes de 0 a 3)
    across(DPQ010:DPQ090, ~ ifelse(as.numeric(.) - 1 > 3, NA, as.numeric(.) - 1)),
    phq9_score = rowSums(across(DPQ010:DPQ090)),
    phq9_cat = cut(phq9_score,
                   breaks = c(-1, 4, 9, 14, 19, 27),
                   labels = c("Minimal", "Leger", "Modere", "Moderement severe", "Severe"),
                   ordered_result = TRUE),
    
    # Exemple 2 : Categorisation de l'IMC selon les seuils OMS
    imc_cat = case_when(
      BMXBMI < 18.5 ~ "Insuffisance ponderale",
      BMXBMI < 25.0 ~ "Poids normal",
      BMXBMI < 30.0 ~ "Surpoids",
      BMXBMI >= 30.0 ~ "Obesite"
    ),
    imc_cat = relevel(factor(imc_cat), ref = "Poids normal"),
    
    # Exemple 3 : Gestion d'un "skip pattern" sur le tabagisme
    # Si SMQ020 == "No" (< 100 cigarettes dans la vie), SMQ040 est NA -> on impute "Non-fumeur"
    statut_tabac = case_when(
      SMQ020 == "No" ~ "Jamais fume",
      SMQ020 == "Yes" & SMQ040 == "Not at all" ~ "Ancien fumeur",
      SMQ020 == "Yes" & SMQ040 %in% c("Every day", "Some days") ~ "Fumeur actif"
    ),
    statut_tabac = factor(statut_tabac, levels = c("Jamais fume", "Ancien fumeur", "Fumeur actif"))
  )

# Apercu de la base finale
dim(nhanes_clean)
summary(nhanes_clean)
        
summary(nhanes_clean %>% dplyr::select(RIDAGEYR, sexe, phq9_cat, imc_cat, 
                                       statut_tabac))

#=============================================
  # Installation des packages si necessaire :
  # install.packages(c("survey", "svyVGAM", "VGAM"))
  
library(tidyverse)
library(survey)
library(svyVGAM)

# Option recommandee par le CDC pour les strates ne contenant qu'un seul PSU dans un sous-groupe
options(survey.lonely.psu = "adjust")

# ------------------------------------------------------------------------------
# 1. DECLARATION DU PLAN DE SONDAGE (sur la base COMPLETE avant tout filtrage)
# ------------------------------------------------------------------------------
# Rappel sur le choix du poids :
# - WTINT2YR : variables issues uniquement des questionnaires (DEMO, SMQ, DPQ, SLQ...)
# - WTMEC2YR : des qu'au moins une variable provient de l'examen clinique ou labo (BMX, LUX, GHB...)
# Note : Les NA de poids doivent etre remplaces par 0 avant svydesign()
nhanes_clean$WTMEC2YR[is.na(nhanes_clean$WTMEC2YR)] <- 0

nhanes_design_full <- svydesign(
  id      = ~SDMVPSU,      # Unites primaires d'echantillonnage (grappes)
  strata  = ~SDMVSTRA,     # Strates d'echantillonnage
  weights = ~WTMEC2YR,     # Poids d'examen (ou WTINT2YR si questionnaire seul)
  nest    = TRUE,          # Indispensable pour NHANES (PSU renumerotes par strate)
  data    = nhanes_clean
)

# ------------------------------------------------------------------------------
# 2. SELECTION DE LA SOUS-POPULATION D'ETUDE (via subset(), jamais filter() !)
# ------------------------------------------------------------------------------
# Crucial : subset() conserve la structure complete des strates et PSU pour le calcul des variances
design_adultes <- subset(nhanes_design_full, RIDAGEYR >= 20 & WTMEC2YR > 0)

# Statistiques descriptives ponderees (exemple : proportions et moyennes dans la population US)
svymean(~RIDAGEYR, design = design_adultes, na.rm = TRUE)
svytable(~phq9_cat + sexe, design = design_adultes) %>% prop.table(margin = 2)

# ------------------------------------------------------------------------------
# 3. REGRESSION LOGISTIQUE ORDINALE PONDEREE (survey::svyolr)
# ------------------------------------------------------------------------------
# La variable reponse doit etre un facteur ordonne (ordered = TRUE)
mod_ord_pond <- svyolr(
  phq9_cat ~ SLD012 + SLQ050 + RIDAGEYR + sexe + education,
  design = design_adultes
)

summary(mod_ord_pond)

# Calcul des Odds Ratios (OR) cumules et intervalles de confiance a 95 %
or_ord <- exp(cbind(OR = coef(mod_ord_pond), confint(mod_ord_pond)))
round(or_ord, 3)

# ------------------------------------------------------------------------------
# 4. REGRESSION LOGISTIQUE MULTINOMIALE NOMINALE PONDEREE (svyVGAM::svy_vglm)
# ------------------------------------------------------------------------------
# Contrairement a nnet::multinom(weights=...), svy_vglm corrige aussi les erreurs-types (sandwich)
mod_multinom_pond <- svy_vglm(
  imc_cat ~ RIDAGEYR + sexe + education,
  family = multinomial(refLevel = "Poids normal"),
  design = design_adultes
)

summary(mod_multinom_pond)

# Calcul des Relative Risk Ratios (RRR) et intervalles de confiance a 95 %
rrr_multinom <- exp(cbind(RRR = coef(mod_multinom_pond), confint(mod_multinom_pond)))
round(rrr_multinom, 3)



