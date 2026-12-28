###############################################################################
# Applied Statistics – Project Work
# Analisi completa: dati, modelli classici, modelli bayesiani, Kriging
#
# Struttura:
#  0) Setup (pacchetti, opzioni)
#  1) Import dati, pulizia e feature engineering
#  2) Modelli NON-MCMC
#      2A) Logit con random intercept (glmer)
#      2B) LMM (lme) + diagnostica + estrazione matrici (R e random effects)
#  3) Modelli MCMC (brms) + diagnostica
#  4) Dimensioni socio-economiche (PCA)
#  5) Kriging nello spazio PC1-PC2
###############################################################################

# =============================================================================
# 0) SETUP
# =============================================================================
rm(list=ls())
library(settings)
reset(options)
graphics.off()

# Pacchetti
library(dplyr)
library(tidyr)
library(ggplot2)
library(lattice)
library(patchwork)
library(janitor)

library(nlme)       # lme, varIdent, VarCorr, ecc.
library(lme4)       # glmer

library(brms)       # modelli MCMC
library(posterior)  # Rhat/ESS, as_draws_*
library(bayesplot)  # grafici diagnostici
library(loo)        # LOO

options(contrasts = c("contr.sum", "contr.poly"))

# =============================================================================
# 1) IMPORT DATI E PREPARAZIONE
# =============================================================================

# --- 1.1 Import dataset ---
datanew <- read.csv("dataset_factorized_new.csv")
str(datanew)

# Controllo NA per colonna
apply(datanew, 2, FUN = function(x) any(is.na(x)))

# --- 1.2 Rinominare colonne “Curricular units …” ---
names(datanew) <- gsub("Curricular\\.units\\.1st\\.sem\\.\\.credited\\.",           "credited_1",     names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.1st\\.sem\\.\\.enrolled\\.",           "enrolled_1",     names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.1st\\.sem\\.\\.evaluations\\.",        "evaluations_1",  names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.1st\\.sem\\.\\.approved\\.",           "approved_1",     names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.1st\\.sem\\.\\.grade\\.",              "grade_1",        names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.1st\\.sem\\.\\.without\\.evaluations\\.","without_eval_1", names(datanew))

names(datanew) <- gsub("Curricular\\.units\\.2nd\\.sem\\.\\.credited\\.",           "credited_2",     names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.2nd\\.sem\\.\\.enrolled\\.",           "enrolled_2",     names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.2nd\\.sem\\.\\.evaluations\\.",        "evaluations_2",  names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.2nd\\.sem\\.\\.approved\\.",           "approved_2",     names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.2nd\\.sem\\.\\.grade\\.",              "grade_2",        names(datanew))
names(datanew) <- gsub("Curricular\\.units\\.2nd\\.sem\\.\\.without\\.evaluations\\.","without_eval_2", names(datanew))

str(datanew)

# (solo esplorativo)
plot(datanew$Age.at.enrollment, datanew$grade)

# --- 1.3 Ricostruzione Year da GDP ---
datanew$Year <- NA
datanew$Year[datanew$GDP ==  0.32] <- 2008
datanew$Year[datanew$GDP == -3.12] <- 2009
datanew$Year[datanew$GDP ==  1.74] <- 2010
datanew$Year[datanew$GDP == -1.70] <- 2011
datanew$Year[datanew$GDP == -4.06] <- 2012
datanew$Year[datanew$GDP == -0.92] <- 2013
datanew$Year[datanew$GDP ==  0.79] <- 2014
datanew$Year[datanew$GDP ==  1.79] <- 2015
datanew$Year[datanew$GDP ==  2.02] <- 2016
datanew$Year[datanew$GDP ==  3.51] <- 2017

# --- 1.4 Variabili derivate “success/ev_enr/efficiency” ---
datanew$success    <- datanew$approved_1 / datanew$enrolled_1
datanew$ev_enr     <- datanew$evaluations_1 / datanew$enrolled_1
datanew$efficiency <- datanew$approved_1 / datanew$evaluations_1

# --- 1.5 Filtri e binning ---

# 0) Elimina righe con NA in Father occupation
datanew <- datanew %>%
  filter(!is.na(Father.s.occupation))

# 1) Application.mode binning
datanew <- datanew %>%
  mutate(
    Application_mode_bin = case_when(
      Application.mode == "1st phase—general contingent" ~ "General contingent (1st phase)",
      Application.mode %in% c("2nd phase—general contingent", "3rd phase—general contingent") ~
        "General contingent (2nd/3rd phase)",

      Application.mode %in% c(
        "1st phase—special contingent (Madeira Island)",
        "1st phase—special contingent (Azores Island)"
      ) ~ "Special contingent (Islands)",

      Application.mode %in% c(
        "International student (bachelor)",
        "Change in institution/course (International)"
      ) ~ "International",

      Application.mode == "Over 23 years old" ~ "Over 23",

      Application.mode %in% c(
        "Short cycle diploma holders",
        "Technological specialization diploma holders"
      ) ~ "Post-secondary technical",

      Application.mode %in% c(
        "Transfer",
        "Change in course",
        "Change in institution/course"
      ) ~ "Transfer/Change",

      Application.mode %in% c(
        "Holders of other higher courses",
        "Ordinance No. 612/93",
        "Ordinance No. 854-B/99",
        "Ordinance No. 533-A/99, item b2) (Different Plan)",
        "Ordinance No. 533-A/99, item b3 (Other Institution)"
      ) ~ "Other special/legal routes",

      TRUE ~ "Other special/legal routes"
    )
  )

# 2) Nationality binning
datanew <- datanew %>%
  mutate(
    Nationality_bin = case_when(
      Nacionality == "Portuguese" ~ "Portuguese",
      Nacionality == "Brazilian" ~ "Brazil",
      Nacionality %in% c("Angolan","Mozambican","Cape Verdean","Santomean","Guinean") ~
        "PALOP/CPLP Africa",
      Nacionality %in% c(
        "Spanish","Italian","Dutch","German","Romanian","Lithuanian",
        "Ukrainian","Russian","Moldova (Republic of)","English","Turkish"
      ) ~ "Europe (non-PT)",
      Nacionality %in% c("Mexican","Colombian","Cuban") ~ "Americas (non-PT)",
      TRUE ~ "Other"
    )
  )

# 3) Previous qualification binning
datanew <- datanew %>%
  mutate(
    PrevQual_bin = case_when(
      Previous.qualification %in% c(
        "Basic education 2nd cycle (6th/7th/8th year) or equivalent"
      ) ~ "Up to 8th",

      Previous.qualification %in% c(
        "Basic education 3rd cycle (9th/10th/11th year) or equivalent",
        "10th year of schooling—not completed"
      ) ~ "Up to 9th",

      Previous.qualification %in% c(
        "10th year of schooling",
        "11th year of schooling—not completed"
      ) ~ "Up to 10th",

      Previous.qualification %in% c(
        "Other—11th year of schooling",
        "12th year of schooling—not completed"
      ) ~ "Up to 11th",

      Previous.qualification %in% c("Secondary education") ~ "Secondary complete",

      Previous.qualification %in% c(
        "Professional higher technical course",
        "Technological specialization course"
      ) ~ "Post-secondary technical",

      Previous.qualification %in% c("Frequency of higher education") ~ "Higher education (incomplete)",

      Previous.qualification %in% c(
        "Higher education—degree",
        "Higher education—degree (1st cycle)",
        "Higher education—bachelor’s degree",
        "Higher education—master’s degree",
        "Higher education—master’s degree (2nd cycle)",
        "Higher education—doctorate"
      ) ~ "Higher education (completed/postgrad)",

      TRUE ~ "Other"
    )
  )

# --- 1.6 Binning “coerente” (qualification -> years, occupation -> ISCO -> skill) ---
qualification_to_years <- function(x) {
  x <- ifelse(is.na(x), "", x)
  out <- rep(NA_real_, length(x))

  out[grepl("not completed", x, ignore.case = TRUE) & grepl("12th", x, ignore.case = TRUE)] <- 11
  out[grepl("not completed", x, ignore.case = TRUE) & grepl("11th", x, ignore.case = TRUE)] <- 10

  out[grepl("1st cycle", x, ignore.case = TRUE)] <- 5
  out[grepl("2nd cycle", x, ignore.case = TRUE) & grepl("Basic education|Basic Education", x, ignore.case = TRUE)] <- 8
  out[grepl("3rd cycle", x, ignore.case = TRUE) & grepl("Basic education|Basic Education", x, ignore.case = TRUE)] <- 11

  out[grepl("Secondary Education", x, ignore.case = TRUE)] <- 12
  out[grepl("Other.?—11th Year", x, ignore.case = TRUE)] <- 11

  out[grepl("General commerce course", x, ignore.case = TRUE)] <- 12
  out[grepl("General Course of Administration and Commerce", x, ignore.case = TRUE)] <- 12
  out[grepl("Supplementary Accounting and Administration", x, ignore.case = TRUE)] <- 12
  out[grepl("2nd cycle of the general high school course", x, ignore.case = TRUE)] <- 11

  out[grepl("Professional higher technical course", x, ignore.case = TRUE)] <- 14
  out[grepl("Technological specialization course", x, ignore.case = TRUE)] <- 13
  out[grepl("Specialized higher studies course", x, ignore.case = TRUE)] <- 14

  # "bachelor" va dopo "degree", altrimenti il 15 viene sovrascritto dal 16
  out[grepl("Higher Education.*degree", x, ignore.case = TRUE)] <- 16
  out[grepl("Higher Education.*bachelor", x, ignore.case = TRUE)] <- 15
  out[grepl("Higher Education.*master", x, ignore.case = TRUE)] <- 18
  out[grepl("Higher Education.*doctorate", x, ignore.case = TRUE)] <- 21

  out
}

bin_edu_from_years <- function(years) {
  dplyr::case_when(
    is.na(years) ~ NA_character_,
    years <= 8   ~ "Basic (≤8th)",
    years <= 11  ~ "Basic/Lower sec (9–11th)",
    years == 12  ~ "Secondary complete (12th)",
    years <= 14  ~ "Post-sec technical (13–14)",
    years >= 15  ~ "Higher education (≥15)"
  )
}

datanew <- datanew %>%
  mutate(
    mother_school_years = qualification_to_years(Mother.s.qualification),
    father_school_years = qualification_to_years(Father.s.qualification),
    MotherQual_bin = bin_edu_from_years(mother_school_years),
    FatherQual_bin = bin_edu_from_years(father_school_years)
  )

occupation_to_isco_major <- function(x) {
  vals <- ifelse(is.na(x), "", x)
  out  <- rep(NA_integer_, length(vals))

  out[grepl("Armed Forces", vals, ignore.case = TRUE)] <- 0
  out[grepl("Directors|Executive Managers|Legislative Power", vals, ignore.case = TRUE)] <- 1
  out[grepl("Specialists in Intellectual and Scientific Activities", vals, ignore.case = TRUE)] <- 2
  out[grepl("Technicians|Intermediate Level Technicians", vals, ignore.case = TRUE)] <- 3
  out[grepl("Administrative staff|clerical", vals, ignore.case = TRUE)] <- 4
  out[grepl("Personal Services|Security and Safety|Sellers|sales", vals, ignore.case = TRUE)] <- 5
  out[grepl("Farmers and Skilled Workers in Agriculture|Fisheries|Forestry|agriculture", vals, ignore.case = TRUE)] <- 6
  out[grepl("Skilled Workers in Industry|Construction|Craftsmen|craft", vals, ignore.case = TRUE)] <- 7
  out[grepl("Machine Operators|Assembly Workers|operators", vals, ignore.case = TRUE)] <- 8
  out[grepl("Unskilled Workers", vals, ignore.case = TRUE)] <- 9

  # Studente escluso
  out[grepl("^Student$", trimws(vals), ignore.case = TRUE)] <- NA_integer_

  out
}

isco_to_skill_score <- function(isco_vec) {
  out <- rep(NA_real_, length(isco_vec))
  out[isco_vec %in% c(1, 2)] <- 4
  out[isco_vec %in% c(3, 0)] <- 3
  out[isco_vec %in% c(4, 5, 6, 7, 8)] <- 2
  out[isco_vec %in% c(9)] <- 1
  out
}

bin_occ_from_skill <- function(x) {
  raw  <- trimws(ifelse(is.na(x), "", x))
  isco <- occupation_to_isco_major(raw)
  skill <- isco_to_skill_score(isco)

  out <- rep(NA_character_, length(raw))

  # se c'è un'occupation non vuota ma non mappabile -> "other"
  out[raw != "" & is.na(skill)] <- "other"

  out[skill == 1] <- "low"
  out[skill == 2] <- "medium"
  out[skill %in% c(3,4)] <- "high"

  factor(out, levels = c("low","medium","high","other"))
}

datanew <- datanew %>%
  mutate(
    MotherOcc_bin = bin_occ_from_skill(Mother.s.occupation),
    FatherOcc_bin = bin_occ_from_skill(Father.s.occupation)
  )

# Controlli rapidi
table(datanew$MotherOcc_bin, useNA = "ifany")
table(datanew$FatherOcc_bin, useNA = "ifany")

# --- 1.7 Correzione voti (0 -> NA quando non ci sono esami) + fails ---
datanew$grade_1_use <- datanew$grade_1
datanew$grade_2_use <- datanew$grade_2

datanew$grade_1_use[
  (datanew$enrolled_1 == 0 | datanew$evaluations_1 == 0) & datanew$grade_1 == 0
] <- NA

datanew$grade_2_use[
  (datanew$enrolled_2 == 0 | datanew$evaluations_2 == 0) & datanew$grade_2 == 0
] <- NA

datanew$fails_1 <- datanew$evaluations_1 - datanew$approved_1
datanew$fails_2 <- datanew$evaluations_2 - datanew$approved_2


# =============================================================================
# 1.8 Dataset unico df2 + feature engineering
# =============================================================================

safe_scale <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  as.numeric((x - mean(x, na.rm = TRUE)) / s)
}

df2 <- datanew %>% clean_names()

# Colonne minime richieste
needed_raw <- c(
  "grade_1","grade_2","enrolled_1","enrolled_2",
  "approved_1","evaluations_1","without_eval_1",
  "marital_status","course","prev_qual_bin",
  "debtor","gender","year",
  "mother_occ_bin","father_occ_bin",
  "age_at_enrollment"
)

missing_raw <- setdiff(needed_raw, names(df2))
if (length(missing_raw) > 0) {
  stop("Mancano queste colonne in datanew (dopo clean_names): ",
       paste(missing_raw, collapse = ", "))
}

# forza livelli occupation BIN (low/medium/high/other) + elimina father_occ_bin NA
df2 <- df2 %>%
  mutate(
    mother_occ_bin = factor(mother_occ_bin, levels = c("low","medium","high","other")),
    father_occ_bin = factor(father_occ_bin, levels = c("low","medium","high","other"))
  ) %>%
  filter(!is.na(father_occ_bin))

# fattori usati nei modelli
df2 <- df2 %>%
  mutate(across(
    c(marital_status, course, prev_qual_bin, debtor, gender, year,
      mother_occ_bin, father_occ_bin),
    as.factor
  ))

# feature engineering + scaling
df2 <- df2 %>%
  mutate(
    grade_1_clean = if_else(enrolled_1 == 0, NA_real_, grade_1),
    grade_2_clean = if_else(enrolled_2 == 0, NA_real_, grade_2),

    pass1 = if_else(!is.na(grade_1_clean), as.integer(grade_1_clean >= 10), NA_integer_),
    pass2 = if_else(!is.na(grade_2_clean), as.integer(grade_2_clean >= 10), NA_integer_),

    g1_status = case_when(
      is.na(grade_1_clean) ~ "no_grade1",
      pass1 == 0L          ~ "fail1",
      pass1 == 1L          ~ "pass1"
    ) %>% factor(levels = c("no_grade1","fail1","pass1")),

    g1_pos = if_else(!is.na(grade_1_clean) & pass1 == 1L, grade_1_clean - 10, 0),

    efficiency_1 = if_else(evaluations_1 > 0, approved_1 / evaluations_1, 0),
    efficiency_1 = pmin(pmax(efficiency_1, 0), 1),

    without_eval_1_s    = as.numeric(scale(log1p(without_eval_1))),
    efficiency_1_s      = as.numeric(scale(efficiency_1)),
    g1_pos_s            = safe_scale(g1_pos),
    age_at_enrollment_s = safe_scale(age_at_enrollment)
  )

# =============================================================================
# 1.9 Dataset specifici per modelli (df_logit, df_pass)
# =============================================================================

# --- df_logit: usato per logit (sia non-MCMC che MCMC) ---
df_logit <- df2 %>%
  filter(!is.na(pass2)) %>%
  filter(complete.cases(
    marital_status, prev_qual_bin, debtor, gender, year,
    without_eval_1_s, efficiency_1_s, g1_status,
    course
  ))

# --- df_pass: usato per modelli sul voto (solo promossi al sem2) ---
df_pass <- df2 %>%
  filter(pass2 == 1L, !is.na(grade_2_clean)) %>%
  mutate(g2_0 = grade_2_clean - 10) %>%
  filter(complete.cases(
    g2_0, marital_status, prev_qual_bin, debtor, gender, year,
    without_eval_1_s, efficiency_1_s, g1_status, g1_pos_s,
    age_at_enrollment, course
  ))

# Tipi delle variabili
df_pass$course <- factor(df_pass$course)


# =============================================================================
# 2) MODELLI NON-MCMC
# =============================================================================

# -----------------------------------------------------------------------------
# 2A) Logit con random intercept (glmer)
# -----------------------------------------------------------------------------

# glmer accetta response 0/1 numerica o factor; manteniamo 0/1 numerico
df_logit <- df_logit %>% mutate(pass2 = as.numeric(pass2))

fit_pass2_glmer <- glmer(
  pass2 ~ debtor + gender + efficiency_1_s + g1_status + (1 | course),
  family  = binomial(link = "logit"),
  data    = df_logit,
  control = glmerControl(optimizer = "bobyqa",
                         optCtrl = list(maxfun = 2e5))
)

summary(fit_pass2_glmer)

# Odds Ratios (Wald CI): beta ± 1.96*SE
coefs <- summary(fit_pass2_glmer)$coefficients
beta  <- coefs[, "Estimate"]
se    <- coefs[, "Std. Error"]

OR      <- exp(beta)
OR_low  <- exp(beta - 1.96 * se)
OR_high <- exp(beta + 1.96 * se)

OR_tab <- data.frame(
  term    = rownames(coefs),
  beta    = beta,
  se      = se,
  OR      = OR,
  OR_low  = OR_low,
  OR_high = OR_high,
  row.names = NULL
)
print(OR_tab)

# Diagnosi rapide (non-MCMC)
# - convergenza / singularità (se NULL nessun messaggio)
isSingular(fit_pass2_glmer, tol = 1e-4)
fit_pass2_glmer@optinfo$conv$lme4$messages

# - residui Pearson vs fitted
plot(fitted(fit_pass2_glmer), resid(fit_pass2_glmer, type = "pearson"),
     xlab = "Fitted", ylab = "Pearson residuals")
abline(h = 0, lty = 2)

# - random effects (BLUPs) e loro var-cov (D)
re_pass2_glmer <- ranef(fit_pass2_glmer)$course  # random intercept per course
head(re_pass2_glmer)

D_course_pass2_glmer <- as.matrix(VarCorr(fit_pass2_glmer)$course)
D_course_pass2_glmer

# -----------------------------------------------------------------------------
# 2B) LMM su g2_0 (lme) + eteroschedasticità per course (varIdent)
# -----------------------------------------------------------------------------

ctrl <- lmeControl(
  maxIter   = 200,
  msMaxIter = 200,
  niterEM   = 50,
  msVerbose = TRUE,
  opt       = "nlminb"
)

fit_g2_lme <- lme(
  fixed   = g2_0 ~ marital_status + prev_qual_bin + debtor + gender + year +
    without_eval_1_s + efficiency_1_s +
    g1_status + g1_pos_s,
  random  = ~ age_at_enrollment | course,
  weights = varIdent(form = ~ 1 | course),
  data    = df_pass,
  method  = "REML",
  control = ctrl
)

summary(fit_g2_lme)
VarCorr(fit_g2_lme)

# ------------------------
# Diagnostica LMM (standard)
# ------------------------

# Residui vs fitted (pearsonized)
plot(fit_g2_lme, resid(., type = "p") ~ fitted(.), abline = 0)

# QQ-plot residui
qqnorm(resid(fit_g2_lme, type = "p"))
qqline(resid(fit_g2_lme, type = "p"))

# Residui per gruppo
plot(resid(fit_g2_lme, type = "p") ~ df_pass$course, xlab = "course", ylab = "Pearson residuals")
abline(h = 0, lty = 2)

# Esplorativo per course
bwplot(df_pass$g2_0 ~ as.factor(df_pass$age_at_enrollment) | df_pass$course)

# ------------------------
# Estrazione matrici:
#   - matrice varianza residui (R) se c'è eteroschedasticità (varIdent)
#   - matrice var-cov random effects (D)
# ------------------------

# (1) Random effects covariance matrix D (a livello course)
# pdMatrix() è relativa a sigma^2, quindi va moltiplicata (coincide con VarCorr)
D_course_lme <- as.matrix(nlme::pdMatrix(fit_g2_lme$modelStruct$reStruct$course)) * fit_g2_lme$sigma^2
D_course_lme

# (2) Residual variance per osservazione con varIdent
#     varWeights() restituisce i pesi osservazione-specifici.
#     Con pesi interpretati come ~ 1/sd_i, Var(e_i) = sigma^2 / w_i^2.
w_i <- nlme::varWeights(fit_g2_lme$modelStruct$varStruct)
# lme ordina i pesi per course: qui si riportano nell'ordine di df_pass
w_i <- w_i[order(order(df_pass$course))]
res_var_i <- (fit_g2_lme$sigma^2) / (w_i^2)

# Matrice R (diagonale) – ATTENZIONE: può essere grande (n x n)
R_lme <- diag(res_var_i)
dim(R_lme)

# Varianza “tipica” per course:
res_var_by_course <- tapply(res_var_i, df_pass$course, mean)
print(res_var_by_course)

# (Opzionale) BLUPs random effects per course
re_lme <- nlme::ranef(fit_g2_lme)
head(re_lme)


# =============================================================================
# 3) MODELLI MCMC (brms) + DIAGNOSTICA
# =============================================================================

# -----------------------------------------------------------------------------
# 3A) Logit MCMC (brms), stesso modello del glmer
# -----------------------------------------------------------------------------

pri_logit <- c(
  prior(normal(0, 1), class = "b"),
  prior(student_t(3, 0, 2.5), class = "Intercept"),
  prior(exponential(2), class = "sd")
)
# Nota: questi prior sono definiti ma non passati a brm(), che usa i suoi valori di default.

fit_pass2 <- brm(
  pass2 ~ debtor + gender + efficiency_1_s + g1_status + (1 | course),
  data = df_logit,
  family = bernoulli(link = "logit"),
  save_pars = save_pars(all = TRUE),
  chains = 4, iter = 4000, warmup = 2000, cores = 4,
  control = list(adapt_delta = 0.99, max_treedepth = 15),
  seed = 123
)

print(summary(fit_pass2), digits = 2)

# (opzionale) Odds Ratios (da posteriori)
fe_logit <- fixef(fit_pass2)
OR <- exp(fe_logit[, "Estimate"])
OR_CI <- exp(fe_logit[, c("Q2.5","Q97.5")])
print(cbind(fe_logit, OR = OR, OR_low = OR_CI[,1], OR_high = OR_CI[,2]))


# -----------------------------------------------------------------------------
# 3B) Truncated normal MCMC (brms): voto tra promossi (pass2 == 1)
# -----------------------------------------------------------------------------

# Standardizzazione age
df_pass <- df_pass %>%
  mutate(
    age_at_enrollment = age_at_enrollment,
    age_at_enrollment_s = as.numeric(scale(age_at_enrollment))
  ) %>%
  filter(!is.na(age_at_enrollment_s))

# Oggetti di supporto
m_g2   <- mean(df_pass$g2_0, na.rm = TRUE)
sd_g2  <- sd(df_pass$g2_0,  na.rm = TRUE)
lsd_g2 <- log(sd_g2 + 1e-6)

df_pass$course <- factor(df_pass$course)
df_pass$age_at_enrollment_s <- as.numeric(scale(df_pass$age_at_enrollment))

bf_sigma_pool <- bf(
  g2_0 | trunc(lb = 0) ~ marital_status + prev_qual_bin + debtor + gender + year +
    without_eval_1_s + efficiency_1_s + g1_status + g1_pos_s +
    age_at_enrollment_s +
    (1 + age_at_enrollment_s | course),
  sigma ~ 1 + (1 | course)
)

pri_sigma_pool <- c(
  set_prior("normal(0, 1)", class = "b"),
  set_prior(sprintf("normal(%f, 1.5)", mean(df_pass$g2_0, na.rm = TRUE)), class = "Intercept"),
  set_prior("exponential(2)", class = "sd"),
  set_prior("lkj(2)", class = "cor"),
  set_prior(sprintf("normal(%f, 0.5)", log(sd(df_pass$g2_0, na.rm = TRUE) + 1e-6)),
            class = "Intercept", dpar = "sigma"),
  set_prior("exponential(2)", class = "sd", dpar = "sigma", group = "course")
)

fit_trunc2 <- brm(
  bf_sigma_pool, data = df_pass, family = gaussian(),
  prior = pri_sigma_pool,
  chains = 4, iter = 4000, warmup = 2000, cores = 4,
  control = list(adapt_delta = 0.995, max_treedepth = 15),
  seed = 123,
  save_pars = save_pars(all = TRUE)  
)

print(summary(fit_trunc2), digits = 2)

# -----------------------------------------------------------------------------
# 3C) CHECK RAPIDI (trunc model): Var/Corr random effects + matrice eteroschedasticità
#      + ICC
# -----------------------------------------------------------------------------

# --- 1) Var/Corr dei random effects (posterior mean, così hai una "matrice" unica)
vc <- VarCorr(fit_trunc2)

if ("course" %in% names(vc)) {
  cor_course <- vc$course$cor
  cov_course <- vc$course$cov
  
  # VarCorr() dà un array (K x statistiche x K) già riassunto sulle draws: si prende "Estimate"
  cor_course_mean <- if (length(dim(cor_course)) == 3) cor_course[, "Estimate", ] else cor_course
  cov_course_mean <- if (length(dim(cov_course)) == 3) cov_course[, "Estimate", ] else cov_course
  
  cat("\n[Random effects - course] Correlation matrix (posterior mean):\n")
  print(cor_course_mean)
  
  cat("\n[Random effects - course] Covariance matrix (posterior mean):\n")
  print(cov_course_mean)
}

# --- 2) Matrice dell'eteroschedasticità (R): diagonale con varianza residua per osservazione
#     Funziona sia con sigma costante sia con sigma modellata (sigma ~ ...).
sigma_draws <- posterior_linpred(fit_trunc2, dpar = "sigma", transform = TRUE)  # draws x N
sigma_hat   <- apply(sigma_draws, 2, mean)                                      # posterior mean per obs
R_hat       <- diag(as.numeric(sigma_hat^2))                                    # matrice NxN

cat("\n[Residuals] Summary sigma_hat (posterior mean per osservazione):\n")
print(summary(sigma_hat))

# (opzionale) Variazione per course (se course è nel model.frame)
mf <- tryCatch(model.frame(fit_trunc2), error = function(e) NULL)
if (!is.null(mf) && "course" %in% names(mf)) {
  tmp <- data.frame(course = mf$course, sigma_hat = sigma_hat)
  cat("\n[Residuals] Mean sigma_hat by course:\n")
  print(aggregate(sigma_hat ~ course, data = tmp, FUN = mean))
}

# --- 3) Check rapido ICC ---
draws_tr   <- as_draws_df(fit_trunc2)
var_course <- draws_tr$sd_course__Intercept^2
draws_tr   <- as_draws_df(fit_trunc2)
var_course <- draws_tr$sd_course__Intercept^2

# --- Residual variance per draw (robusto) ---
if ("sigma" %in% names(draws_tr)) {
  # Caso Gaussian classico: sigma è un parametro scalare
  var_resid_draw <- draws_tr$sigma^2
  
} else {
  # Caso sigma modellata/eteroschedastica (sigma ~ ...)
  sigma_lp <- tryCatch(
    posterior_linpred(fit_trunc2, dpar = "sigma", transform = TRUE),  # draws x N
    error = function(e) NULL
  )
  
  if (!is.null(sigma_lp)) {
    # Residual variance "media" per draw (un numero per draw)
    var_resid_draw <- rowMeans(sigma_lp^2)
    
  } else {
    # Fallback: modelli senza sigma (es. Bernoulli-logit) -> varianza residua latente
    var_resid_draw <- rep((pi^2) / 3, length(var_course))
  }
}

icc <- var_course / (var_course + var_resid_draw)

print(quantile(icc, c(.025, .5, .975)))
print(mean(icc))


# =============================================================================
# 3D) DIAGNOSTICA brms
# =============================================================================

# -------- helper: riassunto MCMC (Rhat/ESS) -------
summarise_mcmc <- function(fit) {
  dr <- posterior::as_draws_array(fit)
  s  <- posterior::summarise_draws(dr, "rhat", "ess_bulk", "ess_tail")
  nd <- posterior::ndraws(dr)

  list(
    max_rhat = max(s$rhat, na.rm = TRUE),
    min_ess_bulk = min(s$ess_bulk, na.rm = TRUE),
    min_ess_tail = min(s$ess_tail, na.rm = TRUE),
    min_bulk_ratio = min(s$ess_bulk / nd, na.rm = TRUE),
    min_tail_ratio = min(s$ess_tail / nd, na.rm = TRUE)
  )
}

# -------- helper: diagnostica HMC (rstan/cmdstanr) + conteggi divergences/treedepth -------
hmc_diagnostics <- function(fit) {
  cat("\n[HMC] Diagnostica NUTS\n")

  # cmdstanr
  if (!is.null(fit$fit) && any(class(fit$fit) %in% c("CmdStanMCMC","CmdStanVB","CmdStanGQ"))) {
    print(fit$fit$cmdstan_diagnose())
  }

  # rstan
  if (requireNamespace("rstan", quietly = TRUE) && inherits(fit$fit, "stanfit")) {
    rstan::check_hmc_diagnostics(fit$fit)
  }

  # divergences / treedepth (via nuts_params)
  np <- tryCatch(brms::nuts_params(fit), error = function(e) NULL)
  if (!is.null(np)) {
    div_n <- sum(np$Parameter == "divergent__" & np$Value == 1)
    td_n  <- sum(np$Parameter == "treedepth__"  & np$Value >= 15)
    cat("  Divergences:", div_n, "\n  Treedepth hits (>=15):", td_n, "\n")
  } else {
    cat("  (nuts_params non disponibile per questo backend/oggetto)\n")
  }

  invisible(NULL)
}

# -------- helper: PPC (adatti ai due modelli) -------
ppc_diagnostics <- function(fit, type) {
  cat("\n[PPC] ", type, "\n", sep = "")

  if (type == "bernoulli") {
    print(pp_check(fit, type = "bars", ndraws = 200))
    print(pp_check(fit, type = "stat", stat = "mean", ndraws = 200))
    print(pp_check(fit, type = "stat", stat = "sd",   ndraws = 200))
  }

  if (type == "trunc_gaussian") {
    print(pp_check(fit, type = "dens_overlay", ndraws = 200))
    print(pp_check(fit, type = "ecdf_overlay", ndraws = 200))
    print(pp_check(fit, type = "hist",        ndraws = 200))
    print(pp_check(fit, type = "stat", stat = "mean", ndraws = 200))
    print(pp_check(fit, type = "stat", stat = "sd",   ndraws = 200))

    # PPC grouped by course (se fattibile)
    df_fit <- fit$data
    if (!is.null(df_fit) && all(c("course") %in% names(df_fit))) {
      df_fit$course <- factor(df_fit$course)
      keep <- head(levels(df_fit$course), 8)  # evita grafici ingestibili
      df_sub <- df_fit[df_fit$course %in% keep, ]
      yrep <- posterior_predict(fit, newdata = df_sub, ndraws = 100)

      # il nome della risposta si legge dalla formula
      rv <- all.vars(formula(fit)$formula)[1]
      p <- bayesplot::ppc_dens_overlay_grouped(
        y     = df_sub[[rv[1]]],
        yrep  = yrep,
        group = df_sub$course
      )
      print(p)
    }
  }

  invisible(NULL)
}

# -------- helper: LOO robusto (prima base, poi eventualmente moment match) -------
loo_diagnostics_safe <- function(fit, name, try_moment_match = TRUE) {
  cat("\n[LOO] ", name, "\n", sep = "")

  loo_base <- tryCatch(
    loo::loo(fit, moment_match = FALSE),
    error = function(e) e
  )

  if (inherits(loo_base, "error")) {
    cat("  LOO base FALLITA: ", conditionMessage(loo_base), "\n", sep = "")
    cat("  -> non blocco la diagnostica. (Alternativa: K-fold o rifit con save_pars)\n")
    return(invisible(NULL))
  }

  print(loo_base)
  print(loo::pareto_k_table(loo_base))

  if (isTRUE(try_moment_match)) {
    k_vals <- loo::pareto_k_values(loo_base)
    if (any(k_vals > 0.7, na.rm = TRUE)) {
      cat("  Pareto-k > 0.7 -> provo moment_match...\n")
      loo_mm <- tryCatch(
        loo::loo(fit, moment_match = TRUE),
        error = function(e) e
      )

      if (inherits(loo_mm, "error")) {
        cat("  moment_match FALLITO: ", conditionMessage(loo_mm), "\n", sep = "")
        return(invisible(loo_base))
      } else {
        cat("  moment_match OK.\n")
        print(loo_mm)
        print(loo::pareto_k_table(loo_mm))
        return(invisible(loo_mm))
      }
    }
  }

  invisible(loo_base)
}

# -------- funzione unica: diagnostica più modelli -------
diagnose_brms_models <- function(fits, ppc_types,
                                do_loo = TRUE, do_trace = TRUE, try_moment_match = TRUE) {
  stopifnot(length(fits) == length(ppc_types))

  nms <- names(fits)
  if (is.null(nms)) nms <- paste0("model_", seq_along(fits))

  loo_out <- list()

  for (i in seq_along(fits)) {
    fit <- fits[[i]]
    nm  <- nms[i]

    cat("\n============================================================\n")
    cat("DIAGNOSTICA:", nm, "\n")
    cat("============================================================\n")

    # (1) MCMC summary
    m <- summarise_mcmc(fit)
    cat("\n[MCMC] max Rhat:", round(m$max_rhat, 6),
        "| min ESS bulk:", round(m$min_ess_bulk),
        "| min ESS tail:", round(m$min_ess_tail),
        "| min bulk ESS ratio:", round(m$min_bulk_ratio, 3),
        "| min tail ESS ratio:", round(m$min_tail_ratio, 3), "\n")

    # (2) Trace/Rank plots (campione parametri)
    if (isTRUE(do_trace)) {
      cat("\n[PLOT] Trace + Rank plots (campione parametri)\n")
      vars <- brms::variables(fit)

      pick <- unique(c(
        grep("^b_Intercept$", vars, value = TRUE),
        grep("^sd_", vars, value = TRUE)[1],
        grep("^sigma$", vars, value = TRUE)[1],
        grep("^b_efficiency_1_s$", vars, value = TRUE),
        grep("^b_g1_pos_s$", vars, value = TRUE)
      ))
      pick <- pick[!is.na(pick)]

      if (length(pick) > 0) {
        print(brms::mcmc_plot(fit, type = "trace",     variable = pick))
        print(brms::mcmc_plot(fit, type = "rank_hist", variable = pick))
      } else {
        cat("  (Nessun parametro standard trovato da plottare automaticamente.)\n")
      }

      # trace mirati su parametri random/sigma se presenti
      extra <- c(
        "sd_course__Intercept",
        "sd_course__age_at_enrollment_s",
        "cor_course__Intercept__age_at_enrollment_s",
        "b_sigma_Intercept"
      )
      extra <- intersect(extra, vars)
      if (length(extra) > 0) {
        print(plot(fit, pars = extra))
      }

      # sd del random effect su sigma per course (se esiste)
      sigma_sd <- grep("^sd_.*__sigma_Intercept$", vars, value = TRUE)
      if (length(sigma_sd) > 0) {
        print(plot(fit, pars = sigma_sd))
      }
    }

    # (3) HMC diagnostics (+ divergences/treedepth)
    hmc_diagnostics(fit)

    # (4) PPC
    ppc_diagnostics(fit, ppc_types[[i]])

    # (5) LOO (safe)
    if (isTRUE(do_loo)) {
      loo_out[[nm]] <- loo_diagnostics_safe(fit, nm, try_moment_match = try_moment_match)
    }
  }

  invisible(loo_out)
}

# -----------------------------------------------------------------------------
# 3E) ESECUZIONE diagnostica su tutti i fit MCMC disponibili
# -----------------------------------------------------------------------------

fits <- list(
  pass2_logit_mcmc = fit_pass2,
  g2_trunc_mcmc    = fit_trunc2
)

ppc_types <- list(
  "bernoulli",
  "trunc_gaussian"
)

# Include fit_trunc_agehet_pool, se esiste
if (exists("fit_trunc_agehet_pool")) {
  fits$g2_trunc_agehet_pool <- fit_trunc_agehet_pool
  ppc_types <- c(ppc_types, "trunc_gaussian")
}

loo_results <- diagnose_brms_models(
  fits = fits,
  ppc_types = ppc_types,
  do_loo = TRUE,
  do_trace = TRUE,
  try_moment_match = TRUE
)

# -----------------------------------------------------------------------------
# 3F) (Opzionale) Approfondimento su fit_trunc_agehet_pool
#     (eseguito solo se l'oggetto esiste)
# -----------------------------------------------------------------------------

if (exists("fit_trunc_agehet_pool")) {

  # Sintesi
  print(summary(fit_trunc_agehet_pool), digits = 2)

  # Diagnostica HMC completa (rstan)
  if (requireNamespace("rstan", quietly = TRUE) && inherits(fit_trunc_agehet_pool$fit, "stanfit")) {
    rstan::check_hmc_diagnostics(fit_trunc_agehet_pool$fit)
  }

  # Lista parametri disponibili
  head(parnames(fit_trunc_agehet_pool), 50)

  # Trace plot: random effects della media
  pars_mean <- c(
    "sd_course__Intercept",
    "sd_course__age_at_enrollment_s",
    "cor_course__Intercept__age_at_enrollment_s"
  )
  plot(fit_trunc_agehet_pool, pars = pars_mean)

  # Trace plot: sigma
  plot(fit_trunc_agehet_pool, pars = "b_sigma_Intercept")

  allp <- parnames(fit_trunc_agehet_pool)
  sigma_sd <- grep("^sd_.*__sigma_Intercept$", allp, value = TRUE)
  sigma_sd
  plot(fit_trunc_agehet_pool, pars = sigma_sd)

  # PPC extra
  pp_check(fit_trunc_agehet_pool, type = "dens_overlay", ndraws = 200)
  pp_check(fit_trunc_agehet_pool, type = "hist",        ndraws = 200)
  pp_check(fit_trunc_agehet_pool, type = "scatter_avg", ndraws = 200)

  df_fit <- fit_trunc_agehet_pool$data
  df_fit$course <- factor(df_fit$course)

  keep <- levels(df_fit$course)
  df_sub <- df_fit[df_fit$course %in% keep, ]

  yrep <- posterior_predict(fit_trunc_agehet_pool, newdata = df_sub, ndraws = 100)

  bayesplot::ppc_dens_overlay_grouped(
    y     = df_sub$g2_0,
    yrep  = yrep,
    group = df_sub$course
  )

  loo_pool <- loo(fit_trunc_agehet_pool, moment_match = TRUE)
  loo::pareto_k_table(loo_pool)
  plot(loo_pool)
}

# =============================================================================
# 4) FINAL: ENRICHED DIMENSIONS PCA → PC1 (ECON) & PC2 (CULT) + JITTER
# =============================================================================
#
# STRATEGIA ANTI-GRANULARITÀ: 
# Invece di usare solo variabili discrete (titoli di studio/occupazioni), 
# arricchiamo i due pilastri con variabili continue per creare uno spazio fluido.
#
# PILASTRO 1 (ECONOMIC): HISEI + Unemployment Rate (Contesto macroeconomico)
# PILASTRO 2 (CULTURAL): PARED + Age at enrollment (Maturità/Traiettoria)
#
# RATIONALE: 
# L'aggiunta di variabili con molti valori unici (Age, Unemployment) garantisce 
# una superficie di Kriging liscia, evitando l'effetto "a gradini".
#
###############################################################################

cat("\n")
cat(rep("=", 80), "\n", sep = "")
cat("BLOCK 4 FINAL: ENRICHED PCA (ECON VS CULT) + SMOOTHING\n")
cat("            (Resolution for Convergence & Granularity)\n")
cat(rep("=", 80), "\n\n", sep = "")

# Packages
library(dplyr)
library(ggplot2)
library(psych)
library(sp)
library(gstat)
library(hexbin)

# Helper Normalizzazione
normalize <- function(x) {
  x_clean <- x[!is.na(x)]
  if(length(x_clean) == 0) return(rep(NA_real_, length(x)))
  (x - min(x_clean)) / (max(x_clean) - min(x_clean)) * 100
}

# =============================================================================
# 4.1) ISEI & 4.2) EDUYRS MAPPING
# =============================================================================
cat("Step 1 & 2: Mapping ISEI and EDUYRS...\n")
isei_map <- read.csv("occupation_isei_mapping.csv", stringsAsFactors = FALSE)
map_occupation_to_isei <- function(occ_vector, isei_lookup) {
  occ_clean <- trimws(as.character(occ_vector)); occ_clean[is.na(occ_clean)] <- ""
  lookup <- setNames(isei_lookup$ISEI_08, tolower(trimws(isei_lookup$Occupation)))
  as.numeric(lookup[tolower(occ_clean)])
}
datanew$Mother_ISEI <- map_occupation_to_isei(datanew$Mother.s.occupation, isei_map)
datanew$Father_ISEI <- map_occupation_to_isei(datanew$Father.s.occupation, isei_map)
datanew$Mother_EDUYRS <- datanew$mother_school_years
datanew$Father_EDUYRS <- datanew$father_school_years
# Nel dataset bachelor’s e master’s hanno l'apostrofo tipografico
datanew$Mother_EDUYRS_v2 <- case_when(
  datanew$Mother.s.qualification == "Cannot read or write" ~ 0,
  datanew$Mother.s.qualification == "Can read without having a 4th year of schooling" ~ 2,
  datanew$Mother.s.qualification == "Basic education 1st cycle (4th/5th year) or equivalent" ~ 4,
  datanew$Mother.s.qualification %in% c("7th Year (Old)", "7th year of schooling") ~ 7,
  datanew$Mother.s.qualification %in% c("Basic Education 2nd Cycle (6th/7th/8th Year) or equivalent", "8th year of schooling",
    "9th Year of Schooling—not completed") ~ 8,
  datanew$Mother.s.qualification == "Basic Education 3rd Cycle (9th/10th/11th Year) or Equivalent"~ 9,
  datanew$Mother.s.qualification %in% c("10th Year of Schooling", "11th Year of Schooling—not completed") ~ 10,
  datanew$Mother.s.qualification %in% c("Other—11th Year of Schooling", "12th Year of Schooling—not completed",
    "Complementary High School Course—not concluded") ~ 11,
  datanew$Mother.s.qualification %in% c("Secondary Education—12th Year of Schooling or Equivalent",
    "Complementary High School Course", "2nd year complementary high school course",
    "2nd cycle of the general high school course", "General commerce course",
    "General Course of Administration and Commerce", "Supplementary Accounting and Administration",
    "Technical-professional course") ~ 12,
  datanew$Mother.s.qualification %in% c("Technological specialization course", "Frequency of Higher Education") ~ 13,
  datanew$Mother.s.qualification %in% c("Professional higher technical course", "Specialized higher studies course") ~ 14,
  datanew$Mother.s.qualification %in% c("Higher education—degree (1st cycle)", "Higher Education—bachelor’s degree", "Higher Education—degree") ~ 15,
  datanew$Mother.s.qualification %in% c("Higher Education—master’s degree (2nd cycle)", "Higher Education—master’s degree") ~ 17,
  datanew$Mother.s.qualification %in% c("Higher Education—doctorate (3rd cycle)", "Higher Education—doctorate") ~ 20,
  TRUE ~ NA_real_
)
datanew$Father_EDUYRS_v2 <- case_when(
  datanew$Father.s.qualification == "Cannot read or write" ~ 0,
  datanew$Father.s.qualification == "Can read without having a 4th year of schooling" ~ 2,
  datanew$Father.s.qualification == "Basic education 1st cycle (4th/5th year) or equivalent" ~ 4,
  datanew$Father.s.qualification %in% c("7th Year (Old)", "7th year of schooling") ~ 7,
  datanew$Father.s.qualification %in% c("Basic Education 2nd Cycle (6th/7th/8th Year) or equivalent", "8th year of schooling",
    "9th Year of Schooling—not completed") ~ 8,
  datanew$Father.s.qualification == "Basic Education 3rd Cycle (9th/10th/11th Year) or Equivalent"~ 9,
  datanew$Father.s.qualification %in% c("10th Year of Schooling", "11th Year of Schooling—not completed") ~ 10,
  datanew$Father.s.qualification %in% c("Other—11th Year of Schooling", "12th Year of Schooling—not completed",
    "Complementary High School Course—not concluded") ~ 11,
  datanew$Father.s.qualification %in% c("Secondary Education—12th Year of Schooling or Equivalent",
    "Complementary High School Course", "2nd year complementary high school course",
    "2nd cycle of the general high school course", "General commerce course",
    "General Course of Administration and Commerce", "Supplementary Accounting and Administration",
    "Technical-professional course") ~ 12,
  datanew$Father.s.qualification %in% c("Technological specialization course", "Frequency of Higher Education") ~ 13,
  datanew$Father.s.qualification %in% c("Professional higher technical course", "Specialized higher studies course") ~ 14,
  datanew$Father.s.qualification %in% c("Higher education—degree (1st cycle)", "Higher Education—bachelor’s degree", "Higher Education—degree") ~ 15,
  datanew$Father.s.qualification %in% c("Higher Education—master’s degree (2nd cycle)", "Higher Education—master’s degree") ~ 17,
  datanew$Father.s.qualification %in% c("Higher Education—doctorate (3rd cycle)", "Higher Education—doctorate") ~ 20,
  TRUE ~ NA_real_
)
# =============================================================================
# 4.3) ENRICHED DIMENSIONS CONSTRUCTION
# =============================================================================
cat(rep("=", 80), "\n", sep = "")
cat("CONSTRUCTING ENRICHED DIMENSIONS (ANTI-GRANULARITY)\n")
cat(rep("=", 80), "\n\n")
# --- 1) HISEI (Base Economica) ---
datanew$HISEI <- pmax(datanew$Mother_ISEI, datanew$Father_ISEI, na.rm = TRUE)
# --- 2) PARED (Base Culturale) ---
datanew$PARED <- pmax(datanew$Mother_EDUYRS, datanew$Father_EDUYRS, na.rm = TRUE)
datanew$PARED_v2 <- pmax(datanew$Mother_EDUYRS_v2, datanew$Father_EDUYRS_v2, na.rm = TRUE)
# --- 3) MACRO-ECON CONTEXT (Smoothing Economico) ---
# Usiamo il tasso di disoccupazione come proxy della salute economica del periodo
datanew$Econ_Context <- datanew$Unemployment.rate
# --- 4) ACADEMIC MATURITY (Smoothing Culturale) ---
# L'età rompe la granularità dei titoli di studio fissi
datanew$Age_Maturity <- datanew$Age.at.enrollment
# --- 5) STUDENT TRAJECTORY ---
datanew$Student_Traj <- dplyr::case_when(
  grepl("Up to 8th", datanew$PrevQual_bin) ~ 8,
  grepl("Up to 9th", datanew$PrevQual_bin) ~ 9,
  grepl("Up to 10th", datanew$PrevQual_bin) ~ 10,
  grepl("Up to 11th", datanew$PrevQual_bin) ~ 11,
  datanew$PrevQual_bin == "Secondary complete" ~ 12,
  datanew$PrevQual_bin == "Post-secondary technical" ~ 14,
  datanew$PrevQual_bin == "Higher education (completed/postgrad)" ~ 18,
  TRUE ~ 12
)
cat("✓ Variables created. Using Age and Unemployment to break ties.\n\n")
# =============================================================================
# 4.4) PCA ON ENRICHED PREDICTORS
# =============================================================================
cat("Step 4: Running PCA on Enriched Variables...\n")
# Selezioniamo le variabili per la PCA
pca_vars <- c("HISEI", "Econ_Context", "PARED_v2", "Age_Maturity", "Student_Traj")
pca_data <- datanew %>% select(all_of(pca_vars)) %>% na.omit()
cat("Complete cases for PCA: n =", nrow(pca_data), "\n")
# Standardizzazione e PCA
pca_data_std <- scale(pca_data)
# Usiamo Varimax per forzare la separazione tra componente Economica e Culturale
pca_enriched <- principal(pca_data_std, nfactors = 2, rotate = "varimax")
print(pca_enriched)
# Estrazione loadings per interpretazione
loadings_matrix <- pca_enriched$loadings[, 1:2]
var_pc1 <- pca_enriched$values[1] / length(pca_vars) * 100
var_pc2 <- pca_enriched$values[2] / length(pca_vars) * 100
# Salvataggio Score
datanew$PC1_raw <- NA; datanew$PC2_raw <- NA
complete_idx <- complete.cases(datanew[, pca_vars])
datanew$PC1_raw[complete_idx] <- pca_enriched$scores[, 1]
datanew$PC2_raw[complete_idx] <- pca_enriched$scores[, 2]
# Normalizzazione 0-100
datanew$PC1 <- normalize(datanew$PC1_raw)
datanew$PC2 <- normalize(datanew$PC2_raw)
# =============================================================================
# 4.5) INTERPRETATION
# =============================================================================
cat("\nINTERPRETATION:\n")
# Identificazione automatica basata sui loading più alti
cat("PC1 Loadings:\n"); print(round(loadings_matrix[,1], 3))
cat("PC2 Loadings:\n"); print(round(loadings_matrix[,2], 3))
cat("\n✓ PC1 and PC2 now represent Enriched Economic and Cultural dimensions.\n\n")
# =============================================================================
# 4.6) VALIDATION & 4.7) DIAGNOSTIC PLOTS (Griglia completa)
# =============================================================================
cat("[4] DIAGNOSTIC PLOTS\n")
# 1. Distribuzione PC1
p_pc1 <- ggplot(datanew, aes(x = PC1)) +
  geom_histogram(bins = 60, fill = "steelblue", alpha = 0.7) +
  labs(title = "PC1 Distribution (Enriched Econ)", x = "PC1 (0-100)", y = "Count") +
  theme_minimal()
print(p_pc1)
# 2. Distribuzione PC2
p_pc2 <- ggplot(datanew, aes(x = PC2)) +
  geom_histogram(bins = 60, fill = "coral", alpha = 0.7) +
  labs(title = "PC2 Distribution (Enriched Cult)", x = "PC2 (0-100)", y = "Count") +
  theme_minimal()
print(p_pc2)
# 3. Scatterplot Orthogonality
p_scatter <- ggplot(datanew, aes(x = PC1, y = PC2)) +
  geom_hex(bins = 40) +
  scale_fill_gradient(low = "white", high = "darkblue") +
  labs(title = "PC1 vs PC2 Space (Enriched)", subtitle = "Checking for tie-breaking and spread") +
  theme_minimal()
print(p_scatter)
# 4. Biplot Loadings
loadings_df <- data.frame(Variable = rownames(loadings_matrix), PC1 = loadings_matrix[, 1], PC2 = loadings_matrix[, 2])
p_biplot <- ggplot(loadings_df, aes(x = PC1, y = PC2, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0), arrow = arrow(length = unit(0.3, "cm")), color = "red") +
  geom_text(vjust = -0.7, fontface = "bold") +
  theme_minimal()
print(p_biplot)
# =============================================================================
# 5) KRIGING IN PC1-PC2 ENRICHED SPACE (CON JITTER)
# =============================================================================
cat(rep("=", 80), "\n", sep = "")
cat("KRIGING ANALYSIS (ENRICHED SPACE)\n")
cat(rep("=", 80), "\n\n")
set.seed(123)
data_spatial <- datanew %>%
  filter(!is.na(grade_2), grade_2 > 0, !is.na(PC1), !is.na(PC2),
  !is.na(Age.at.enrollment), !is.na(Gender), !is.na(Course), !is.na(efficiency)) %>%
  mutate(
  # 4 macro-gruppi di Course
  Course_Group_4 = factor(case_when(
      # GRUPPO 1: Health Sciences (Nursing + Veterinary + Oral Hygiene)
      Course %in% c("Nursing", "Veterinary Nursing", "Oral Hygiene") ~ "Health_Sciences",
      # GRUPPO 2: STEM + Agriculture (Engineering + Biofuel + Agronomy + Equiniculture)
      Course %in% c("Informatics Engineering", "Biofuel Production Technologies",
        "Agronomy", "Equiniculture") ~ "STEM_Agriculture",
      # GRUPPO 3: Business & Management (Management + Advertising)
      Course %in% c("Management", "Management (evening attendance)",
        "Advertising and Marketing Management") ~ "Business_Management",
      # GRUPPO 4: Social Sciences & Arts (tutto il resto: Communication, Journalism, Social Service, Tourism, Education)
      TRUE ~ "Social_Arts_Education"
    ), levels = c("Health_Sciences", "STEM_Agriculture", "Business_Management", "Social_Arts_Education")),
  Gender = as.factor(Gender)
)
# Verifica distribuzione dei gruppi
cat("Distribution of Course_Group_4:\n")
print(table(data_spatial$Course_Group_4))
cat("\n")
# Jitter leggero (3%) per garantire l'unicità assoluta richiesta dal Kriging
data_spatial <- data_spatial %>%
  mutate(x = PC1 + rnorm(n(), 0, 0.03 * sd(PC1, na.rm=T)),
  y = PC2 + rnorm(n(), 0, 0.03 * sd(PC2, na.rm=T)))
# 5.3 Hexbin Smooth Visualization
p_hex <- ggplot(data_spatial, aes(x = x, y = y, z = grade_2)) +
  stat_summary_hex(fun = mean, bins = 45) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = median(data_spatial$grade_2)) +
  labs(title = "Enriched Space: Mean Grade", x = "Econ Dim (jittered)", y = "Cult Dim (jittered)") +
  theme_minimal()
print(p_hex)
# 5.4 Variogram Fitting
data_spatial_sp <- data_spatial
coordinates(data_spatial_sp) <- ~x + y
v_emp <- variogram(grade_2 ~ Gender + Course_Group_4 + efficiency,
  data = data_spatial_sp, width = 20/5)
plot(v_emp, main = "Empirical Variogram (4 Course Groups)")
v_fit <- fit.variogram(v_emp, vgm("Gau"))
cat("\nFitted Variogram Model:\n")
print(v_fit)
plot(v_emp, v_fit, main = "Variogram Fit (Enriched Space)", xlim = c(0, 100))
# 5.5 Universal Kriging
g <- gstat(formula = grade_2 ~ Age.at.enrollment + Gender + Course_Group_4 + efficiency,
  data = data_spatial_sp, model = v_fit)
grid <- expand.grid(x = seq(min(data_spatial$x), max(data_spatial$x), length.out = 85),
  y = seq(min(data_spatial$y), max(data_spatial$y), length.out = 85))
grid$Age.at.enrollment <- median(data_spatial$Age.at.enrollment)
grid$Gender <- data_spatial$Gender[1]
grid$Course_Group_4 <- levels(data_spatial$Course_Group_4)[1]
grid$efficiency <- median(data_spatial$efficiency)
coordinates(grid) <- ~x + y
gridded(grid) <- TRUE
cat("\nRunning kriging prediction...\n")
k <- predict(g, newdata = grid)
k_df <- as.data.frame(k)
# 5.6 Kriging Maps (Finali)
p_krig <- ggplot(k_df, aes(x = x, y = y, fill = var1.pred)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red",
  midpoint = median(data_spatial$grade_2)) +
  labs(title = "Universal Kriging (Enriched Space - 4 Course Groups)",
  subtitle = "Smooth Prediction Surface",
  x = "Economic Dim", y = "Cultural Dim") +
  theme_minimal()
print(p_krig)
# 5.7 Cross-Validation
cat("\nRunning cross-validation (10-fold)...\n")
cv <- gstat.cv(g, nfold = 10, verbose = FALSE)
rmse <- sqrt(mean(cv$residual^2, na.rm = TRUE))
r2 <- cor(cv$observed, cv$var1.pred, use = "complete.obs")^2
cat("\nCROSS-VALIDATION PERFORMANCE:\n")
cat("  RMSE:", round(rmse, 3), "| R2:", round(r2, 3), "\n")
cat("\n")

cat(rep("=", 80), "\n", sep = "")
cat("✅ BLOCK 4 COMPLETE - ENRICHED DIMENSIONS READY\n")
cat(rep("=", 80), "\n")
