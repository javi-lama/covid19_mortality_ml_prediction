# ==== 02. DATA CLEANING ====
# Purpose: Clean raw clinical dataset, handle obvious out-of-range values, and format variables for preprocessing.

# The CSV is UTF-8 with accented column names, which are misread in other locales:
if (!l10n_info()[["UTF-8"]]) Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

# Defining df_raw:
df_raw <- read.csv("data/raw_database_covid19mortality.csv")

# ==== A. Initial cleaning of obvious errors ====

# Clean column names:
df_raw <- clean_names(df_raw)

# Initial de-selecting useless rows:
df_clean <- df_raw %>%
  select(
    -c(
      automedicacion_si_anotar_farmacos, # A-posteriori data, NOT usefull for prediction model
      otros, # Useless column
      dias_uci, # A-posteriori data, NOT usefull for prediction model
      dias_hospitalizado_promedio, # A-posteriori data, NOT usefull for prediction model
      dias_sala_gral, # A-posteriori data, NOT usefull for prediction model
      alta_si_1_n0_0, # A-posteriori data, NOT usefull for prediction model
      ends_with(c("semana_1", "seman_2", "sem3", "alta"), ignore.case = TRUE), # A-posteriori data, NOT usefull for prediction model
      x, x_1, x_2, x_3, x_4 # Useless columns
    )
  )

# ==== B. Data dimensions ====

# Checking dimensions of dataframe:
dim(df_clean)
# 2313 rows is 1000 rows extra (we know that 1313 patients were included in the study). The extra rows are composed of only NA.

# Eliminating 1000 extra rows
df_clean <- df_clean[1:1313, ]

# Re-checking dimenions:
dim(df_clean)
# Correct number of rows and columns.

# ==== C. Data-type conversion ====

# Inspect current types before conversion:
glimpse(df_clean)

# C.1 Patient identifier: replace the raw running number with a clean sequential row id.
df_clean <- df_clean %>%
  mutate(n = row_number()) %>%
  rename(id = n)

# C.2 Transform binary indicators to logical (Comorbidities, symptoms, treatments and the mortality outcome)
# All objects created involving fixing data-type will start with "fix_"
fix_cols_to_logical <- c(
  # Pre-admission self-medication
  "hidroxicloroquina", "azitromicina_ceftriaxona", "corticoides",
  "paracetamol", "ivermectina", "enoxaparina", "ciprofloxacino_levofloxacino",
  # Comorbidities
  "dm", "hta", "dislipidemia", "cardiopatia", "tabaquismo", "obesidad",
  "vhb_vhc", "erge", "up", "cirrosis", "vih", "cancer", "gestacion",
  "tbc", "erc", "higado_graso",
  # Presenting symptoms
  "fiebre", "dolor_de_garganta", "odinofagia", "tos", "dolor_toracico",
  "cefalea", "fatiga", "anosmia", "disnea", "trastorno_del_sensorio",
  "disgeusia", "nausea_vomito", "reflujo", "disfagia", "dolor_abdominal",
  "diarrea", "ictericia", "hemorr_dig",
  # Admission flag (kept here with the other binary indicators; it was previously converted in a separate step)
  "diaringreso",
  # In-hospital treatments
  "hidroxicloroq", "cloroquina", "azitrom", "ivermectina_1", "remdesivir",
  "metilprednisolona", "dexametasona", "carbapenem", "fluconazol",
  "anfotericina", "targa", "anti_tbc", "heparina_enoxaparina", "warfarina",
  "endoscopia_cpre_colonosc", "tocilizumab",
  # Outcome
  "fallecido_si_1_n0_0"
)

df_clean <- df_clean %>%
  mutate(across(all_of(fix_cols_to_logical), as.logical))

# C.3 Sex as factor
df_clean <- df_clean %>%
  mutate(m_1_f_2 = factor(if_else(m_1_f_2 == 1, "hombre", "mujer"),
    levels = c("hombre", "mujer")
  )) %>%
  rename(sexo = m_1_f_2)

# C.4 COVID-19 severity as factor: harmonize inconsistent casing/spelling into three categories (asymptomatic cases grouped with "Leve") and store as a level-ordered factor
df_clean <- df_clean %>%
  mutate(severidad_sars = factor(
    case_when(
      severidad_sars %in% c("LEVE", "ASINT", "Leve", "leve") ~ "Leve",
      severidad_sars %in% c("MODERADO", "MODERADA", "Moderado", "Moderada") ~ "Moderado",
      severidad_sars %in% c("SEVERO", "Severo", "Severa", "severa") ~ "Severo",
      TRUE ~ NA_character_
    ),
    levels = c("Leve", "Moderado", "Severo")
  )) %>%
  rename(severidad = severidad_sars)

# C.5 Anthropometry & laboratory values to numeric
# These columns import as character. We normalize the TEXT only here:
#   - decimal comma -> decimal point
#   - INR range cell -> keep lower bound
#   - platelet thousands separators (",", " ") stripped
fix_cols_decimal_comma <- c(
  "talla_m", "tgoingreso", "tgpingreso", "btingreso",
  "aingreso", "inringreso", "faingreso", "ggtingreso"
)

df_clean <- df_clean %>%
  # Collapse the two range-valued INR cells to their lower bound before parsing.
  mutate(inringreso = case_when(
    inringreso == "1.03/1.07" ~ "1.03",
    inringreso == "1.01/1.04" ~ "1.01",
    TRUE ~ inringreso
  )) %>%
  mutate(
    across(all_of(fix_cols_decimal_comma), ~ as.numeric(gsub(",", ".", .x))),
    pltingreso = as.numeric(gsub("[ ,]", "", pltingreso))
  )

# Confirm every column now holds its intended type:
glimpse(df_clean)

# ==== D. Biological plausibility audit ====

# D.1 Labs: an exact 0 is biologically impossible, so it encodes as NA
fix_labs_zero_implausible <- c(
  "tgoingreso", "tgpingreso", "btingreso", "aingreso",
  "inringreso", "faingreso", "ggtingreso"
)

df_clean <- df_clean %>%
  mutate(across(all_of(fix_labs_zero_implausible), ~ na_if(.x, 0)))

# D.2 Height: 295 records were entered in cm (values > 3) instead of m
df_clean <- df_clean %>%
  mutate(talla_m = if_else(talla_m > 3, talla_m / 100, talla_m))

# D.3 INR: the single value of 10.00 is a misplaced-decimal typo for 1.00
df_clean <- df_clean %>%
  mutate(inringreso = if_else(inringreso == 10, 1, inringreso))

# D4. INR: 0.15 value like implausible, most likely a typo for 1.5
df_clean <- df_clean %>%
  mutate(inringreso = if_else(inringreso == 0.15, 1.5, inringreso))

# D.5 Platelets: there were 3 counts from truncated entries ("189,00" -> 189000)
df_clean <- df_clean %>%
  mutate(pltingreso = if_else(
    pltingreso < 50000 & pltingreso %% 1000 != 0,
    pltingreso * 10,
    pltingreso
  ))

# ==== E. Recompute IMC with current data ====
df_clean <- df_clean %>%
  mutate(imc = peso / (talla_m^2))

# ==== F. Numerical distribution review ====

# All calculation functions created for this step start with "calc_".

# The function `numeric_distribution_analysis()` runs the full diagnostic battery on ONE numeric variable and is then iterated over every numeric column (the `id` key is excluded).
# It returns a list with:
#   - stats: one-row summary (shape statistics + Shapiro-Wilk, raw AND log)
#   - plot: histogram + density, boxplot and normal Q-Q panel

# F1. Calculation for sample skewness (g1) and excess kurtosis (g2)
calc_skewness <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  m <- mean(x)
  (sum((x - m)^3) / n) / (sum((x - m)^2) / n)^(3 / 2)
}

calc_kurtosis <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  m <- mean(x)
  (sum((x - m)^4) / n) / (sum((x - m)^2) / n)^2 - 3
}

# F2. Creating function for numeric distribution analysis
numeric_distribution_analysis <- function(data, var) {
  x <- data[[var]]
  xc <- x[!is.na(x)]
  positive <- all(xc > 0)

  # Shapiro-Wilk calculation
  calc_shapiro_safe <- function(v) {
    if (length(v) >= 3 && length(v) <= 5000 && sd(v) > 0) {
      shapiro.test(v)$p.value
    } else {
      NA_real_
    }
  }

  # Extracting distribution metrics
  skew_raw <- calc_skewness(xc)
  skew_log <- if (positive) calc_skewness(log(xc)) else NA_real_
  shapiro_p_raw <- calc_shapiro_safe(xc)
  shapiro_p_log <- if (positive) calc_shapiro_safe(log(xc)) else NA_real_

  summary_row <- tibble(
    variable = var,
    n = length(xc),
    pct_missing = round(mean(is.na(x)) * 100, 1),
    mean = round(mean(xc), 2),
    median = round(median(xc), 2),
    sd = round(sd(xc), 2),
    iqr = round(IQR(xc), 2),
    skewness = round(skew_raw, 2),
    kurtosis = round(calc_kurtosis(xc), 2),
    shapiro_p = signif(shapiro_p_raw, 3),
    skew_log = round(skew_log, 2),
    shapiro_p_log = signif(shapiro_p_log, 3),
    transform_hint = case_when(
      abs(skew_raw) < 0.5 ~ "none (~symmetric)",
      positive & abs(skew_log) < abs(skew_raw) - 0.3 ~ "log",
      TRUE ~ "review (skewed)"
    )
  )

  # Graphical analysis
  d <- tibble(value = xc) # Use data of columns to fuel plots

  p_hist <- ggplot(d, aes(value)) + # Histogram plot
    geom_histogram(aes(y = after_stat(density)),
      bins = 30,
      fill = "#4C72B0", colour = "white", alpha = 0.85
    ) +
    geom_density(colour = "#C44E52", linewidth = 0.8) +
    labs(title = "Histogram + density", x = var, y = "Density")

  p_box <- ggplot(d, aes(y = value)) + # Box plot
    geom_boxplot(fill = "#4C72B0", alpha = 0.85, outlier.colour = "#C44E52") +
    labs(title = "Boxplot", x = NULL, y = var) +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())

  p_qq <- ggplot(d, aes(sample = value)) + # Normal Q-Q plot
    stat_qq(colour = "#4C72B0", alpha = 0.5) +
    stat_qq_line(colour = "#C44E52") +
    labs(title = "Normal Q-Q", x = "Theoretical", y = "Sample")

  panel <- (p_hist | p_box | p_qq) + # Panel of the 3 plots
    plot_annotation(
      title = paste0("Distribution review: ", var),
      subtitle = sprintf(
        "n = %d | missing = %.1f%% | skew = %.2f | hint: %s",
        summary_row$n, summary_row$pct_missing,
        summary_row$skewness, summary_row$transform_hint
      )
    )

  list(stats = summary_row, plot = panel)
}

# F3. Applying numeric distribution analysis on all numeric columns

# Numeric columns to review (exclude the `id` column):
col_numeric <- df_clean %>%
  select(where(is.numeric), -id) %>%
  names()

# Iterate the function over every numeric column.
col_numeric_distribution_analysis <- col_numeric %>%
  set_names() %>%
  map(~ numeric_distribution_analysis(df_clean, .x))

# Combine and print results as a single tibble
col_numeric_distribution_analysis %>%
  map_dfr("stats") %>%
  print(n = Inf)

# Draw the per-variable diagnostic panels:
walk(col_numeric_distribution_analysis, ~ print(.x$plot))

# F4. Conclusions per numeric variable
# - edad (age): symmetric (skew -0.32). Keep as it is.
# - peso (weight): mild right-skew (0.79). Keep as it is.
# - talla_m (height): symmetric (skew -0.05). Keep as it is.
# - imc (BMI): mild right-skew (0.96). Keep as it is; log only mildly improves.
# - tgoingreso (AST): heavy right-skew (5.29). Log-transform (skew 0.37).
# - tgpingreso (ALT): heavy right-skew (5.69). Log-transform (skew 0.05).
# - btingreso (total bilirubin): extreme right-skew (11.6). Log-transform (skew 0.29).
# - aingreso (albumin): symmetric (skew -0.24). Keep as it is.
# - inringreso (INR): extreme right-skew (8.43). Log helps but residual skew (2.55).
# - faingreso (alk. phosphatase): most skewed (15.4). Log-transform helps but residual skew (1.42).
# - ggtingreso (GGT): heavy right-skew (4.73). Log-transform (skew 0.41).
# - pltingreso (platelets): mild right-skew (1.18). Log-transform (skew -0.59).

# ==== G. Missingness audit ====

# G.1 Quantify missingness (counts + %)
df_clean %>%
  miss_var_summary() %>%
  filter(n_miss > 0) %>%
  print(n = Inf)
# Most of the columns correspond to laboratory predictors

# G.2 Visualise the overall map and the co-missingness structure:
vis_miss(df_clean) # share of missing cells, overall
gg_miss_var(df_clean) # NA count ranked per variable
gg_miss_upset(df_clean) # which variables go missing together

# G.3 Little's MCAR test over the numeric columns that carry NA
col_numeric_with_na <- df_clean %>%
  select(where(is.numeric), -id) %>%
  select(where(\(x) any(is.na(x)))) %>%
  names()

df_clean %>%
  select(all_of(col_numeric_with_na)) %>%
  mcar_test()
# p < 0.001 -> reject MCAR: missingness is systematic

# G.4 MAR test: is each variable's missingness explained by OBSERVED variables?
na_mechanism_test <- function(var) {
  d <- df_clean %>%
    transmute(
      is_missing = is.na(.data[[var]]),
      edad, sexo, severidad, fallecido = fallecido_si_1_n0_0
    ) %>%
    drop_na(edad, sexo, severidad, fallecido)

  # Logistic regression of the missingness indicator on age, sex, severity, and outcome. A significant likelihood-ratio test (assoc_p < 0.05) is evidence for MAR.
  m_null <- glm(is_missing ~ 1, data = d, family = binomial)
  m_full <- glm(is_missing ~ edad + sexo + severidad + fallecido,
    data = d, family = binomial
  )
  assoc_p <- anova(m_null, m_full, test = "LRT")$`Pr(>Chi)`[2]

  tibble(
    variable      = var,
    pct_miss      = round(mean(d$is_missing) * 100, 1),
    assoc_p       = signif(assoc_p, 3),
    miss_deceased = round(mean(d$is_missing[d$fallecido]) * 100, 1),
    miss_survived = round(mean(d$is_missing[!d$fallecido]) * 100, 1),
    mechanism     = if_else(assoc_p < 0.05, "MAR", "MCAR/indeterminate")
  )
}

col_na_analysis <- col_numeric_with_na %>%
  map_dfr(na_mechanism_test) %>%
  arrange(desc(pct_miss))

print(col_na_analysis)

# G.5 Apply the protocol.
# - ggtingreso (58.5%): statistical MAR signal, BUT GGT is a non-routine, second-line liver test (missing because not clinically indicated) -> MNAR -> delete.
# - aingreso (14.9%), faingreso, btingreso, tgoingreso, tgpingreso (all <6%): MAR, below 20% -> KEEP and impute.
# - inringreso (1.5%): no observed association + trivial -> treat as MCAR, impute.
# - sporadic single-NA binaries (cardiopatia, tos, cloroquina, remdesivir, metilprednisolona, anfotericina, endoscopia_cpre_colonosc; 1 NA each, ~0.08%): negligible -> impute.

# Apply the protocol
df_clean <- df_clean %>%
  select(-ggtingreso)

# Confirm the audit outcome (remaining NA are all MAR/MCAR and < 20%)
df_clean %>%
  miss_var_summary() %>%
  filter(n_miss > 0) %>%
  print(n = Inf)
