#################################################################################
#
#                        PAAN ABM SENSITIVITY ANALYSIS
#
#################################################################################

# Author: Mia REYNAUD
# Creation date: 2026/12/07



















################################################################################
# CHARGEMENT ET APERCU DES DONNEES
################################################################################

packages <- c(
  "tidyverse",
  "readr",
  "janitor",
  "skimr",
  "corrplot",
  "GGally",
  "viridis",
  "patchwork"
)

install.packages(
  setdiff(packages, rownames(installed.packages()))
)


library(tidyverse)
library(readr)
library(janitor)
library(skimr)
library(corrplot)
library(GGally)
library(viridis)
library(patchwork)


# Charger les données
data_sensi <- read.csv(
  "C:/Users/mreynaud/Cormas/Models/pann-ecological-model/output/sensi_nb_fisher 2026-12-07 11-16-26.csv",
  header = TRUE,
  sep = ",",
  dec = "."
)

# Aperçu des premières lignes
head(data_sensi, 10)

# Dimensions du jeu de données
dim(data_sensi)

# Noms des variables
names(data_sensi)

# Structure des variables
str(data_sensi)

# Résumé statistique
summary(data_sensi)

# Vérifier les valeurs manquantes
colSums(is.na(data_sensi))

































# ============================================================
# Variable testee : initialNumberOfFishers
# Scenario de reference : 100 pecheuses initiales
# Repetitions : randomSeed
# ============================================================


# ============================================================
# 1. INSTALLATION ET CHARGEMENT DES PACKAGES
# ============================================================

packages <- c(
  "tidyverse",
  "skimr",
  "corrplot",
  "viridis"
)

install.packages(
  setdiff(packages, rownames(installed.packages()))
)

library(tidyverse)
library(skimr)
library(corrplot)
library(viridis)


# ============================================================
# 2. IMPORTATION DES DONNEES
# ============================================================

data_path <- paste0(
  "C:/Users/mreynaud/Cormas/Models/",
  "pann-ecological-model/output/",
  "sensi_nb_fisher 2026-12-07 11-16-26.csv"
)

data_sensi <- read_csv(
  data_path,
  show_col_types = FALSE
)

# Verification des colonnes attendues

required_cols <- c(
  "randomSeed",
  "initialNumberOfFishers",
  "Average number of cohorts",
  "Number of fishers",
  "Average daily earnings",
  "Total available fresh biomass (g)"
)

stopifnot(all(required_cols %in% names(data_sensi)))

# Scenario de reference
reference_value <- 100

output_vars <- c(
  "Average number of cohorts",
  "Average daily earnings",
  "Total available fresh biomass (g)"
)

# Dossier de sortie
output_dir <- file.path(
  dirname(data_path),
  "analyse_sensibilite"
)

dir.create(
  output_dir,
  showWarnings = FALSE,
  recursive = TRUE
)


# ============================================================
# 3. EXPLORATION ET QUALITE DES DONNEES
# ============================================================

cat("\n===== DIMENSIONS =====\n")
print(dim(data_sensi))

cat("\n===== STRUCTURE =====\n")
glimpse(data_sensi)

cat("\n===== STATISTIQUES DESCRIPTIVES =====\n")
print(summary(data_sensi))

cat("\n===== EXPLORATION DETAILLEE =====\n")
print(skim(data_sensi))

cat("\n===== VALEURS MANQUANTES =====\n")
print(colSums(is.na(data_sensi)))

cat("\n===== NOMBRE DE GRAINES =====\n")
print(n_distinct(data_sensi$randomSeed))

cat("\n===== NIVEAUX DE POPULATION INITIALE =====\n")
print(sort(unique(data_sensi$initialNumberOfFishers)))

cat("\n===== NOMBRE DE SIMULATIONS PAR NIVEAU =====\n")

replications <- data_sensi %>%
  count(initialNumberOfFishers, name = "n_simulations")

print(replications)

# Tableau croise graines x niveaux de population

seed_table <- data_sensi %>%
  count(randomSeed, initialNumberOfFishers) %>%
  pivot_wider(
    names_from = initialNumberOfFishers,
    values_from = n,
    values_fill = 0
  )

print(seed_table)

# Verification du scenario de reference

if (!reference_value %in% data_sensi$initialNumberOfFishers) {
  stop("Le scenario de reference (100 pecheuses) est absent des donnees.")
}


# ============================================================
# 4. TRANSFORMATION DES DONNEES
# ============================================================

data_long <- data_sensi %>%
  pivot_longer(
    cols = all_of(output_vars),
    names_to = "variable",
    values_to = "value"
  )

# Libelles des variables

variable_labels <- c(
  "Average number of cohorts" = "Nombre moyen de cohortes",
  "Average daily earnings" = "Revenus journaliers moyens",
  "Total available fresh biomass (g)" = "Biomasse fraiche disponible (g)"
)

data_long <- data_long %>%
  mutate(
    variable_label = recode(variable, !!!variable_labels)
  )


# ============================================================
# 5. STATISTIQUES DESCRIPTIVES PAR SCENARIO
# ============================================================

summary_sensi <- data_long %>%
  group_by(initialNumberOfFishers, variable) %>%
  summarise(
    n = sum(!is.na(value)),
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    se = sd / sqrt(n),
    t_crit = ifelse(
      n > 1,
      qt(0.975, df = n - 1),
      NA_real_
    ),
    lower_CI = mean - t_crit * se,
    upper_CI = mean + t_crit * se,
    .groups = "drop"
  ) %>%
  mutate(
    variable_label = recode(variable, !!!variable_labels)
  )

print(summary_sensi)



# ============================================================
# 6. FIGURE 1 : DISTRIBUTION DES VARIABLES DE SORTIE
# ============================================================

p_distribution <- ggplot(
  data_long,
  aes(x = value)
) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  facet_wrap(
    ~ variable_label,
    scales = "free",
    ncol = 2
  ) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Distribution des variables de sortie",
    x = "Valeur",
    y = "Frequence"
  )

print(p_distribution)

# ============================================================
# 7. FIGURE 2 : REPONSE MOYENNE AUX PECHERES INITIALES
# ============================================================

p_response <- ggplot(
  summary_sensi,
  aes(
    x = initialNumberOfFishers,
    y = mean
  )
) +
  geom_ribbon(
    aes(
      ymin = lower_CI,
      ymax = upper_CI
    ),
    fill = "grey25",
    alpha = 0.18
  ) +
  geom_line(
    color = "grey25",
    linewidth = 1
  ) +
  geom_point(
    color = "grey25",
    size = 2
  ) +
  geom_vline(
    xintercept = reference_value,
    linetype = "dashed",
    color = "red",
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ variable_label,
    scales = "free_y",
    ncol = 2
  ) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Reponse du modele au nombre initial de pecheuses",
    subtitle = "Ligne rouge : valeur choisie (100 pecheuses)",
    x = "Nombre initial de pecheuses",
    y = "Moyenne des simulations"
  )

print(p_response)


# ============================================================
# 8. FIGURE 3 : VARIABILITE ENTRE GRAINES ALEATOIRES
# ============================================================

p_stochastic <- ggplot(
  data_long,
  aes(
    x = initialNumberOfFishers,
    y = value,
    group = randomSeed
  )
) +
  geom_line(
    color = "grey45",
    alpha = 0.35,
    linewidth = 0.7
  ) +
  geom_point(
    color = "grey25",
    alpha = 0.4,
    size = 1.5
  ) +
  geom_vline(
    xintercept = reference_value,
    linetype = "dashed",
    color = "red"
  ) +
  facet_wrap(
    ~ variable_label,
    scales = "free_y",
    ncol = 2
  ) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Reponse du modele au nombre initial de pêcheuses",
    subtitle = paste(
      "Ligne rouge : valeur choisie (100 pecheuses)",
      "Ligne grise foncee : moyenne des reponses",
      "Lignes grises claires : variabilite observee",
      sep = "\n"
    ),
    x = "Nombre initial de pecheuses",
    y = "Valeur simulee"
  )

print(p_stochastic)


# ============================================================
# 9. ANALYSE DES ECARTS AU SCENARIO DE REFERENCE
# ============================================================

baseline <- summary_sensi %>%
  filter(initialNumberOfFishers == reference_value) %>%
  select(
    variable,
    baseline_mean = mean
  )

sensitivity_results <- summary_sensi %>%
  left_join(
    baseline,
    by = "variable"
  ) %>%
  mutate(
    percentage_change = ifelse(
      baseline_mean != 0,
      100 * (mean - baseline_mean) / abs(baseline_mean),
      NA_real_
    ),
    lower_change = ifelse(
      baseline_mean != 0,
      100 * (lower_CI - baseline_mean) / abs(baseline_mean),
      NA_real_
    ),
    upper_change = ifelse(
      baseline_mean != 0,
      100 * (upper_CI - baseline_mean) / abs(baseline_mean),
      NA_real_
    )
  )

print(sensitivity_results)


# ============================================================
# 10. FIGURE 4 : VARIATION EN POURCENTAGE
# ============================================================

p_sensitivity <- ggplot(
  sensitivity_results,
  aes(
    x = initialNumberOfFishers,
    y = percentage_change
  )
) +
  geom_hline(
    yintercept = 0,
    color = "black",
    linetype = "dashed"
  ) +
  geom_ribbon(
    aes(
      ymin = lower_change,
      ymax = upper_change
    ),
    fill = "darkorange",
    alpha = 0.2
  ) +
  geom_line(
    color = "darkorange3",
    linewidth = 1
  ) +
  geom_point(
    color = "darkorange3",
    size = 2
  ) +
  geom_vline(
    xintercept = reference_value,
    linetype = "dashed",
    color = "red"
  ) +
  facet_wrap(
    ~ variable_label,
    scales = "free_y",
    ncol = 2
  ) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Sensibilite des variables de sortie",
    subtitle = "Variation relative par rapport au scenario de 100 pecheuses",
    x = "Nombre initial de pecheuses",
    y = "Variation par rapport a la reference (%)"
  )

print(p_sensitivity)



# ============================================================
# 11. FIGURE 5 : COMPROMIS SOCIO-ECOLOGIQUE
# ============================================================

p_tradeoff <- ggplot(
  data_sensi,
  aes(
    x = `Total available fresh biomass (g)`,
    y = `Average daily earnings`,
    color = initialNumberOfFishers
  )
) +
  geom_point(
    size = 3,
    alpha = 0.75
  ) +
  geom_point(
    data = data_sensi %>%
      filter(initialNumberOfFishers == reference_value),
    shape = 21,
    size = 4,
    stroke = 1.2,
    color = "black"
  ) +
  scale_color_gradient(
    low = "grey85",
    high = "grey10",
    name = "Pecheuses initiales"
  ) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Compromis entre revenus et biomasse disponible",
    subtitle = "Cercles noirs : scenario de reference (100 pecheuses)",
    x = "Biomasse fraiche disponible (g)",
    y = "Revenus journaliers moyens"
  )

print(p_tradeoff)



# ============================================================
# 12. FIGURE 6 : RELATION ENTRE VARIABLES DE SORTIE
# ============================================================

correlation_data <- data_sensi %>%
  select(all_of(output_vars))

correlation_matrix <- cor(
  correlation_data,
  method = "spearman",
  use = "pairwise.complete.obs"
)

print(correlation_matrix)

write_csv(
  as.data.frame(correlation_matrix) %>%
    rownames_to_column("variable"),
  file.path(output_dir, "03_matrice_correlations.csv")
)

png(
  file.path(output_dir, "06_correlations.png"),
  width = 1800,
  height = 1500,
  res = 200
)

corrplot(
  correlation_matrix,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.8,
  tl.col = "black",
  tl.srt = 35,
  diag = FALSE,
  title = "Correlations de Spearman entre variables de sortie",
  mar = c(0, 0, 2, 0)
)

dev.off()


# ============================================================
# 13. FIGURE 7 : COMPARAISON DES SCENARIOS
# ============================================================

p_boxplots <- ggplot(
  data_long,
  aes(
    x = factor(initialNumberOfFishers),
    y = value,
    group = initialNumberOfFishers
  )
) +
  geom_boxplot(
    fill = "lightblue",
    color = "steelblue4",
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.15,
    alpha = 0.4,
    size = 1.5
  ) +
  facet_wrap(
    ~ variable_label,
    scales = "free_y",
    ncol = 2
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  ) +
  labs(
    title = "Distribution des resultats selon les scenarios",
    x = "Nombre initial de pecheuses",
    y = "Valeur simulee"
  )

print(p_boxplots)












































































# ============================================================
# ANALYSE DE SENSIBILITE GLOBALE
# Impact des 14 parametres sur les 3 indicateurs
# ============================================================

library(tidyverse)
library(patchwork)

# ============================================================
# 1. DOSSIER CONTENANT LES CSV
# ============================================================

data_dir <- "C:/Users/mreynaud/Cormas/Models/pann-ecological-model/output"


# ============================================================
# 2. VALEURS DE REFERENCE DES PARAMETRES
# ============================================================

reference_values <- c(
  numberOfFishers = 100,
  fishedAreaPerHour = 56,
  numberOfFishingHoursPerDay = 4,
  numberOfFishingDayPerMbissa = 10,
  probabilityOfAdaptativeProfile = 0.734,
  probabilityOfMangroveMudflatProfile = 0.1037,
  probabilityOfVillageMudflatProfile = 0.1623,
  minShellfishSize = 15,
  maxShellfishSize = 35,
  biologicalRestDuration = 4,
  shellfishGrowthRate = 0.00203,
  naturalDeathRate = 0.00219,
  recruitmentRateMultiplier = 1,
  totalFisheableArea = 1572600
)


# ============================================================
# 3. NOMS DES PARAMETRES POUR LES GRAPHIQUES
# ============================================================

parameter_labels <- c(
  numberOfFishers = "Nombre initial de pêcheuses",
  fishedAreaPerHour = "Surface pêchée par heure",
  numberOfFishingHoursPerDay = "Heures de pêche par jour",
  numberOfFishingDayPerMbissa = "Jours de pêche par Mbissa",
  probabilityOfAdaptativeProfile = "Probabilité d'être profil adaptatif",
  probabilityOfMangroveMudflatProfile = "Probabilité d'être profil jaune",
  probabilityOfVillageMudflatProfile = "Probabilité d'être profil vert",
  minShellfishSize = "Taille minimale de capture",
  maxShellfishSize = "Taille maximale de capture",
  biologicalRestDuration = "Durée du repos biologique",
  shellfishGrowthRate = "Vitesse de croissance",
  naturalDeathRate = "Taux de mortalité naturelle",
  recruitmentRateMultiplier = "Multiplicateur du taux de recrutement",
  totalFisheableArea = "Surface pêchable"
)


# ============================================================
# 4. INDICATEURS DE SORTIE
# ============================================================

indicators <- c(
  "Average number of cohorts",
  "Average daily earnings",
  "Total available fresh biomass (g)"
)

indicator_labels <- c(
  "Average number of cohorts" = "Nombre moyen de cohortes",
  "Average daily earnings" = "Revenus journaliers moyens",
  "Total available fresh biomass (g)" = "Biomasse fraîche disponible (g)"
)


# ============================================================
# 5. FONCTION DE LECTURE D'UN FICHIER
# ============================================================

read_parameter_file <- function(param) {
  
  file_path <- file.path(
    data_dir,
    paste0(param, ".csv")
  )
  
  if (!file.exists(file_path)) {
    stop(paste("Fichier introuvable :", file_path))
  }
  
  df <- read_csv(
    file_path,
    show_col_types = FALSE
  )
  
  # Vérification des colonnes de sortie
  missing_indicators <- setdiff(indicators, names(df))
  
  if (length(missing_indicators) > 0) {
    stop(
      paste(
        "Colonnes manquantes dans", param,
        ":",
        paste(missing_indicators, collapse = ", ")
      )
    )
  }
  
  # Identification de la colonne contenant la valeur du paramètre
  parameter_column <- param
  
  # Cas particulier : nombre initial de pêcheuses
  if (
    param == "numberOfFishers" &&
    !parameter_column %in% names(df) &&
    "initialNumberOfFishers" %in% names(df)
  ) {
    parameter_column <- "initialNumberOfFishers"
  }
  
  if (!parameter_column %in% names(df)) {
    stop(
      paste(
        "Colonne du paramètre introuvable dans",
        param, ".csv :", parameter_column
      )
    )
  }
  
  df %>%
    mutate(
      parameter_value = as.numeric(.data[[parameter_column]]),
      parameter = param
    ) %>%
    pivot_longer(
      cols = all_of(indicators),
      names_to = "indicator",
      values_to = "value"
    )
}


# ============================================================
# 6. IMPORTATION DE TOUS LES FICHIERS
# ============================================================

all_parameters <- names(reference_values)

data_all <- map_dfr(
  all_parameters,
  read_parameter_file
)

# Vérification des données importées
if (nrow(data_all) == 0) {
  stop("Aucune donnée n'a été importée.")
}


# ============================================================
# 7. CALCUL DES MOYENNES PAR VALEUR TESTEE
# ============================================================

summary_all <- data_all %>%
  group_by(
    parameter,
    indicator,
    parameter_value
  ) %>%
  summarise(
    n = sum(!is.na(value)),
    mean = if (all(is.na(value))) NA_real_ else mean(value, na.rm = TRUE),
    sd = if (sum(!is.na(value)) < 2) NA_real_ else sd(value, na.rm = TRUE),
    se = sd / sqrt(n),
    .groups = "drop"
  ) %>%
  mutate(
    lower_CI = mean - 1.96 * se,
    upper_CI = mean + 1.96 * se
  )


# ============================================================
# 8. CALCUL DE LA VALEUR DE REFERENCE
# ============================================================

# Interpolation lineaire de la moyenne de reference
# si la valeur de reference n'est pas exactement testee.

calculate_reference <- function(df, reference_value, param) {
  
  # Suppression des valeurs manquantes et tri des valeurs testees
  df_valid <- df %>%
    filter(
      !is.na(parameter_value),
      !is.na(mean)
    ) %>%
    arrange(parameter_value)
  
  x <- df_valid$parameter_value
  y <- df_valid$mean
  
  # Vérification de la présence de données
  if (length(x) < 2) {
    stop(
      paste(
        "Pas assez de valeurs disponibles pour interpoler",
        "le paramètre :", param
      )
    )
  }
  
  # Vérification de la plage de valeurs testées
  if (
    reference_value < min(x) ||
    reference_value > max(x)
  ) {
    stop(
      paste(
        "La valeur de référence", reference_value,
        "est hors de la plage testée pour le paramètre",
        param
      )
    )
  }
  
  # Interpolation linéaire
  reference_mean <- approx(
    x = x,
    y = y,
    xout = reference_value,
    ties = mean
  )$y
  
  return(reference_mean)
}


# ============================================================
# 9. VARIATION EN POURCENTAGE PAR RAPPORT A LA REFERENCE
# ============================================================

summary_sensitivity <- summary_all %>%
  group_by(parameter, indicator) %>%
  group_modify(
    ~ {
      
      param <- .y$parameter[[1]]
      
      ref_value <- reference_values[[param]]
      
      # Pas de calcul de référence pour maxShellfishSize
      if (is.na(ref_value)) {
        return(
          .x %>%
            mutate(
              reference_mean = NA_real_,
              percentage_change = NA_real_,
              lower_change = NA_real_,
              upper_change = NA_real_
            )
        )
      }
      
      reference_mean <- calculate_reference(
        .x,
        ref_value,
        param
      )
      
      if (is.na(reference_mean) || reference_mean == 0) {
        stop(
          paste(
            "La moyenne de référence est nulle ou manquante pour",
            param
          )
        )
      }
      
      .x %>%
        mutate(
          reference_mean = reference_mean,
          percentage_change =
            100 * (mean - reference_mean) / abs(reference_mean),
          lower_change =
            100 * (lower_CI - reference_mean) / abs(reference_mean),
          upper_change =
            100 * (upper_CI - reference_mean) / abs(reference_mean)
        )
    }
  ) %>%
  ungroup() %>%
  mutate(
    parameter_label = recode(
      parameter,
      !!!parameter_labels
    ),
    indicator_label = recode(
      indicator,
      !!!indicator_labels
    )
  )


# ============================================================
# 10. ORDRE DES PARAMETRES
# ============================================================

summary_sensitivity <- summary_sensitivity %>%
  mutate(
    parameter_label = factor(
      parameter_label,
      levels = unname(parameter_labels[all_parameters])
    ),
    
    indicator_label = factor(
      indicator_label,
      levels = unname(indicator_labels[indicators])
    )
  )


# ============================================================
# 11. FIGURE GLOBALE
# ============================================================

p_global <- ggplot(
  summary_sensitivity,
  aes(
    x = parameter_value,
    y = percentage_change
  )
) +
  
  # Zone de variabilite
  geom_ribbon(
    aes(
      ymin = lower_change,
      ymax = upper_change
    ),
    fill = "grey75",
    alpha = 0.5
  ) +
  
  # Courbe moyenne
  geom_line(
    color = "grey20",
    linewidth = 0.8
  ) +
  
  # Points moyens
  geom_point(
    color = "grey10",
    size = 1.5
  ) +
  
  # Ligne de reference
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red",
    linewidth = 0.5
  ) +
  
  # Une colonne par parametre, une ligne par indicateur
  facet_grid(
    rows = vars(indicator_label),
    cols = vars(parameter_label),
    scales = "free_x"
  ) +
  
  theme_minimal(base_size = 11) +
  
  theme(
    strip.text.x = element_text(
      angle = 45,
      hjust = 0
    ),
    
    strip.text.y = element_text(
      face = "bold"
    ),
    
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 7
    ),
    
    panel.spacing = unit(0.8, "lines"),
    
    plot.title = element_text(
      face = "bold",
      size = 14
    )
  ) +
  
  labs(
    title = "Analyse de sensibilité globale du modèle",
    
    subtitle = paste(
      "Variation des indicateurs par rapport à leur valeur dans le scénario de référence"
    ),
    
    x = "Valeur du paramètre testé",
    
    y = "Variation par rapport à la référence (%)"
  )


# Affichage de la figure
print(p_global)

ggsave(
  filename = "Analyse_sensibilite_globale_A4.png",
  plot = p_global,
  width = 29.7,
  height = 21,
  units = "cm",
  dpi = 300,
  bg = "white"
)

