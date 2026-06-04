# =============================================================================
# MAIN.R — Point d'entrée unique du projet
# Projet : Prix du mil au Niger — Ruptures structurelles & conflits
# Auteur : Karel SODJINOUTI
# =============================================================================
# UTILISATION :
#   1. Ouvrir prix_mil_niger.Rproj dans RStudio
#   2. Lancer ce script (Ctrl+Shift+Enter ou source())
#   Tout s'exécute automatiquement.
#
# STRUCTURE DU PROJET :
#   data/raw/         → données brutes Excel (ne pas modifier)
#   data/processed/   → résultats intermédiaires .rds (générés automatiquement)
#   scripts/          → 01_traitement.R  02_analyse.R
#   docs/             → rmdWorkingFile.Rmd  beamer.Rmd  (sources uniquement)
#   outputs/          → figures PDF + rapports PDF compilés
# =============================================================================


# =============================================================================
# 0. INSTALLATION AUTOMATIQUE DES PACKAGES MANQUANTS
# =============================================================================

packages_requis <- c(
  # Lecture et manipulation des données
  "readxl",       # lire les fichiers Excel .xlsx
  "dplyr",        # filter(), mutate(), group_by(), summarise(), ...
  "tidyr",        # pivot_longer(), expand.grid(), ...
  "lubridate",    # year(), month(), as.Date(), ...

  # Séries temporelles et imputation
  "zoo",          # na.approx() interpolation linéaire, as.Date.numeric
  "xts",          # dépendance de forecast

  # Tests statistiques et ruptures
  "tseries",      # adf.test(), kpss.test()
  "strucchange",  # breakpoints() Bai-Perron, sctest()
  "sandwich",     # variance robuste (dépendance de strucchange)

  # Modélisation
  "forecast",     # auto.arima(), stl(), forecast()

  # Visualisation
  "ggplot2",      # graphiques
  "scales",       # comma_format(), ...
  "gridExtra",    # grid.arrange()
  "RColorBrewer", # brewer.pal()

  # Compilation des documents
  "knitr",        # kable() + moteur Rmd
  "rmarkdown"     # render() → PDF
)

manquants <- packages_requis[
  !sapply(packages_requis, requireNamespace, quietly = TRUE)
]

if (length(manquants) > 0) {
  message("Installation des packages manquants : ",
          paste(manquants, collapse = ", "))
  install.packages(manquants,
                   repos        = "https://cloud.r-project.org",
                   dependencies = TRUE)
  message("[OK] Installation terminée.")
} else {
  message("[OK] Tous les packages sont déjà installés.")
}

# Vérification finale
ok <- sapply(packages_requis, requireNamespace, quietly = TRUE)
if (!all(ok)) {
  stop("Packages non installés : ",
       paste(packages_requis[!ok], collapse = ", "),
       "\nVérifiez votre connexion internet et relancez main.R.")
}


# =============================================================================
# 1. CHEMINS DYNAMIQUES
# =============================================================================
# here::here() détecte la racine via le .Rproj.
# Fallback sur getwd() si 'here' absent.

if (requireNamespace("here", quietly = TRUE)) {
  ROOT <- here::here()
} else {
  ROOT <- getwd()
}
message("Racine du projet : ", ROOT)

# Création des dossiers si absents
for (d in c("data/raw", "data/processed", "scripts", "docs", "outputs")) {
  dp <- file.path(ROOT, d)
  if (!dir.exists(dp)) dir.create(dp, recursive = TRUE)
}


# =============================================================================
# 2. TRAITEMENT DES DONNÉES
# =============================================================================
message("\n--- Étape 1/4 : Traitement des données ---")
source(file.path(ROOT, "scripts", "01_traitement.R"))


# =============================================================================
# 3. ANALYSES STATISTIQUES + FIGURES
# =============================================================================
message("\n--- Étape 2/4 : Analyses statistiques ---")
source(file.path(ROOT, "scripts", "02_analyse.R"))


# =============================================================================
# 4. RAPPORT PDF
# =============================================================================
message("\n--- Étape 3/4 : Compilation du rapport PDF ---")

rmd_rapport <- file.path(ROOT, "docs", "rmdWorkingFile.Rmd")
if (!file.exists(rmd_rapport)) stop("Introuvable : ", rmd_rapport)

rmarkdown::render(
  input         = rmd_rapport,
  output_file   = file.path(ROOT, "outputs", "rmdWorkingFile.pdf"),
  knit_root_dir = file.path(ROOT, "docs"),
  quiet         = FALSE
)
message("[OK] outputs/rmdWorkingFile.pdf")


# =============================================================================
# 5. BEAMER PDF
# =============================================================================
message("\n--- Étape 4/4 : Compilation du Beamer ---")

rmd_beamer <- file.path(ROOT, "docs", "beamer.Rmd")
if (!file.exists(rmd_beamer)) stop("Introuvable : ", rmd_beamer)

rmarkdown::render(
  input         = rmd_beamer,
  output_file   = file.path(ROOT, "outputs", "beamer.pdf"),
  knit_root_dir = file.path(ROOT, "docs"),
  quiet         = FALSE
)
message("[OK] outputs/beamer.pdf")


# =============================================================================
# 6. RÉSUMÉ
# =============================================================================
message("\n============================================================")
message("  PROJET TERMINÉ — fichiers dans outputs/")
message("============================================================")
message("  outputs/rmdWorkingFile.pdf   rapport complet")
message("  outputs/beamer.pdf           présentation")
message("  outputs/fig_*.pdf            figures individuelles")
message("  data/processed/              résultats intermédiaires .rds")
message("============================================================")
