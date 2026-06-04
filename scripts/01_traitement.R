# =============================================================================
# 01_TRAITEMENT.R — Chargement, nettoyage et imputation des données
# Projet : Prix du mil au Niger — Ruptures structurelles & conflits
# Auteur : Karel SODJINOUTI
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(zoo)
  library(lubridate)
  library(ggplot2)
  library(scales)
})

# --- Chemins dynamiques -------------------------------------------------------
if (!exists("ROOT")) {
  ROOT <- if (requireNamespace("here", quietly=TRUE)) here::here() else getwd()
}
DIR_RAW  <- file.path(ROOT, "data", "raw")
DIR_PROC <- file.path(ROOT, "data", "processed")
DIR_OUT  <- file.path(ROOT, "outputs")
for (d in c(DIR_PROC, DIR_OUT)) if (!dir.exists(d)) dir.create(d, recursive=TRUE)

# =============================================================================
# 1. CHARGEMENT
# =============================================================================
message("[01] Chargement PAM/WFP...")
df_brut <- read_excel(file.path(DIR_RAW, "pam_millet_niger.xlsx"), sheet=1)
colnames(df_brut)
names(df_brut) <- c("pays","region","departement","marche","produit","type_prix",
                     "date","frequence","prix","unite","monnaie","source",
                     "tendance","pewi","alps_phase","type_donnee",
                     "ic_sup_95","ic_inf_95","methode_prevision")
message("  -> ", nrow(df_brut), " lignes x ", ncol(df_brut), " colonnes")

# =============================================================================
# 2. FILTRAGE
# =============================================================================
message("[02] Filtrage : agrégé, 2005-2025...")
df_fil <- df_brut %>%
  filter(type_donnee == "Aggregated") %>%
  mutate(
    prix  = as.numeric(prix),
    date  = as.Date(format(as.Date(date), "%Y-%m-15")),  # normalise au 15 du mois
    annee = year(date),
    mois  = month(date)
  ) %>%
  filter(annee >= 2005, annee <= 2025)
message("  -> ", nrow(df_fil), " observations | ", n_distinct(df_fil$marche), " marchés")

# =============================================================================
# 3. SÉLECTION DES 12 MARCHÉS
# =============================================================================
# Critères : 1re obs <= 2009, >= 150 obs, couverture géographique diversifiée
MARCHES <- c(
  "Maradi Commune",    # centre agricole principal
  "Zinder Commune",    # 2e ville, grenier Est
  "Dosso Commune",     # zone de culture pluviale Sud-Ouest
  "Agadez Commune",    # nord saharien (importation)
  "Diffa Commune",     # Est, zone conflit Boko Haram
  "Tillaberi Commune", # fleuve Niger, zone des Trois Frontières
  "Gaya",              # frontière Bénin-Nigeria
  "Goure",             # zone agropastorale Est
  "Dan Issa",          # zone Maradi-frontalière
  "Matameye",          # zone arachidière
  "Kirtachi",          # zone fluviale
  "Tessaoua"           # Maradi-centrale
)

df_sel <- df_fil %>%
  filter(marche %in% MARCHES) %>%
  select(marche, region, date, annee, mois, prix, alps_phase)
message("[03] Marchés retenus : ", n_distinct(df_sel$marche))

# =============================================================================
# 4. GRILLE MENSUELLE COMPLÈTE (15 du mois)
# =============================================================================
message("[04] Grille mensuelle complète...")
grille <- expand.grid(
  marche = MARCHES,
  date   = seq(as.Date("2005-01-15"), as.Date("2025-12-15"), by="month"),
  stringsAsFactors = FALSE
)
df_complet <- grille %>%
  left_join(df_sel, by=c("marche","date")) %>%
  arrange(marche, date) %>%
  mutate(annee=year(date), mois=month(date), manquant=is.na(prix))
# il conserve toutes les lignes de grille
stats_manq <- df_complet %>%
  group_by(marche) %>%
  summarise(n_total=n(), n_manquant=sum(manquant),
            taux_manq=round(100*n_manquant/n_total, 1), .groups="drop") %>%
  arrange(desc(taux_manq))
message("[INFO] Manquants par marché :")
print(stats_manq)

# =============================================================================
# 5. IMPUTATION (interpolation linéaire — maxgap = 6 mois)
# =============================================================================
# Justification : zoo::na.approx est transparent et conservateur.
# Pas d'extrapolation aux bords. Les séquences > 3 mois sont signalées.
message("[05] Imputation zoo::na.approx (maxgap=6)...")
df_impute <- df_complet %>%
  group_by(marche) %>% arrange(date) %>%
  mutate(
    prix_impute = zoo::na.approx(prix, na.rm=FALSE, maxgap=6),
    est_impute  = is.na(prix) & !is.na(prix_impute)
  ) %>%
  ungroup()
message("  -> Valeurs imputées : ", sum(df_impute$est_impute, na.rm=TRUE))

# =============================================================================
# 6. SÉRIE NATIONALE (médiane inter-marchés)
# =============================================================================
message("[06] Série nationale (médiane)...")
df_national <- df_impute %>%
  filter(!is.na(prix_impute)) %>%
  group_by(date, annee, mois) %>%
  summarise(prix_median=median(prix_impute, na.rm=TRUE),
            prix_moyen =mean(prix_impute,   na.rm=TRUE),
            prix_q25   =quantile(prix_impute, 0.25, na.rm=TRUE),
            prix_q75   =quantile(prix_impute, 0.75, na.rm=TRUE),
            n_marches  =sum(!is.na(prix_impute)), .groups="drop") %>%
  arrange(date)
message("  -> ", nrow(df_national), " observations mensuelles")

# =============================================================================
# 7. SAUVEGARDE
# =============================================================================
message("[07] Sauvegarde dans data/processed/...")
saveRDS(df_impute,   file.path(DIR_PROC, "df_marches_impute.rds"))
saveRDS(df_national, file.path(DIR_PROC, "df_national.rds"))
saveRDS(stats_manq,  file.path(DIR_PROC, "stats_manquants.rds"))
saveRDS(df_fil,      file.path(DIR_PROC, "df_brut_filtre.rds"))

# =============================================================================
# 8. FIGURE CONTRÔLE QUALITÉ → outputs/
# =============================================================================
message("[08] Figure QC → outputs/...")
marches_focus <- c("Maradi Commune","Zinder Commune","Dosso Commune",
                   "Agadez Commune","Diffa Commune","Tillaberi Commune")
p_qc <- df_impute %>%
  filter(marche %in% marches_focus) %>%
  ggplot(aes(x=date)) +
  geom_line(aes(y=prix_impute, colour="Imputée"), linewidth=0.5) +
  geom_point(aes(y=prix, colour="Observée"), size=0.8, na.rm=TRUE) +
  facet_wrap(~marche, ncol=2, scales="free_y") +
  scale_x_date(date_breaks="4 years", date_labels="%Y") +
  scale_colour_manual(values=c("Imputée"="#2c7bb6","Observée"="#d7191c")) +
  labs(title="Contrôle qualité — imputation mil Niger",
       subtitle="zoo::na.approx (maxgap=6 mois)",
       x=NULL, y="Prix (FCFA/kg)", colour=NULL,
       caption="Source : WFP/PAM | Karel SODJINOUTI") +
  theme_minimal(base_size=9) +
  theme(legend.position="bottom", strip.text=element_text(face="bold",size=8),
        axis.text.x=element_text(angle=45,hjust=1,size=7))
ggsave(file.path(DIR_OUT,"fig_qc_imputation.pdf"), p_qc,
       width=16, height=14, units="cm")
message("[OK] Traitement terminé.")
