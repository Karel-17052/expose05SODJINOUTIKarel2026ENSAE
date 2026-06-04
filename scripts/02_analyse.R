# =============================================================================
# 02_ANALYSE.R — Ruptures, saisonnalité, ARIMA, figures
# Projet : Prix du mil au Niger — Ruptures structurelles & conflits
# Auteur : Karel SODJINOUTI
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2)
  library(zoo); library(lubridate); library(scales)
  library(strucchange); library(tseries); library(forecast)
  library(RColorBrewer)
})

if (!exists("ROOT")) {
  ROOT <- if (requireNamespace("here", quietly=TRUE)) here::here() else getwd()
}
DIR_PROC <- file.path(ROOT, "data", "processed")
DIR_OUT  <- file.path(ROOT, "outputs")
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive=TRUE)

COL_SERIE <- "#2166ac"; COL_RUPTURE <- "#d73027"
COL_STL   <- "#4dac26"; COL_PREV    <- "#f46d43"

# =============================================================================
# 1. CHARGEMENT
# =============================================================================
message("[01] Chargement des données traitées...")
df_national <- readRDS(file.path(DIR_PROC,"df_national.rds"))
df_impute   <- readRDS(file.path(DIR_PROC,"df_marches_impute.rds"))
stats_manq  <- readRDS(file.path(DIR_PROC,"stats_manquants.rds"))

# =============================================================================
# 2. SÉRIE TEMPORELLE
# =============================================================================
message("[02] Conversion en ts mensuelle...")
ts_prix <- ts(df_national$prix_median,
              start=c(year(min(df_national$date)),month(min(df_national$date))),
              frequency=12)
t_vec <- as.Date(time(ts_prix))
message("  -> ", length(ts_prix), " mois | ",
        format(min(t_vec),"%b %Y"), " – ", format(max(t_vec),"%b %Y"))

# =============================================================================
# 3. TESTS DE STATIONNARITÉ
# =============================================================================
message("[03] Tests ADF et KPSS...")
adf_niv  <- adf.test(ts_prix,      alternative="stationary")
adf_diff <- adf.test(diff(ts_prix), alternative="stationary")
kpss_niv  <- kpss.test(ts_prix,      lshort=TRUE)
kpss_diff <- kpss.test(diff(ts_prix), lshort=TRUE)

res_tests <- data.frame(
  Test        = c("ADF (niveau)","ADF (diff. 1re)","KPSS (niveau)","KPSS (diff. 1re)"),
  Statistique = round(c(adf_niv$statistic, adf_diff$statistic,
                         kpss_niv$statistic, kpss_diff$statistic),4),
  p_valeur    = round(c(adf_niv$p.value, adf_diff$p.value,
                         kpss_niv$p.value, kpss_diff$p.value),4),
  Conclusion  = c(
    ifelse(adf_niv$p.value  <0.05,"Stationnaire","Non stationnaire"),
    ifelse(adf_diff$p.value <0.05,"Stationnaire","Non stationnaire"),
    ifelse(kpss_niv$p.value >0.05,"Stationnaire","Non stationnaire"),
    ifelse(kpss_diff$p.value>0.05,"Stationnaire","Non stationnaire")),
  stringsAsFactors=FALSE)
print(res_tests)
saveRDS(res_tests, file.path(DIR_PROC,"res_tests_stationnarite.rds"))

# =============================================================================
# 4. RUPTURES BAI-PERRON
# =============================================================================
message("[04] Ruptures Bai-Perron (strucchange)...")
sctest_res <- sctest(ts_prix ~ 1, type="OLS-CUSUM")
message("  -> Test CUSUM global : p = ", round(sctest_res$p.value,4))

bp_full  <- breakpoints(ts_prix ~ 1, breaks=5)
bic_vals <- sapply(1:5, function(m) BIC(breakpoints(bp_full, breaks=m)))
n_opt    <- which.min(bic_vals)
message("  -> BIC par m : ", paste(round(bic_vals,1), collapse=" | "))
message("  -> Optimal : m = ", n_opt)

bp_opt   <- breakpoints(bp_full, breaks=n_opt)
bp_idx   <- bp_opt$breakpoints
bp_dates <- t_vec[bp_idx]
message("  -> Ruptures : ", paste(format(bp_dates,"%b %Y"), collapse=", "))

ci_bp  <- confint(bp_full, breaks=n_opt)
ci_mat <- ci_bp$confint

contextes_all <- c(
  "Insecurite alim. / choc climatique",
  "Conflit & instabilite politique",
  "COVID-19 / Coup d'Etat"
)
df_ruptures <- data.frame(
  Rupture  = paste0("R", seq_along(bp_dates)),
  Date     = format(bp_dates, "%B %Y"),
  IC_inf   = format(t_vec[ci_mat[,1]], "%b %Y"),
  IC_sup   = format(t_vec[ci_mat[,3]], "%b %Y"),
  Contexte = contextes_all[seq_along(bp_dates)],
  stringsAsFactors=FALSE)
print(df_ruptures)

saveRDS(df_ruptures, file.path(DIR_PROC,"df_ruptures.rds"))
saveRDS(bp_dates,    file.path(DIR_PROC,"bp_dates.rds"))
saveRDS(bp_opt,      file.path(DIR_PROC,"bp_opt.rds"))
saveRDS(bp_full,     file.path(DIR_PROC,"bp_full.rds"))

# =============================================================================
# 5. STL PAR SOUS-PÉRIODE
# =============================================================================
message("[05] Décomposition STL par sous-période...")
sous_periodes <- list(
  "P1 : 2005-2011" = list(debut=as.Date("2005-01-15"), fin=as.Date("2011-11-15")),
  "P2 : 2012-2020" = list(debut=as.Date("2012-01-15"), fin=as.Date("2021-03-15")),
  "P3 : 2021-2025" = list(debut=as.Date("2021-04-15"), fin=as.Date("2025-12-15"))
)
stl_list <- lapply(sous_periodes, function(sp) {
  df_sp <- df_national %>% filter(date>=sp$debut, date<=sp$fin, !is.na(prix_median))
  if (nrow(df_sp) < 24) return(NULL)
  ts_sp <- ts(df_sp$prix_median,
              start=c(year(sp$debut),month(sp$debut)), frequency=12)
  list(stl=stl(ts_sp, s.window="periodic", robust=TRUE), ts=ts_sp, df=df_sp)
})
amp_saison <- sapply(stl_list, function(x) {
  if (is.null(x)) return(NA)
  s <- x$stl$time.series[,"seasonal"]
  round(max(s)-min(s), 1)
})
message("  -> Amplitude saisonnière : ", paste(amp_saison, collapse=" | "))
saveRDS(stl_list,   file.path(DIR_PROC,"stl_list.rds"))
saveRDS(amp_saison, file.path(DIR_PROC,"amp_saison.rds"))

# =============================================================================
# 6. ARIMA POST-RUPTURE
# =============================================================================
message("[06] ARIMA post-2021...")
ts_post <- ts(df_national$prix_median[df_national$date>=as.Date("2021-04-15")],
              start=c(2021,4), frequency=12)
set.seed(42)
mod_arima  <- auto.arima(ts_post, seasonal=TRUE, stepwise=FALSE,
                          approximation=FALSE, trace=FALSE)
prev_arima <- forecast(mod_arima, h=12, level=c(80,95))
message("  -> Modèle : ", as.character(mod_arima))

coef_v <- coef(mod_arima)
se_v   <- sqrt(diag(mod_arima$var.coef))
df_arima_coef <- data.frame(Parametre=names(coef_v),
                             Coefficient=round(coef_v,4),
                             Std_Error  =round(se_v,4),
                             stringsAsFactors=FALSE)
saveRDS(mod_arima,     file.path(DIR_PROC,"mod_arima.rds"))
saveRDS(prev_arima,    file.path(DIR_PROC,"prev_arima.rds"))
saveRDS(df_arima_coef, file.path(DIR_PROC,"df_arima_coef.rds"))

# =============================================================================
# 7. FIGURES → outputs/
# =============================================================================
message("[07] Génération des figures dans outputs/...")

## Fig 1 — Série nationale + ruptures ----------------------------------------
df_nat_plot <- df_national %>% filter(!is.na(prix_median))
xmin_s <- c(min(df_nat_plot$date), bp_dates)
xmax_s <- c(bp_dates-30, max(df_nat_plot$date))
ymeans <- sapply(seq_along(xmin_s), function(i)
  mean(df_nat_plot$prix_median[
    df_nat_plot$date>=xmin_s[i] & df_nat_plot$date<=xmax_s[i]], na.rm=TRUE))

p1 <- ggplot(df_nat_plot, aes(x=date, y=prix_median)) +
  annotate("rect", xmin=as.Date("2011-01-15"), xmax=as.Date("2012-06-15"),
           ymin=-Inf, ymax=Inf, fill="grey80", alpha=0.55) +
  annotate("rect", xmin=as.Date("2020-03-15"), xmax=as.Date("2021-09-15"),
           ymin=-Inf, ymax=Inf, fill="grey80", alpha=0.55) +
  geom_ribbon(aes(ymin=prix_q25, ymax=prix_q75), fill=COL_SERIE, alpha=0.15) +
  geom_line(colour=COL_SERIE, linewidth=0.7) +
  geom_vline(xintercept=as.numeric(bp_dates),
             colour=COL_RUPTURE, linetype="dashed", linewidth=0.8) +
  geom_label(data=data.frame(date=bp_dates,
                              lab=format(bp_dates,"%b\n%Y")),
             aes(x=date, y=max(df_nat_plot$prix_median,na.rm=TRUE)*0.97,label=lab),
             fill="white", colour=COL_RUPTURE, size=2.4, label.size=0.3,
             inherit.aes=FALSE) +
  {mapply(function(x0,x1,y) annotate("segment",x=x0,xend=x1,y=y,yend=y,
    colour="#756bb1", linewidth=0.9), xmin_s, xmax_s, ymeans, SIMPLIFY=FALSE)} +
  scale_x_date(date_breaks="2 years", date_labels="%Y",
               expand=expansion(mult=0.01)) +
  scale_y_continuous(labels=comma_format(big.mark=" "),
                     expand=expansion(mult=c(0.02,0.06))) +
  labs(title="Prix du mil au Niger (mediane 12 marches)",
       subtitle="Ruptures Bai-Perron (tirets) | Niveau moyen par segment (violet) | Zones grises = crises",
       x=NULL, y="Prix median (FCFA/kg)",
       caption="Source : WFP/PAM-SIMA Niger | Karel SODJINOUTI") +
  theme_minimal(base_size=10) +
  theme(plot.title=element_text(face="bold",size=11),
        plot.subtitle=element_text(colour="grey40",size=8.5),
        axis.text.x=element_text(angle=45,hjust=1),
        panel.grid.minor=element_blank())
ggsave(file.path(DIR_OUT,"fig1_serie_nationale.pdf"), p1, width=18, height=9, units="cm")
message("  -> fig1_serie_nationale.pdf")

## Fig 2 — Saisonnalité par sous-période -------------------------------------
df_saison <- df_impute %>%
  filter(!is.na(prix_impute), annee<=2025) %>%
  mutate(sous_periode=case_when(
           annee<2012 ~ "P1 : 2005-2011",
           annee<2021 ~ "P2 : 2012-2020",
           TRUE       ~ "P3 : 2021-2025"),
         mois_label=factor(month.abb[mois], levels=month.abb))

p2 <- ggplot(df_saison, aes(x=mois_label, y=prix_impute, fill=sous_periode)) +
  geom_boxplot(outlier.size=0.5, linewidth=0.3, alpha=0.85) +
  facet_wrap(~sous_periode, ncol=1, scales="free_y") +
  scale_fill_brewer(palette="Set2", guide="none") +
  scale_y_continuous(labels=comma_format(big.mark=" ")) +
  labs(title="Saisonnalite des prix du mil par sous-periode",
       subtitle="Distribution mensuelle — 12 marches",
       x="Mois", y="Prix (FCFA/kg)",
       caption="Source : WFP/PAM | Karel SODJINOUTI") +
  theme_minimal(base_size=9) +
  theme(strip.text=element_text(face="bold",size=8),
        axis.text.x=element_text(angle=45,hjust=1,size=7),
        panel.grid.minor=element_blank())
ggsave(file.path(DIR_OUT,"fig2_saisonnalite.pdf"), p2, width=16, height=18, units="cm")
message("  -> fig2_saisonnalite.pdf")

## Fig 3 — STL P2 -------------------------------------------------------------
if (!is.null(stl_list[[2]])) {
  stl_df <- as.data.frame(stl_list[[2]]$stl$time.series)
  stl_df$date     <- as.Date(time(stl_list[[2]]$ts))
  stl_df$observed <- as.numeric(stl_list[[2]]$ts)
  stl_long <- pivot_longer(stl_df,
    cols=c("observed","trend","seasonal","remainder"),
    names_to="composante", values_to="valeur") %>%
    mutate(composante=factor(composante,
      levels=c("observed","trend","seasonal","remainder"),
      labels=c("Observee","Tendance","Saisonnalite","Residus")))
  p3 <- ggplot(stl_long, aes(x=date,y=valeur)) +
    geom_line(colour=COL_STL, linewidth=0.55) +
    facet_wrap(~composante, ncol=1, scales="free_y") +
    scale_x_date(date_breaks="2 years", date_labels="%Y") +
    scale_y_continuous(labels=comma_format(big.mark=" ")) +
    labs(title="Decomposition STL — P2 : 2012-2020",
         subtitle="s.window = periodic, robust = TRUE",
         x=NULL, y="FCFA/kg",
         caption="WFP/PAM | Karel SODJINOUTI") +
    theme_minimal(base_size=9) +
    theme(strip.text=element_text(face="bold",size=8),
          axis.text.x=element_text(angle=45,hjust=1,size=7),
          panel.grid.minor=element_blank())
  ggsave(file.path(DIR_OUT,"fig3_stl_p2.pdf"), p3, width=16, height=18, units="cm")
  message("  -> fig3_stl_p2.pdf")
}

## Fig 4 — Prévision ARIMA ---------------------------------------------------
prev_df <- as.data.frame(prev_arima)
prev_df$date <- seq(as.Date("2026-01-15"), by="month", length.out=12)
names(prev_df) <- c("mean","lo80","hi80","lo95","hi95","date")
hist_post <- df_national %>% filter(date>=as.Date("2021-04-15"))

p4 <- ggplot() +
  geom_ribbon(data=prev_df, aes(x=date,ymin=lo95,ymax=hi95),
              fill=COL_PREV, alpha=0.20) +
  geom_ribbon(data=prev_df, aes(x=date,ymin=lo80,ymax=hi80),
              fill=COL_PREV, alpha=0.38) +
  geom_line(data=hist_post, aes(x=date,y=prix_median),
            colour=COL_SERIE, linewidth=0.7) +
  geom_line(data=prev_df, aes(x=date,y=mean),
            colour=COL_PREV, linewidth=0.85, linetype="dashed") +
  geom_vline(xintercept=as.numeric(as.Date("2025-12-15")),
             linetype="dotted", colour="grey50") +
  scale_x_date(date_breaks="1 year", date_labels="%Y",
               expand=expansion(mult=0.01)) +
  scale_y_continuous(labels=comma_format(big.mark=" ")) +
  labs(title="Prevision ARIMA — prix du mil Niger (2026)",
       subtitle=paste0("Modele : ", as.character(mod_arima), " | IC 80% et 95%"),
       x=NULL, y="Prix median prevu (FCFA/kg)",
       caption="auto.arima() | Karel SODJINOUTI") +
  theme_minimal(base_size=10) +
  theme(plot.title=element_text(face="bold",size=11),
        axis.text.x=element_text(angle=45,hjust=1),
        panel.grid.minor=element_blank())
ggsave(file.path(DIR_OUT,"fig4_prevision_arima.pdf"), p4, width=17, height=9, units="cm")
message("  -> fig4_prevision_arima.pdf")

## Fig 5 — Dispersion spatiale -----------------------------------------------
p5 <- df_impute %>%
  filter(!is.na(prix_impute), annee<=2025) %>%
  mutate(sous_periode=case_when(
    annee<2012 ~ "2005-2011", annee<2021 ~ "2012-2020", TRUE ~ "2021-2025")) %>%
  ggplot(aes(x=reorder(marche,prix_impute,median), y=prix_impute,
             fill=sous_periode)) +
  geom_boxplot(linewidth=0.3, outlier.size=0.4, alpha=0.85) +
  facet_wrap(~sous_periode, ncol=1, scales="free") +
  coord_flip() +
  scale_fill_brewer(palette="Pastel1", guide="none") +
  scale_y_continuous(labels=comma_format(big.mark=" ")) +
  labs(title="Dispersion spatiale — 12 marches",
       x=NULL, y="Prix (FCFA/kg)",
       caption="WFP/PAM | Karel SODJINOUTI") +
  theme_minimal(base_size=8) +
  theme(strip.text=element_text(face="bold"),
        axis.text.y=element_text(size=7))
ggsave(file.path(DIR_OUT,"fig5_dispersion_marches.pdf"), p5, width=16, height=22, units="cm")
message("  -> fig5_dispersion_marches.pdf")

## Sauvegarde résultats -------------------------------------------------------
saveRDS(list(tests=res_tests, ruptures=df_ruptures, bp_dates=bp_dates,
             arima=as.character(mod_arima), arima_coef=df_arima_coef,
             amp_saison=amp_saison),
        file.path(DIR_PROC,"res_analyses_complet.rds"))
message("[OK] Toutes les figures dans outputs/ | Résultats dans data/processed/")

