# ==============================================================================
# Ce document étudie l'impact des chocs/annonces sur la variation du VIX 
# américain. 
# ==============================================================================

############################### BIBLIOTHEQUES ##################################
library(readxl) # lire les fichiers excel
library(dplyr)  #L'opérateur "pipe" %>%, fonctions "mutate", "filter"...
library(tidyquant) # données financières
library(ggfortify) # package "autoplot"
library(ggplot2) # graphiques jolies
library(tseries) # test de Phillips-Perron, test KPSS, Test de Jarque-Bera
library(urca) # test de ADF
library(forecast) # ggAcf, ggPacf
library(gridExtra) # poser ensemble les graphiques (dans ce code ggAcf, ggPacf)
library(broom) # Tableaux des résultats pour ARIMA
library(lmtest) # test de DW
library(FinTS) # test ARCH
library(rugarch) # Garch model
library(tidyverse)
library(zoo)
library(sandwich)
library(modelsummary)
library(whitestrap)

library(car)
library(broom)
################################################################################

############################ ESPACE DE TRAVAIL #################################
setwd("C:/Users/amand/OneDrive/Documents/Master QAE/M1 QAE/Stage/Annonces de politiques macroéconomiques et contenu informationnel/Base_de_donnees")
################################################################################

###################### IMPORTATION DE LA BDD ###################################
df = read_csv2("bdd_totale.csv") #base de données totale

df$annonce_facteur = as.factor(df$annonces_budg)
df$annonce_facteur = relevel(df$annonce_facteur, ref = "0")
################################################################################

########################### CONVERSION EN FORMAT TS ############################
df_ts = xts(df[, c("clot_cac40", "ouv_cac40",
                   "log_ret_cac40", "varia_cac40_t", "clot_btp",
                   "ouv_btp", "ecart_taux_clot_btp",            
                   "ecart_taux_ouv_btp", "varia_ecart_clot_btp_t",         
                   "varia_ecart_clot__btp_t_moins_1", "varia_ecart_ouv_btp_clot",       
                   "ouv_tbonds", "clot_tbonds",                    
                   "varia_t_bonds_clot", "varia_t_bonds_ouv",             
                   "varia_t_bonds_tmoins1", "clot_tsr",                       
                   "ouv_tsr","varia_tsr_clot",                 
                   "varia_tsr_ouv", "varia_tsr_ouv_clot",
                   "clot_oat", "ouv_oat", "clot_bund",
                   "ouv_bund", "ecart_taux_clot","ecart_taux_ouv",
                   "log_ecart_taux", "varia_ecart_clot_t",  
                   "varia_ecart_clot_t_moins_1",
                   "varia_ecart_ouv_clot", "clot_vix",
                   "ouv_vix", "log_ret_vix", "varia_vix_t",
                   "varia_vix_t_moins_1","taux_ope_refi",
                   "varia_taux_refi_t", "varia_taux_refi_t_moins_1",
                   "clot_petrole", "ouv_petrole", "log_ret_petrole",           
                   "varia_petrole_t", "varia_petrole_t_moins_1",   
                   "clot_eurusd", "ouv_eurusd", "log_ret_eurusd",
                   "varia_eurusd_t", "varia_eurusd_t_moins_1",
                   "clot_sp500", "ouv_sp500", "log_ret_sp500",
                   "varia_sp500_t", "varia_sp500_t_moins_1",
                   "clot_eurostoxx", "ouv_eurostoxx",
                   "log_ret_eurostoxx", "varia_eurostoxx_t",
                   "varia_eurostoxx_t_moins_1", "indicateur_climat",
                   "varia_climat", "indice_ipc", "varia_ipc",
                   "indicateur_retourn", "varia_retourn",
                   "annonces_budg", "chocs_politiques", "dp_2",
                   "plfr_2_2020", "plfr_3_2020",
                   "cm_19_pr", "plf_2021", "plfr_4_2020",
                   "plfr_1_2021", "plfr_2_2021", "plf_2022",
                   "dp_12", "plfr_1_2022", "plfr_2_2022", "plf_2023",
                   "plf_2024", "plf_2025", "plf_2026", "motion_retraite",
                   "dissolution", "deficit_excessif", "chute_barnier",
                   "chute_bayrou", "demission_lecornu", 
                   "annonce_facteur", "d_covid", "mesure_hebdo", 
                   "var_covid",
                   "indice_incertitude", "varia_baker", 
                   "indice_sovciss", "varia_sovciss" , 
                   "indice_scotti_incertitude", "varia_scotti_incertitude",
                   "indice_scotti_surprise", "varia_scotti_surprise",
                   "déficit_.PIB", "déficit_Md.", "dette_.PIB", "dette_Md.",
                   "annonces_global")],
            order.by = as.Date(df$date))
head(df_ts)
################################################################################

# ============ STATISTIQUES DESCRIPTIVES ET GRAPHIQUES =========================
summary(df$varia_vix_t)
#### PREPARATION DES DONNES ####
df_ts_sans_we = df_ts[.indexwday(df_ts) != 0 & .indexwday(df_ts) != 6]
df_plot_vvix = data.frame(
  date = index(df_ts_sans_we),
  varia_vix = as.numeric(coredata(df_ts_sans_we)[, "varia_vix_t"]),
  annonces = coredata(df_ts_sans_we)[, "annonces_global"],
  chocs_politiques = coredata((df_ts_sans_we)[, "chocs_politiques"])
)
dates_annonces = df_plot_vvix$date[df_plot_vvix$annonces == 1]
dates_chocs = df_plot_vvix$date[df_plot_vvix$chocs_politiques == 1]

df_plot_vvix = df_plot_vvix %>%
  drop_na()

#### GRAPHIQUE SUR VAR VIX ####
var_vix_plot = ggplot(df_plot_vvix, aes(x = date, y = varia_vix)) +
  geom_line(color = "gray25",
            linewidth = 0.6) +
  geom_vline(data = subset(df_plot_vvix, annonces ==1),
             aes(xintercept = date, linetype = "Annonces budgétaires"),
             color = "black", 
             linewidth = 0.5,
             key_glyph = "path") +
  geom_vline(data = subset(df_plot_vvix, chocs_politiques ==1),
             aes(xintercept = date, linetype = "Chocs politiques"),
             color = "black", 
             linewidth = 0.5,
             key_glyph = "path") +  
  scale_linetype_manual(name = "Type d'événement",
                        values = c("Annonces budgétaires" = "dotted", "Chocs politiques" = "longdash"),
                        guide = guide_legend(direction = "vertical",     # Force les éléments à s'empiler verticalement
                                             ncol = 1,                   # Tout sur une seule colonne (l'un au-dessus de l'autre)
                                             title.position = "top",     # Place le titre "Type d'événement" proprement au-dessus
                                             label.position = "right")) +    # Texte à droite des symboles
  coord_cartesian(xlim = c(as.Date("2020-03-01"), as.Date("2026-02-01"))) +
  theme_minimal() +
  theme(axis.title.y = element_text(size = 9),
        legend.position = c(0.25, 0.87),      # Replacé bien à droite (0.85) et un poil plus haut (0.15)
        legend.direction = "vertical", 
        legend.box = "vertical",
        legend.key.width = unit(1.2, "cm"),   # Largeur des tirets pour bien les distinguer
        legend.title = element_text(size = 9, face = "bold"), 
        legend.text = element_text(size = 9),
        legend.background = element_rect(fill = "white", color = "grey80"),
        legend.margin = margin(4, 4, 4, 4))+
  labs(x = NULL, 
       y = "Variation du VIX")

var_vix_plot

#===============================================================================

### 2. MODELE CHOCS POLITIQUES et Varia VIX & CO ####
# ============ AUCUNE VARIABLE DE CONTROLE =====================================
########### REGRESSION ENSEMBLE CHOC ET ANNONCES #####################
####### OK : MODELE OLS Var° VIX sans variables de contrôles ########
modele_ols_vvix_1 = lm(varia_vix_t ~ annonces_global + chocs_politiques, 
                       data = df)
summary(modele_ols_vvix_1)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_1 = coeftest(modele_ols_vvix_1, 
                                     vcov = NeweyWest(modele_ols_vvix_1,
                                                      prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vvix_1)

################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher rejette la significativité global du modèle

########### REGRESSION ENSEMBLE CHOC ET ANNONCES 1 -1 0 ######################
####### MODELE OLS Var° VIX sans variables de contrôles ########
modele_ols_vvix_d_1 = lm(varia_vix_t ~ annonce_facteur + chocs_politiques, 
                       data = df)
summary(modele_ols_vvix_d_1)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_d_1 = coeftest(modele_ols_vvix_d_1, 
                                     vcov = NeweyWest(modele_ols_vvix_d_1,
                                                      prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vvix_d_1)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher donne une significativité globale au modèle

############ REGRESSION INDIV CHOC ET ANNONCES #################################
####### MODELE OLS var° vix sans variables de contrôles ###########
modele_ols_vvix_i_1 = lm(varia_vix_t ~ demission_lecornu + motion_retraite + 
                           chute_barnier + chute_bayrou + dissolution + 
                           deficit_excessif + dp_2 + plfr_2_2020 + 
                           cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                           plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                           plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                           plf_2024 + plf_2025+ plf_2026, 
                         data = df)
summary(modele_ols_vvix_i_1)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_i_1 = coeftest(modele_ols_vvix_i_1, 
                                       vcov = NeweyWest(modele_ols_vvix_i_1,
                                                        prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vvix_i_1)
################################################################################
# Ce modèle comporte des coefficient significatif
# Fisher rejette la significativité globale du modèle à 5%

#====== AVEC VARIABLES DE CONTROLES MAX ======
########### REGRESSION ENSEMBLE CHOC ET ANNONCES #####################
####### OKAY : MODELE OLS Var° VIX variables de contrôles ########
modele_ols_vvix_5 = lm(varia_vix_t ~ annonces_global + chocs_politiques +
                         varia_taux_refi_t + mesure_hebdo + varia_t_bonds_tmoins1 +
                         varia_tsr_clot + ecart_taux_clot +
                         indicateur_climat + indice_ipc + indicateur_retourn +
                         indice_incertitude + indice_scotti_incertitude, 
                       data = df)
summary(modele_ols_vvix_5)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_5 = coeftest(modele_ols_vvix_5, 
                                     vcov = NeweyWest(modele_ols_vvix_5,
                                                      prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vvix_5)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher rejette la significativté global du modèle

########### REGRESSION ENSEMBLE CHOC ET ANNONCES 1 -1 0 ####################
####### MODELE OLS var° vix avec var° taux refi  ########
modele_ols_vvix_d_5 = lm(varia_vix_t ~ annonce_facteur + chocs_politiques +
                         varia_taux_refi_t + d_covid + varia_t_bonds_tmoins1 +
                         varia_tsr_clot + ecart_taux_clot +
                         indicateur_climat + indice_ipc + indicateur_retourn +
                         indice_incertitude + indice_scotti_incertitude, 
                       data = df)
summary(modele_ols_vvix_d_5)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_d_5 = coeftest(modele_ols_vvix_d_5, 
                                     vcov = NeweyWest(modele_ols_vvix_d_5,
                                                      prewhite = FALSE))

# On affiche le résultat
print(resultats_robustes_vvix_d_5)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher rejette la significativité globale du modèle

############ REGRESSION INDIV CHOC ET ANNONCES #################################
####### MODELE OLS varia_vix_t ########
modele_ols_vvix_i_5 = lm(varia_vix_t ~ demission_lecornu + motion_retraite + 
                           chute_barnier + chute_bayrou + dissolution + 
                           deficit_excessif + dp_2 + plfr_2_2020 + 
                           cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                           plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                           plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                           plf_2024 + plf_2025+ plf_2026 +
                           varia_taux_refi_t + mesure_hebdo + varia_t_bonds_tmoins1 +
                           varia_tsr_clot + ecart_taux_clot +
                           indicateur_climat + indice_ipc + indicateur_retourn +
                           indice_incertitude + indice_scotti_incertitude, 
                         data = df)
summary(modele_ols_vvix_i_5)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_i_5 = coeftest(modele_ols_vvix_i_5, 
                                       vcov = NeweyWest(modele_ols_vvix_i_5,
                                                        prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vvix_i_5)
################################################################################
# Fisher rejette la signifcativité globale du modèle

#============== AVEC VARIABLES DE CONTROLES MIN ================================
########### REGRESSION ENSEMBLE CHOC ET ANNONCES #####################
####### MODELE OLS Var° VIX  ########
modele_ols_vvix_2 = lm(varia_vix_t ~ annonces_global + chocs_politiques +
                         mesure_hebdo + varia_tsr_clot +
                         indice_ipc + indicateur_retourn, 
                       data = df)
summary(modele_ols_vvix_2)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_2 = coeftest(modele_ols_vvix_2, 
                                     vcov = NeweyWest(modele_ols_vvix_2,
                                                      prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vvix_2)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher rejette lui aussi la significativté globale du modèle

########### REGRESSION ENSEMBLE CHOC ET ANNONCES 1 -1 0 ####################
####### MODELE OLS var° vix avec var° taux refi  ########
modele_ols_vvix_d_2 = lm(varia_vix_t ~ annonce_facteur + chocs_politiques
                         + varia_tsr_clot + mesure_hebdo +
                           indice_ipc + indicateur_retourn, 
                         data = df)
summary(modele_ols_vvix_d_2)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_d_2 = coeftest(modele_ols_vvix_d_2, 
                                       vcov = NeweyWest(modele_ols_vvix_d_2,
                                                        prewhite = FALSE))

# On affiche le résultat
print(resultats_robustes_vvix_d_2)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher ne rejette pas la signicativité du modèle

############ REGRESSION INDIV CHOC ET ANNONCES #################################
####### SOS : MODELE OLS varia_vix_t ########
modele_ols_vvix_i_2 = lm(varia_vix_t ~ demission_lecornu + motion_retraite + 
                           chute_barnier + chute_bayrou + dissolution + 
                           deficit_excessif + dp_2 + plfr_2_2020 + 
                           cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                           plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                           plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                           plf_2024 + plf_2025+ plf_2026 +
                           mesure_hebdo + varia_tsr_clot  +
                           indice_ipc + indicateur_retourn, 
                         data = df)
summary(modele_ols_vvix_i_2)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_vvix_i_2 = coeftest(modele_ols_vvix_i_2, 
                                       vcov = NeweyWest(modele_ols_vvix_i_2,
                                                        prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_vvix_i_2)
################################################################################
# Fisher ne rejette pas la significativité du modèle à 10%

#===============================================================================
#### GRAPHIQUE VARIATION DU VIX ####
ggsave(
  filename = "graphique_variation_vix.pdf", 
  plot = var_vix_plot,
  width = 7,       # Largeur en pouces
  height = 4.5,     # Hauteur en pouces
  device = "pdf"
)

#===============================================================================

#===============================================================================
#### EXPORTATION DES STATISTIQUES DESCRIPTIVES ####
datasummary(varia_vix_t ~ 
              N + Mean + SD + P25 + Median + P75 + Min + Max,
            data = df,
            output = "stats_desc_vix.tex")
#===============================================================================

#===============================================================================
#### EXPORTATION DES RESULTATS AGREGEES  ####
liste_modeles_6 = list("Modèle 1" = modele_ols_vvix_1,
                       "Modèle 2" = modele_ols_vvix_2)

matrices_nw = lapply(liste_modeles_6, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1 = summary(modele_ols_vvix_1)$fstatistic
p1 = pf(f1[1], f1[2], f1[3], lower.tail = FALSE)

f5 = summary(modele_ols_vvix_2)$fstatistic
p5 = pf(f5[1], f5[2], f5[3], lower.tail = FALSE)

lignes_supp = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle 1" = c(round(f1[1], 3), format.pval(p1, digits = 3)),
  "Modèle 2" = c(round(f5[1], 3), format.pval(p5, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)


modelsummary(liste_modeles_6, 
             output = "mes_resultats_agreg_vix.tex",
             title = "Impact des chocs politiques sur le VIX",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp)

#### EXPORTATION DES RESULTATS FACTORISES (-1/0/1)  ####
liste_modeles_5 = list("Modèle 1" = modele_ols_vvix_d_1,
                       "Modèle 2" = modele_ols_vvix_d_2)

matrices_nw = lapply(liste_modeles_5, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1d = summary(modele_ols_vvix_d_1)$fstatistic
p1d = pf(f1d[1], f1d[2], f1d[3], lower.tail = FALSE)

f5d = summary(modele_ols_vvix_d_2)$fstatistic
p5d = pf(f5d[1], f5d[2], f5d[3], lower.tail = FALSE)

lignes_suppd = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle 1" = c(round(f1d[1], 3), format.pval(p1d, digits = 3)),
  "Modèle 2" = c(round(f5d[1], 3), format.pval(p5d, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_5, 
             output = "mes_resultats_fact_vvix.tex",
             title = "Impact des chocs politiques sur le VIX",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_suppd)

#### EXPORTATION DES RESULTATS INDIV  ####
liste_modeles_4 = list("Modèle 1" = modele_ols_vvix_i_1,
                        "Modèle 2" = modele_ols_vvix_i_2)

matrices_nw = lapply(liste_modeles_4, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1i = summary(modele_ols_vvix_i_1)$fstatistic
p1i = pf(f1i[1], f1i[2], f1i[3], lower.tail = FALSE)

f5i = summary(modele_ols_vvix_i_2)$fstatistic
p5i = pf(f5i[1], f5i[2], f5i[3], lower.tail = FALSE)

lignes_suppi = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle 1" = c(round(f1i[1], 3), format.pval(p1i, digits = 3)),
  "Modèle 2" = c(round(f5i[1], 3), format.pval(p5i, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)


modelsummary(liste_modeles_4, 
             output = "mes_resultats_indiv_vvix.tex",
             title = "Impact des chocs politiques sur le VIX",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_suppi)
#===============================================================================