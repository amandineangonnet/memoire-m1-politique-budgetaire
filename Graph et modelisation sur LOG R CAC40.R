#==============================================================================#
# Ce document étudie l'impact des annonces budgétaires et des chocs politiques
# sur le rendement logarithmique du CAC40 entre 2020 et 2026.
#==============================================================================#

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
################################################################################

############################ ESPACE DE TRAVAIL #################################
setwd("C:/Users/amand/OneDrive/Documents/Master QAE/M1 QAE/Stage/Annonces de politiques macroéconomiques et contenu informationnel/Base_de_donnees")
################################################################################

###################### IMPORTATION DE LA BDD ###################################
df = read_csv2("bdd_totale.csv") #base de données totale

df$annonce_facteur = as.factor(df$annonces_budg)
df$annonce_facteur = relevel(df$annonce_facteur, ref = "0")
################################################################################

######################## CONVERTION EN FORMAT TS ###############################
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
############################### LA CLOTURE #####################################
summary(df$clot_cac40)
#### PREPARATION DES DONNEES POUR LE GRAPHIQUE DE LA CLOTURE #####
df_ts_sans_we_cac40_c = df_ts[.indexwday(df_ts) != 0 & .indexwday(df_ts) != 6]
df_plot_cac40_c = data.frame(
  date = index(df_ts_sans_we_cac40_c),
  clot_cac40 = as.numeric(coredata(df_ts_sans_we_cac40_c)[, "clot_cac40"]),
  annonces = coredata(df_ts_sans_we_cac40_c)[, "annonces_global"],
  chocs_politiques = coredata((df_ts_sans_we_cac40_c)[, "chocs_politiques"])
)
dates_annonces = df_plot_cac40_c$date[df_plot_cac40_c$annonces == 1]
dates_chocs = df_plot_cac40_c$date[df_plot_cac40_c$chocs_politiques == 1]

#### GRAPHIQUE SUR LA CLOTURE DU CAC40 ####
clot_cac40_plot = ggplot(df_plot_cac40_c, aes(x = date, y = clot_cac40)) +
  geom_line(color = "gray25", 
            linewidth = 0.6) +
  geom_vline(data = subset(df_plot_cac40_c, annonces == 1), 
             aes(xintercept = date, linetype = "Annonces budgétaires"), 
             color = "black", 
             linewidth = 0.5,
             key_glyph = "path") +
  geom_vline(data = subset(df_plot_cac40_c, chocs_politiques == 1), 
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
        legend.position = c(0.22, 0.9),      # Replacé bien à droite (0.85) et un poil plus haut (0.15)
        legend.direction = "vertical",
        legend.box = "vertical",
        legend.key.width = unit(1.2, "cm"),   # Largeur des tirets pour bien les distinguer
        legend.title = element_text(size = 9, face = "bold"), 
        legend.text = element_text(size = 9),
        legend.background = element_rect(fill = "white", color = "grey80"),
        legend.margin = margin(4, 4, 4, 4))+
    labs(x = NULL, 
         y = "Cloture du CAC 40")

clot_cac40_plot

########################### LE LOG RENDEMENT ###################################
summary(df$log_ret_cac40)
#### PREPARATION DES DONNEES POUR LE GRAPHIQUE LOG RETURN ####
df_ts_sans_we_cac40 = df_ts[.indexwday(df_ts) != 0 & .indexwday(df_ts) != 6]
df_plot_cac40 = data.frame(
  date = index(df_ts_sans_we_cac40),
  log_ret_cac40 = as.numeric(coredata(df_ts_sans_we_cac40)[, "log_ret_cac40"]),
  annonces = coredata(df_ts_sans_we_cac40)[, "annonces_global"],
  chocs_politiques = coredata((df_ts_sans_we_cac40)[, "chocs_politiques"])
)
dates_annonces = df_plot_cac40$date[df_plot_cac40$annonces == 1]
dates_chocs = df_plot_cac40$date[df_plot_cac40$chocs_politiques == 1]

#### GRAPHIQUE SUR LE RENDEMENT DU CAC40 ####
log_ret_cac40_plot = ggplot(df_plot_cac40, aes(x = date, y = log_ret_cac40)) +
  geom_line(color = "gray25", 
            linewidth = 0.6) +
  geom_vline(data = subset(df_plot_cac40, annonces == 1), 
             aes(xintercept = date, linetype = "Annonces budgétaires"), 
             color = "black", 
             linewidth = 0.5,
             key_glyph = "path") +
  geom_vline(data = subset(df_plot_cac40, chocs_politiques == 1), 
             aes(xintercept = date, linetype = "Chocs politiques"), 
             color = "black", 
             linewidth = 0.5, 
             key_glyph = "path") +
  scale_linetype_manual(name = "Type d'événement",
                        values = c("Annonces budgétaires" = "dotted", "Chocs politiques" = "longdash"),
                        guide = guide_legend(direction = "vertical",
                                             ncol = 1,
                                             title.position = "top",
                                             label.position = "right")) +
  coord_cartesian(xlim = c(as.Date("2020-03-01"), as.Date("2026-02-01"))) +
  theme_minimal() +
  theme(axis.title.y = element_text(size = 9),
        legend.position = c(0.85, 0.13),      
        legend.direction = "vertical", 
        legend.box = "vertical",
        legend.key.width = unit(1.2, "cm"),   
        legend.title = element_text(size = 9, face = "bold"), 
        legend.text = element_text(size = 9),
        legend.background = element_rect(fill = "white", color = "grey80"),
        legend.margin = margin(4, 4, 4, 4))+
  labs(x = NULL, 
       y = "Rendement logarithmique du CAC 40")

log_ret_cac40_plot
# ==============================================================================

# ============ AUCUNE VARIABLE DE CONTROLE =====================================
########### REGRESSION ENSEMBLE CHOC ET ANNONCES #####################
####### OKAY : MODELE OLS CAC40 sans variables de contrôles ########
modele_ols_cac40_1 = lm(log_ret_cac40 ~ annonces_global + chocs_politiques, 
                       data = df)
summary(modele_ols_cac40_1)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_1 = coeftest(modele_ols_cac40_1, 
                                     vcov = NeweyWest(modele_ols_cac40_1,
                                                      prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_cac40_1)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher ne donne pas de significativté globale

########### REGRESSION ENSEMBLE CHOC ET ANNONCES 1 -1 0 ######################
####### SOS : MODELE OLS CAC40 sans variables de contrôles ########
modele_ols_cac40_d_1 = lm(log_ret_cac40 ~ annonce_facteur + chocs_politiques, 
                         data = df)
summary(modele_ols_cac40_d_1)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_d_1 = coeftest(modele_ols_cac40_d_1, 
                                       vcov = NeweyWest(modele_ols_cac40_d_1,
                                                        prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_cac40_d_1)
################################################################################
# Ce modèle comporte un coefficient significatif, 
# Fisher ne donne pas de significativité globale au modèle

############ REGRESSION INDIV CHOC ET ANNONCES #################################
####### SOS : MODELE OLS CAC40 sans variables de contrôles ###########
modele_ols_cac40_i_1 = lm(log_ret_cac40 ~ demission_lecornu + motion_retraite + 
                           chute_barnier + chute_bayrou + dissolution + 
                           deficit_excessif + dp_2 + plfr_2_2020 + 
                           cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                           plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                           plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                           plf_2024 + plf_2025+ plf_2026, 
                         data = df)
summary(modele_ols_cac40_i_1)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_i_1 = coeftest(modele_ols_cac40_i_1, 
                                       vcov = NeweyWest(modele_ols_cac40_i_1,
                                                        prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_cac40_i_1)
################################################################################
# Fisher ne donne pas de significativité globale au modèle



#====== AVEC VARIABLES DE CONTROLES MAX ======
########### REGRESSION ENSEMBLE CHOC ET ANNONCES #####################
####### SOS : MODELE OLS CAC40 variables de contrôles ########
modele_ols_cac40_5 = lm(log_ret_cac40 ~ annonces_global + chocs_politiques 
                        + varia_t_bonds_clot + varia_tsr_clot +
                          varia_taux_refi_t + varia_petrole_t + 
                          indicateur_climat + indice_ipc + indicateur_retourn +
                          indice_sovciss + indice_incertitude +
                          indice_scotti_incertitude + mesure_hebdo, 
                       data = df)
summary(modele_ols_cac40_5)
####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_5 = coeftest(modele_ols_cac40_5, 
                                     vcov = NeweyWest(modele_ols_cac40_5,
                                                      prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_cac40_5)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher donne une significativité globale au modèle

########### REGRESSION ENSEMBLE CHOC ET ANNONCES 1 -1 0 ####################
####### MODELE OLS CAC40 avec var° taux refi  ########
modele_ols_cac40_d_5 = lm(log_ret_cac40 ~ annonce_facteur + chocs_politiques +
                           varia_t_bonds_clot + varia_tsr_clot +
                           varia_taux_refi_t + varia_petrole_t + 
                           indicateur_climat + indice_ipc + indicateur_retourn +
                           indice_sovciss + indice_incertitude +
                           indice_scotti_incertitude + mesure_hebdo, 
                         data = df)
summary(modele_ols_cac40_d_5)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_d_5 = coeftest(modele_ols_cac40_d_5, 
                                       vcov = NeweyWest(modele_ols_cac40_d_5,
                                                        prewhite = FALSE))

# On affiche le résultat
print(resultats_robustes_cac40_d_5)

################################################################################
# Ce modèle comporte des coefficients significatifs, 
# Fisher donne une signicativité globale au modèle

############ REGRESSION INDIV CHOC ET ANNONCES #################################
####### MODELE OLS CAC40 ########
modele_ols_cac40_i_5 = lm(log_ret_cac40 ~ demission_lecornu + motion_retraite + 
                           chute_barnier + chute_bayrou + dissolution + 
                           deficit_excessif + dp_2 + plfr_2_2020 + 
                           cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                           plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                           plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                           plf_2024 + plf_2025+ plf_2026 +
                            varia_tsr_clot +
                            varia_taux_refi_t + indice_ipc + indicateur_retourn +
                            indice_sovciss
                            + mesure_hebdo, 
                         data = df)
summary(modele_ols_cac40_i_5)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_i_5 = coeftest(modele_ols_cac40_i_5, 
                                       vcov = NeweyWest(modele_ols_cac40_i_5,
                                                        prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_cac40_i_5)
################################################################################
# Fisher donne un modèle non significatif au global



#============== AVEC VARIABLES DE CONTROLES MIN ================================
########### REGRESSION ENSEMBLE CHOC ET ANNONCES #####################
####### OKAY : MODELE OLS cac40  ########
modele_ols_cac40_2 = lm(log_ret_cac40 ~ annonces_global + chocs_politiques 
                         + varia_tsr_clot +
                          varia_taux_refi_t + 
                          indicateur_climat + indice_ipc + indicateur_retourn +
                          indice_sovciss + indice_incertitude + mesure_hebdo,
                       data = df)
summary(modele_ols_cac40_2)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_2 = coeftest(modele_ols_cac40_2, 
                                     vcov = NeweyWest(modele_ols_cac40_2,
                                                      prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_cac40_2)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher ne donne pas de significativité globale

########### REGRESSION ENSEMBLE CHOC ET ANNONCES 1 -1 0 ####################
####### OKAY : MODELE OLS cac40  ########
modele_ols_cac40_d_2 = lm(log_ret_cac40 ~ annonce_facteur + chocs_politiques
                          + varia_tsr_clot +
                            varia_taux_refi_t + 
                            indicateur_climat + indice_ipc + indicateur_retourn +
                            indice_sovciss + indice_incertitude +
                            indice_scotti_incertitude + mesure_hebdo, 
                         data = df)
summary(modele_ols_cac40_d_2)

####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_d_2 = coeftest(modele_ols_cac40_d_2, 
                                       vcov = NeweyWest(modele_ols_cac40_d_2,
                                                        prewhite = FALSE))

# On affiche le résultat
print(resultats_robustes_cac40_d_2)
################################################################################
# Ce modèle ne comporte pas de coefficient significatif, 
# Fisher ne donne pas de significativité globale au modèle

############ REGRESSION INDIV CHOC ET ANNONCES #################################
####### MODELE OLS CAC40 ########
modele_ols_cac40_i_2 = lm(log_ret_cac40 ~ demission_lecornu + motion_retraite + 
                            chute_barnier + chute_bayrou + dissolution + 
                            deficit_excessif + dp_2 + plfr_2_2020 + 
                            cm_19_pr + plfr_4_2020 + plf_2021 + plfr_3_2020 + 
                            plfr_1_2021 + plfr_2_2021 + plf_2022 + dp_12 +
                            plfr_1_2022 + plfr_2_2022 + plf_2023 + 
                            plf_2024 + plf_2025+ plf_2026 +
                            varia_tsr_clot + mesure_hebdo +
                            varia_taux_refi_t + 
                            indicateur_climat + indice_ipc + indicateur_retourn +
                            indice_sovciss + indice_incertitude +
                            indice_scotti_incertitude ,
                          data = df)
summary(modele_ols_cac40_i_2)
####### CORRECTION DU MODELE #######
# On applique la correction robuste aux erreurs de Newey-West
resultats_robustes_cac40_i_2 = coeftest(modele_ols_cac40_i_2, 
                                        vcov = NeweyWest(modele_ols_cac40_i_2,
                                                         prewhite = FALSE))
# On affiche le résultat
print(resultats_robustes_cac40_i_2)
################################################################################
# Fisher rejette la significativité globale du modèle

#===============================================================================
#### GRAPHIQUE CAC40 ####
ggsave(
  filename = "graphique_cac40.pdf", 
  plot = clot_cac40_plot,
  width = 7,       # Largeur en pouces
  height = 4.5,     # Hauteur en pouces
  device = "pdf"
)
#### GRAPHIQUE RENDEMENT LOG DU CAC40 ####
ggsave(
  filename = "graphique_log_cac40.pdf", 
  plot = log_ret_cac40_plot,
  width = 7,       # Largeur en pouces
  height = 4.5,     # Hauteur en pouces
  device = "pdf"
)

#===============================================================================

#===============================================================================
#### EXPORTATION DES STATISTIQUES DESCRIPTIVES ####
datasummary(clot_cac40 + log_ret_cac40 ~ 
              N + Mean + SD + P25 + Median + P75 + Min + Max,
            data = df,
            output = "stats_desc_cac40.tex")
#===============================================================================

#===============================================================================
#===============================================================================
#### EXPORTATION DES RESULTATS AGREGEES  ####
liste_modeles_7 = list("Modèle 1" = modele_ols_cac40_1,
                       "Modèle 2" = modele_ols_cac40_2)

matrices_nw = lapply(liste_modeles_7, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1 = summary(modele_ols_cac40_1)$fstatistic
p1 = pf(f1[1], f1[2], f1[3], lower.tail = FALSE)

f5 = summary(modele_ols_cac40_2)$fstatistic
p5 = pf(f5[1], f5[2], f5[3], lower.tail = FALSE)

lignes_supp = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle 1" = c(round(f1[1], 3), format.pval(p1, digits = 3)),
  "Modèle 2" = c(round(f5[1], 3), format.pval(p5, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_7, 
             output = "mes_resultats_agreg_cac.tex",
             title = "Impact des chocs politiques sur le rendement du CAC40",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_supp)

#### EXPORTATION DES RESULTATS FACTORISES (-1/0/1)  ####
liste_modeles_8 = list("Modèle 1" = modele_ols_cac40_d_1,
                       "Modèle 2" = modele_ols_cac40_d_2)

matrices_nw = lapply(liste_modeles_8, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1d = summary(modele_ols_cac40_d_1)$fstatistic
p1d = pf(f1d[1], f1d[2], f1d[3], lower.tail = FALSE)

f5d = summary(modele_ols_cac40_d_2)$fstatistic
p5d = pf(f5d[1], f5d[2], f5d[3], lower.tail = FALSE)

lignes_suppd = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle 1" = c(round(f1d[1], 3), format.pval(p1d, digits = 3)),
  "Modèle 2" = c(round(f5d[1], 3), format.pval(p5d, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_8, 
             output = "mes_resultats_fact_cac.tex",
             title = "Impact des chocs politiques sur le rendement du CAC40",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic", "bic"),
             add_rows = lignes_suppd)

#### EXPORTATION DES RESULTATS INDIV  ####
liste_modeles_9 = list("Modèle 1" = modele_ols_cac40_i_1,
                       "Modèle 2" = modele_ols_cac40_i_2)

matrices_nw = lapply(liste_modeles_9, function(x) {
  NeweyWest(x, prewhite = FALSE)
})

f1i = summary(modele_ols_cac40_i_1)$fstatistic
p1i = pf(f1i[1], f1i[2], f1i[3], lower.tail = FALSE)

f5i = summary(modele_ols_cac40_i_2)$fstatistic
p5i = pf(f5i[1], f5i[2], f5i[3], lower.tail = FALSE)

lignes_suppi = data.frame(
  term = c("F-statistic", "p-value (Fisher)"),
  "Modèle 1" = c(round(f1i[1], 3), format.pval(p1i, digits = 3)),
  "Modèle 2" = c(round(f5i[1], 3), format.pval(p5i, digits = 3)),
  check.names = FALSE # Évite que les espaces dans les noms de colonnes soient modifiés en points
)

modelsummary(liste_modeles_9,
             output = "mes_resultats_indiv_cac.tex",
             title = "Impact des chocs politiques sur le rendement du CAC40",
             stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
             notes = "* p<0.10, ** p<0.05, *** p<0.01",
             vcov = matrices_nw,
             longtable = TRUE,
             gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
             add_rows = lignes_suppi)
#===============================================================================