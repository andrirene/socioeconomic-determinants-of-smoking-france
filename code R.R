############################################################
# 0) PACKAGES
############################################################
packages <- c("tidyverse", "janitor", "data.table", "scales")
to_install <- setdiff(packages, rownames(installed.packages()))
if(length(to_install)) install.packages(to_install)

library(tidyverse)
library(janitor)
library(data.table)
library(scales)

############################################################
# 1) IMPORT DE LA BASE + clean_names()
############################################################
data_path <- "C:/Users/utilisateur/Documents/PREMIER SEMETRE DE MASTER2/SERGE BLONDEL/ARCANE_CEPREMAP.csv"

df_raw <- tryCatch({
  fread(data_path, encoding = "UTF-8", sep = ";", fill = TRUE)
}, error = function(e){
  fread(data_path, encoding = "Latin-1", sep = ";", fill = TRUE)
})

df <- df_raw |> clean_names()

# (optionnel) vérifier
# names(df)[1:60]

############################################################
# 2) RENOMMAGE DES VARIABLES UTILES (avec TES vrais noms)
############################################################
df <- df |>
  rename(
    id              = id,
    age_bracket     = quelle_est_votre_tranche_d_ge,
    age             = plus_pr_cis_ment_quel_est_votre_ge_exact,
    sexe            = quel_est_votre_sexe,
    region          = dans_quelle_r_gion_se_situe_votre_lieu_de_r_sidence_principale,
    niveau_etude    = quel_niveau_de_dipl_me_le_plus_lev_avez_vous_obtenu,
    revenu_perso_cat= quel_est_votre_revenu_mensuel_personnel_net_moyen_avant_imp_ts,
    revenu_foyer_cat= quel_est_le_revenu_net_imposable_annuel_de_votre_foyer_d_clar_l_administration_fiscale,
    statut_prof     = etes_vous_actuellement,
    enfants_charge  = avez_vous_des_enfants_charge,
    nb_enfants      = combien_d_enfant_avez_vous,
    fume            = est_ce_que_vous_fumez_plusieurs_r_ponses_oui_possibles,
    alcool_freq     = au_cours_de_ces_12_derniers_mois_quelle_fr_quence_vous_est_il_arriv_de_consommer_des_boissons_contenant_de_lalcool,
    
    # Risques physiques/posturaux
    expo_debout     = de_rester_longtemps_debout,
    expo_posture    = de_rester_longtemps_dans_une_posture_p_nible_ou_fatigante_la_longue_autre_que_la_position_d_bout,
    expo_depl       = d_effectuer_des_d_placements_pieds_longs_ou_fr_quents,
    expo_charges    = de_porter_ou_d_placer_des_charges_lourdes,
    expo_mouvts     = d_effectuer_des_mouvements_douloureux_ou_fatigants,
    
    # Risques pro / environnement
    env_poussieres      = a_votre_emplacement_de_travail_respirer_des_fum_es_ou_des_poussi_res,
    env_produits_dang   = a_votre_emplacement_de_travail_tre_en_contact_avec_des_produits_dangereux,
    env_risque_infectieux = a_votre_emplacement_de_travail_tre_expos_des_risques_infectieux,
    risk_blessure       = a_votre_emplacement_de_travail_risquer_d_tre_bless_ou_accident,
    risk_accident_circ  = a_votre_emplacement_de_travail_risquer_des_accidents_de_la_circulation_au_cours_du_travail,
    
    # Situation 8 : pot commun (quantitatif)
    pot_commun          = situation_8_cliquez_sur_la_somme_que_vous_versez_dans_le_pot_commun_quantitatif
  )

############################################################
# 3) SÉLECTION DES VARIABLES QUI NOUS INTÉRESSENT
############################################################
vars_keep <- c(
  "id","age","age_bracket","sexe","niveau_etude",
  "revenu_perso_cat","revenu_foyer_cat","statut_prof","region",
  "enfants_charge","nb_enfants",
  "fume","alcool_freq",
  "expo_debout","expo_posture","expo_depl","expo_charges","expo_mouvts",
  "env_poussieres","env_produits_dang","env_risque_infectieux",
  "risk_blessure","risk_accident_circ",
  "pot_commun"
)

df_work <- df |> dplyr::select(any_of(vars_keep))

############################################################
# 4) CRÉATION DES VARIABLES D'ANALYSE
############################################################
df_analysis <- df_work |>
  mutate(
    # conversions numériques
    age              = suppressWarnings(as.numeric(age)),
    niveau_etude     = suppressWarnings(as.numeric(niveau_etude)),
    revenu_perso_cat = suppressWarnings(as.numeric(revenu_perso_cat)),
    revenu_foyer_cat = suppressWarnings(as.numeric(revenu_foyer_cat)),
    nb_enfants       = suppressWarnings(as.numeric(nb_enfants)),
    enfants_charge   = suppressWarnings(as.numeric(enfants_charge)),
    sexe_num         = suppressWarnings(as.numeric(sexe)),
    pot_commun       = suppressWarnings(as.numeric(pot_commun)),
    
    # sexe binaire : 1 = femme, 0 = homme (codage Cepremap)
    female = case_when(
      sexe_num == 1 ~ 1,
      sexe_num == 2 ~ 0,
      TRUE          ~ NA_real_
    ),
    
    # TABAC : dépendante principale
    smoker = case_when(
      as.numeric(fume) %in% c(1,2) ~ 1,   # 1=cigarette, 2=e-cig
      as.numeric(fume) == 0        ~ 0,   # ne fume pas
      TRUE                         ~ NA_real_
    ),
    
    # ALCOOL : consommation régulière (optionnelle)
    alcool_freq = suppressWarnings(as.numeric(alcool_freq)),
    alcool_weekly = case_when(
      alcool_freq >= 3          ~ 1,      # au moins 1x/mois / semaine selon codage
      alcool_freq %in% c(1,2)   ~ 0,      # jamais / très rare
      TRUE                      ~ NA_real_
    ),
    
    # Recodage des questions de risque en 0/1
    across(
      c(expo_debout, expo_posture, expo_depl, expo_charges, expo_mouvts,
        env_poussieres, env_produits_dang, env_risque_infectieux,
        risk_blessure, risk_accident_circ),
      ~ case_when(. %in% c(1,"1","Oui","oui") ~ 1,
                  . %in% c(0,"0","Non","non") ~ 0,
                  TRUE                       ~ NA_real_)
    ),
    
    # Indice de risque physique (postures / efforts)
    risk_phys_index = rowSums(
      across(c(expo_debout, expo_posture, expo_depl, expo_charges, expo_mouvts)),
      na.rm = TRUE
    ),
    
    # Indice de risque professionnel (dangers / accidents)
    risk_prof_index = rowSums(
      across(c(env_poussieres, env_produits_dang, env_risque_infectieux,
               risk_blessure, risk_accident_circ)),
      na.rm = TRUE
    ),
    
    # Risque financier basé sur Situation 8 (pot commun), mis entre 0 et 1
    risk_finance = rescale(pot_commun, to = c(0,1), na.rm = TRUE)
  )

############################################################
# 5) BASE FINALE POUR LES MODÈLES
############################################################
df_model <- df_analysis |>
  select(
    id,
    smoker, alcool_weekly,
    age, female, niveau_etude,
    revenu_perso_cat, revenu_foyer_cat,
    statut_prof, region,
    enfants_charge, nb_enfants,
    risk_phys_index, risk_prof_index, risk_finance
  )

cat("\n----- APERÇU DE df_model -----\n")
print(head(df_model))

cat("\n----- RÉSUMÉ DES VARIABLES -----\n")
print(summary(df_model))

cat("\n----- FRÉQUENCES TABAC / ALCOOL -----\n")
print(table(df_model$smoker, useNA = "ifany"))
print(table(df_model$alcool_weekly, useNA = "ifany"))


view(df_model)

view(df)

cat("----- TABAC -----\n")
print(prop.table(table(df_model$smoker))*100)


table(df_model$female, df_model$smoker)


# ==============================================================================
# PARTIE 2.1 : STATISTIQUES UNIVARIÉES - VARIABLES CONTINUES
# ==============================================================================

cat("\n========================================\n")
cat("2. STATISTIQUES UNIVARIÉES\n")
cat("========================================\n\n")

cat("A. VARIABLES CONTINUES\n\n")

# Liste des variables continues
vars_continues <- c("age", "nb_enfants", "risk_phys_index", 
                    "risk_prof_index", "risk_finance")

# Calcul des statistiques
stats_continues <- df_model %>%
  select(all_of(vars_continues)) %>%
  summarise(across(
    everything(),
    list(
      N = ~sum(!is.na(.)),
      Moyenne = ~mean(., na.rm = TRUE),
      Ecart_type = ~sd(., na.rm = TRUE),
      Mediane = ~median(., na.rm = TRUE),
      Min = ~min(., na.rm = TRUE),
      Max = ~max(., na.rm = TRUE)
    ),
    .names = "{.col}_{.fn}"
  )) %>%
  pivot_longer(everything(), 
               names_to = c("Variable", ".value"),
               names_pattern = "(.+)_(.+)")

print(as.data.frame(round(stats_continues[,-1], 2)))
cat("\n")






library(ggplot2)

cat("\n========================================\n")
cat("4. PRODUCTION DES GRAPHIQUES\n")
cat("========================================\n\n")

# ---- GRAPHIQUE 1 : Distribution de l'âge ----
g1 <- ggplot(df_model, aes(x = age, fill = factor(smoker))) +
  geom_histogram(position = "identity", alpha = 0.6, bins = 30) +
  scale_fill_manual(
    values = c("0" = "steelblue", "1" = "coral"),
    labels = c("Non-fumeur", "Fumeur"),
    name = ""
  ) +
  labs(
    title = "Distribution de l'âge selon le statut tabagique",
    x = "Âge (années)", 
    y = "Effectifs"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

print(g1)
ggsave("graph1_age_distribution.png", g1, width = 8, height = 5, dpi = 300)




library(tidyverse)
library(ggplot2)

# ==============================================================================
# ÉTAPE 1 : CRÉER LES VARIABLES CATÉGORIELLES NÉCESSAIRES
# ==============================================================================

cat("\n========================================\n")
cat("CRÉATION DES VARIABLES RECODÉES\n")
cat("========================================\n\n")

# Sexe (label)
df_model$sexe_label <- factor(df_model$female, 
                              levels = c(0, 1), 
                              labels = c("Homme", "Femme"))

# Âge par tranches
df_model$age_cat <- cut(df_model$age, 
                        breaks = c(17, 29, 44, 59, 80),
                        labels = c("18-29 ans", "30-44 ans", 
                                   "45-59 ans", "60+ ans"),
                        right = TRUE)

# Niveau d'éducation regroupé
df_model$educ_cat <- cut(df_model$niveau_etude,
                         breaks = c(-1, 2, 4, 7),
                         labels = c("Faible (0-2)", 
                                    "Moyen (3-4)", 
                                    "Élevé (5-7)"),
                         right = TRUE)

# Revenu personnel regroupé
df_model$revenu_cat <- cut(df_model$revenu_perso_cat,
                           breaks = c(0, 2, 5, 7),
                           labels = c("Faible (1-2)", 
                                      "Moyen (3-5)", 
                                      "Élevé (6-7)"),
                           right = TRUE)

# Alcool (label)
df_model$alcool_label <- factor(df_model$alcool_weekly, 
                                levels = c(0, 1),
                                labels = c("Non", "Oui"))

# Enfants à charge (label)
df_model$enfants_label <- factor(df_model$enfants_charge, 
                                 levels = c(0, 1),
                                 labels = c("Non", "Oui"))

# Fumeur (label)
df_model$smoker_label <- factor(df_model$smoker, 
                                levels = c(0, 1), 
                                labels = c("Non-fumeur", "Fumeur"))

cat("✅ Variables catégorielles créées avec succès\n\n")

# Vérification
cat("Vérification des nouvelles variables :\n")
cat("- educ_cat    :", class(df_model$educ_cat), "\n")
cat("- age_cat     :", class(df_model$age_cat), "\n")
cat("- revenu_cat  :", class(df_model$revenu_cat), "\n\n")








# ---- GRAPHIQUE 2 : Prévalence par niveau d'éducation ----
prev_educ <- df_model %>%
  filter(!is.na(educ_cat)) %>%
  group_by(educ_cat) %>%
  summarise(
    pct_fumeurs = mean(smoker, na.rm = TRUE) * 100,
    n = n(),
    .groups = "drop"
  ) %>%
  mutate(se = sqrt(pct_fumeurs * (100 - pct_fumeurs) / n))

g2 <- ggplot(prev_educ, aes(x = educ_cat, y = pct_fumeurs)) +
  geom_col(fill = "coral", alpha = 0.8) +
  geom_errorbar(
    aes(ymin = pct_fumeurs - 1.96 * se, 
        ymax = pct_fumeurs + 1.96 * se), 
    width = 0.2
  ) +
  geom_text(
    aes(label = paste0(round(pct_fumeurs, 1), "%")), 
    vjust = -2, 
    size = 4
  ) +
  labs(
    title = "Prévalence du tabagisme selon le niveau d'éducation",
    subtitle = "Gradient socio-économique du tabagisme",
    x = "Niveau d'éducation", 
    y = "% de fumeurs",
    caption = "Barres d'erreur : intervalle de confiance à 95%"
  ) +
  theme_minimal(base_size = 12) +
  ylim(0, max(prev_educ$pct_fumeurs) + 10)

print(g2)
ggsave("graph2_tabac_education.png", g2, width = 8, height = 5, dpi = 300)
cat("✅ Graphique 2 sauvegardé\n")









prev_revenu <- df_model %>%
  filter(!is.na(revenu_cat)) %>%
  group_by(revenu_cat) %>%
  summarise(
    pct_fumeurs = mean(smoker, na.rm = TRUE) * 100,
    n = n(),
    .groups = "drop"
  ) %>%
  mutate(se = sqrt(pct_fumeurs * (100 - pct_fumeurs) / n))

g3 <- ggplot(prev_revenu, aes(x = revenu_cat, y = pct_fumeurs)) +
  geom_col(fill = "steelblue", alpha = 0.8) +
  geom_errorbar(
    aes(ymin = pct_fumeurs - 1.96 * se, 
        ymax = pct_fumeurs + 1.96 * se), 
    width = 0.2
  ) +
  geom_text(
    aes(label = paste0(round(pct_fumeurs, 1), "%")), 
    vjust = -2, 
    size = 4
  ) +
  labs(
    title = "Prévalence du tabagisme selon le revenu personnel",
    x = "Catégorie de revenu", 
    y = "% de fumeurs",
    caption = "Barres d'erreur : intervalle de confiance à 95%"
  ) +
  theme_minimal(base_size = 12) +
  ylim(0, max(prev_revenu$pct_fumeurs) + 10)

print(g3)
ggsave("graph3_tabac_revenu.png", g3, width = 8, height = 5, dpi = 300)
cat("✅ Graphique 3 sauvegardé\n")






#GRAPHIQUE 4 : Prévalence par âge et sexe ----
  prev_age_sexe <- df_model %>%
  filter(!is.na(age_cat) & !is.na(sexe_label)) %>%
  group_by(age_cat, sexe_label) %>%
  summarise(
    pct_fumeurs = mean(smoker, na.rm = TRUE) * 100,
    .groups = "drop"
  )

g4 <- ggplot(prev_age_sexe, aes(x = age_cat, y = pct_fumeurs, 
                                color = sexe_label, group = sexe_label)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(
    values = c("Homme" = "navy", "Femme" = "darkred"),
    name = "Sexe"
  ) +
  labs(
    title = "Prévalence du tabagisme par âge et sexe",
    x = "Tranche d'âge", 
    y = "% de fumeurs"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

print(g4)
ggsave("graph4_tabac_age_sexe.png", g4, width = 8, height = 5, dpi = 300)
cat("✅ Graphique 4 sauvegardé\n")

# ---- GRAPHIQUE 5 : Box plots des indices de risque ----
df_risk <- df_model %>%
  select(smoker_label, risk_finance, risk_phys_index, risk_prof_index) %>%
  pivot_longer(
    cols = starts_with("risk"), 
    names_to = "type_risque", 
    values_to = "score"
  ) %>%
  mutate(
    type_risque = recode(type_risque,
                         "risk_finance" = "Risque financier",
                         "risk_phys_index" = "Risque physique",
                         "risk_prof_index" = "Risque professionnel"
    )
  )

g5 <- ggplot(df_risk, aes(x = smoker_label, y = score, fill = smoker_label)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  facet_wrap(~type_risque, scales = "free_y") +
  scale_fill_manual(
    values = c("Non-fumeur" = "steelblue", "Fumeur" = "coral")
  ) +
  labs(
    title = "Distribution des indices de risque selon le statut tabagique",
    subtitle = "Comparaison fumeurs vs non-fumeurs",
    x = "", 
    y = "Score de risque"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

print(g5)
ggsave("graph5_risques_boxplot.png", g5, width = 10, height = 4, dpi = 300)
cat("✅ Graphique 5 sauvegardé\n")

















prev_age_sexe <- df_model %>%
  filter(!is.na(age_cat) & !is.na(sexe_label)) %>%
  group_by(age_cat, sexe_label) %>%
  summarise(
    pct_fumeurs = mean(smoker, na.rm = TRUE) * 100,
    .groups = "drop"
  )

g4 <- ggplot(prev_age_sexe, aes(x = age_cat, y = pct_fumeurs, 
                                color = sexe_label, group = sexe_label)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(
    values = c("Homme" = "navy", "Femme" = "darkred"),
    name = "Sexe"
  ) +
  labs(
    title = "Prévalence du tabagisme par âge et sexe",
    x = "Tranche d'âge", 
    y = "% de fumeurs"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

print(g4)
ggsave("graph4_tabac_age_sexe.png", g4, width = 8, height = 5, dpi = 300)
cat("✅ Graphique 4 sauvegardé\n")















#PARTIE 5 : MATRICE DE CORRÉLATIONS
# ==============================================================================

library(corrplot)

cat("\n========================================\n")
cat("5. MATRICE DE CORRÉLATIONS\n")
cat("========================================\n\n")

vars_corr <- df_model %>%
  select(
    smoker, age, female, niveau_etude, revenu_perso_cat, 
    nb_enfants, risk_finance, risk_phys_index, 
    risk_prof_index, alcool_weekly, enfants_charge
  ) %>%
  na.omit()

matrice_corr <- cor(vars_corr)

cat("Matrice de corrélations (valeurs numériques) :\n\n")
print(round(matrice_corr, 3))
cat("\n")

png("graph6_matrice_correlation.png", width = 1000, height = 1000, res = 120)
corrplot(
  matrice_corr, 
  method = "color", 
  type = "upper",
  tl.col = "black", 
  tl.srt = 45,
  tl.cex = 0.9,
  addCoef.col = "black", 
  number.cex = 0.7,
  col = colorRampPalette(c("#3B9AB2", "white", "#E63946"))(200),
  title = "Matrice de corrélations entre variables",
  mar = c(0, 0, 2, 0)
)
dev.off()

cat("✅ Graphique 6 sauvegardé\n\n")







library(ggplot2)
library(reshape2)

# Transformer la matrice en format long
matrice_long <- melt(matrice_corr)

# Graphique ggplot2
g_corr <- ggplot(matrice_long, aes(Var1, Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(value, 2)), color = "black", size = 3) +
  scale_fill_gradient2(
    low = "#2166AC", 
    mid = "white", 
    high = "#B2182B",
    midpoint = 0,
    limit = c(-1, 1),
    name = "Corrélation"
  ) +
  labs(
    title = "Matrice de corrélations - Déterminants du tabagisme",
    x = "", 
    y = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right"
  ) +
  coord_fixed()

print(g_corr)
ggsave("graph6_matrice_correlation_ggplot.png", g_corr, 
       width = 10, height = 9, dpi = 300)

cat("✅ Graphique ggplot2 sauvegardé\n\n")








install.packages("margins")

install.packages("ggeffects")
install.packages("pROC")


library(tidyverse)
library(broom)
library(margins)
library(ggeffects)
library(pROC)





 
# ==============================================================================
# ÉTAPE 2 : MODÈLE 1 - LOGIT SIMPLE (EFFETS PRINCIPAUX)
# ==============================================================================

cat("\n========================================\n")
cat("MODÈLE 1 : LOGIT SIMPLE (EFFETS PRINCIPAUX)\n")
cat("========================================\n\n")

# Estimation du modèle
model1 <- glm(
  smoker ~ age + female + educ_cat + revenu_cat + 
    statut_prof3  + 
    enfants_charge + 
    risk_finance + risk_phys_index + risk_prof_index + 
    alcool_weekly,
  data = df_logit,
  family = binomial(link = "logit")
)

# Résumé du modèle
cat("RÉSULTATS DU MODÈLE 1 :\n\n")
summary(model1)



# Pseudo R² de McFadden
null_model <- glm(smoker ~ 1, data = df_logit, family = binomial)
pseudo_r2_mcfadden1 <- 1 - (logLik(model1) / logLik(null_model))
cat("Pseudo R² (McFadden) :", round(as.numeric(pseudo_r2_mcfadden1), 4), "\n\n")




































df_logit <- df_logit %>%
  mutate(
    statut_prof3 = case_when(
      statut_prof %in% c(1,2) ~ "Salarié",
      statut_prof %in% c(3,4,5) ~ "Indépendant",
      statut_prof %in% c(6,7,8,9) ~ "Inactif",
      TRUE ~ NA_character_
    ),
    statut_prof3 = factor(statut_prof3, levels = c("Salarié", "Indépendant", "Inactif"))
  )


cat("Interactions incluses :\n")
cat("  1. Éducation × Revenu (H1 : capital socio-économique)\n")
cat("  2. Âge × Sexe (H2 : effet démographique différencié)\n")
cat("  3. Risque financier × Éducation (H3 : prise de risque)\n")
cat("  4. Alcool × Sexe (H4 : comportements associés)\n\n")






model2 <- glm(
  smoker ~ age + female + educ_cat + revenu_cat + 
    statut_prof3 +  
    enfants_charge + 
    risk_finance + risk_phys_index + risk_prof_index + 
    alcool_weekly +
    # INTERACTIONS
    niveau_etude:revenu_perso_cat +          # H1
    age:female +                              # H2
    risk_finance:niveau_etude +               # H3
    alcool_weekly:female,                     # H4
  data = df_logit,
  family = binomial(link = "logit")
)

# Résumé du modèle
cat("RÉSULTATS DU MODÈLE 2 :\n\n")
summary(model2)

# Qualité d'ajustement
cat("\n--- INDICATEURS D'AJUSTEMENT MODÈLE 2 ---\n")
cat("Log-Likelihood :", round(logLik(model2)[1], 2), "\n")
cat("AIC :", round(AIC(model2), 2), "\n")
cat("BIC :", round(BIC(model2), 2), "\n")

pseudo_r2_mcfadden2 <- 1 - (logLik(model2) / logLik(null_model))
cat("Pseudo R² (McFadden) :", round(as.numeric(pseudo_r2_mcfadden2), 4), "\n\n")










install.packages("margins")  # si jamais pas encore installé
library(margins)






















