# socioeconomic-determinants-of-smoking-france

Ce projet analyse les déterminants socio-économiques, démographiques
et comportementaux du tabagisme en France à partir des données de
l’enquête Cepremap.

L’objectif est d’identifier les facteurs individuels et sociaux
qui influencent la probabilité de fumer, en mobilisant les outils
de l’économie de la santé et de l’économétrie appliquée.

## Problématique
Dans quelle mesure les caractéristiques socio-économiques
des individus influencent-elles la probabilité de fumer en France ?

## Données
Les données proviennent de l’enquête Cepremap et portent sur
1 220 individus âgés de 18 à 79 ans.

La variable dépendante est :
- `smoker` : indicateur binaire du tabagisme (1 = fumeur, 0 = non-fumeur)

Les principales variables explicatives incluent :
- âge et sexe
- niveau d’éducation
- revenu personnel et revenu du foyer
- statut professionnel
- enfants à charge
- consommation régulière d’alcool
- indicateurs de prise de risque (financier, physique et professionnel)

## Méthodologie
- Analyse statistique descriptive
- Modélisation économétrique par régression logistique (Logit)
- Estimation de deux modèles :
  - un modèle de base avec effets directs
  - un modèle étendu intégrant des interactions
- Comparaison des modèles (significativité, interprétabilité, AIC)

## Résultats principaux
- L’âge et le niveau d’éducation réduisent significativement
  la probabilité de fumer.
- La consommation régulière d’alcool est fortement associée
  au tabagisme.
- La présence d’enfants à charge augmente la probabilité de fumer.
- Les interactions n’améliorent pas significativement le pouvoir explicatif,
  ce qui plaide en faveur d’un modèle parcimonieux.

## Contenu du dépôt
- `/report/` : rapport académique complet
- `/data/` : description des données et des variables
- `/scripts/` : scripts d’estimation économétrique

## Auteure
ANDE Irene  

Master 2 – Ingénierie de Données  Evaluation Econométrique
Université d’Angers (2025–2026)
