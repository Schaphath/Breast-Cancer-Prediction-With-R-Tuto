
"
- Problématique : 

Le cancer du sein est l’un des cancers les plus fréquents chez la femme et un enjeu majeur de santé publique. Le diagnostic repose souvent sur des examens d’imagerie médicale et des biopsies, mais ces approches peuvent être invasives, coûteuses et longues.

- La question que nous posons ici est la suivante :

Peut-on prédire efficacement si une tumeur mammaire est bénigne ou maligne à partir de caractéristiques morphologiques extraites d’images de biopsies ?

- Objectifs :

Justesse > 90%.

Sensitivity > 95%

Spécificity > 95%

- En développant des modèles prédictifs :

On peut aider les médecins à identifier plus rapidement les cas à risque. On teste quelles variables (moyennes, écarts-types ou valeurs extrêmes) sont les plus utiles pour la classification.

Présentation du jeu de données

Le jeu de données provient de la Wisconsin Breast Cancer Dataset (WBCD). Taille de l’échantillon : 569 patientes.

- Variable cible : diagnosis : B (Benign) ou M (Malignant).

Variables explicatives (30 au total) : Ces variables décrivent des caractéristiques géométriques et texturales des noyaux cellulaires mesurés sur des images de biopsie :

Moyenne des mesures (par ex. radius_mean, texture_mean, …)

Écart-type des mesures (par ex. radius_se, texture_se, …)

Valeurs extrêmes (worst) (par ex. radius_worst, texture_worst, …)

"



library(tidyverse)

# path 
pathwd <- c("C:/Users/LENOVO/Documents/ProjetsDS_sous_R/Projet1")
setwd(pathwd)

# dataset 
cancer <- read.csv("cancer.csv", header = TRUE)

# premières lignes du dataset 
head(cancer)


# Suppression de la colonne X et Id, elles sont inutiles 
cancer <- cancer %>% select(-c(id, X))

# recoder la variable cible en facteur 
cancer$diagnosis <- ifelse(cancer$diagnosis=="B",0,1)
cancer$diagnosis <- as.factor(cancer$diagnosis)

# Déctection de doublons 
cancer_dupliced <- duplicated(cancer)
sum(cancer_dupliced=="FALSE") # Aucun doublon 

# Présence de données manquantes ? 
#install.packages(c("visdat", "naniar", "DataExplorer"))
library(visdat)
library(naniar)

cancer %>% visdat:: vis_miss() # Aucune données manquantes 
cancer %>% naniar::gg_miss_var()

# Description des données 
library(summarytools)

# 1ere description des données
cancer %>% dplyr::select(-diagnosis) %>% 
  summarytools::descr(headings = FALSE, 
                      transpose = TRUE, 
                      stats = c("mean", "sd", "min", "max", 
                                "skewness", "kurtosis", "N"))

# Variable catégorielle   
cancer %>% summarytools::freq(headings = FALSE)

# Description des variables selon la varibale diagnostique : 
stby(data =  cancer, INDICES =  diagnosis, FUN = descr,
     heading=FALSE,transpose =TRUE, 
     stats = c("mean", "sd", "min", "max", 
               "skewness", "kurtosis", "N"))


# Visualisation des données 
library(ggplot2)

# Fonction pour tracer plusieurs graphiques de densité
density_plot <- function(data, vars_num, target_var) {
  
  # Vérifier si la cible existe
  if (!(target_var %in% names(data))) {
    stop("La variable cible n'existe pas dans le data frame.")
  }
  
  # Forcer la cible en facteur (utile pour ggplot)
  data[[target_var]] <- as.factor(data[[target_var]])
  
  # Boucle sur chaque variable numérique
  for (var in vars_num) {
    
    if (!(var %in% names(data))) {
      warning(paste("Variable", var, "non trouvée. Passage à la suivante."))
      next
    }
    
    p <- ggplot(data, aes_string(x = var, fill = target_var)) +
      geom_density(alpha = 0.4) +
      labs(
        title = paste("Densité de", var),
        x = var,
        y = "Densité",
        fill = target_var
      ) +
      theme_minimal()
    
    print(p)  
  }
}

# Graphiques  
vars_select <- cancer %>% dplyr:: select(- diagnosis) %>% names()
density_plot(data = cancer, vars_num = vars_select, target_var="diagnosis")

# Quelles sont les variables importantes : sélection de variables 
cancer$diagnosis <- as.factor(cancer$diagnosis)
modele_lg <- glm(diagnosis~., data = cancer, family = binomial())
summary(modele_lg)

step(modele_lg)

# modele apres selection 
modele_lg_select <- glm(formula = diagnosis ~ radius_mean + texture_mean + area_mean + 
                          smoothness_mean + compactness_mean + concavity_mean + concave.points_mean + 
                          symmetry_mean + fractal_dimension_mean + perimeter_se + area_se + 
                          smoothness_se + compactness_se + concavity_se + concave.points_se + 
                          symmetry_se + fractal_dimension_se + radius_worst + texture_worst + 
                          perimeter_worst + area_worst + concavity_worst + symmetry_worst + 
                          fractal_dimension_worst, family = binomial(), data = cancer)
summary(modele_lg_select)


# Sélection des moyenne 
data_mean <- cancer %>% select(diagnosis, ends_with("mean"))
modele_lg <- glm(diagnosis~., data = data_mean, family = binomial())
summary(modele_lg)

# sélection de variables 
step(modele_lg)

modele_lg_select <- glm(formula = diagnosis ~ radius_mean + texture_mean + area_mean + 
      smoothness_mean + concave.points_mean + symmetry_mean, family = binomial(), 
    data = data_mean)

summary(modele_lg_select)



# Sélection des se 
data_se <- cancer %>% select(diagnosis, ends_with("se"))
modele_lg_se <- glm(diagnosis~., data = data_se, family = binomial())
summary(modele_lg_se)

# sélection de variables 
step(modele_lg_se)

modele_lg_select_se <- glm(formula = diagnosis ~ radius_se + area_se + compactness_se + 
                          fractal_dimension_se, family = binomial(), data = data_se)

summary(modele_lg_select_se)



# Sélection des worst
data_worst <- cancer %>% select(diagnosis, ends_with("worst"))
modele_lg_wo <- glm(diagnosis~., data = data_worst, family = binomial())
summary(modele_lg_wo)

# sélection de variables 
step(modele_lg_wo)

modele_lg_select_wo <- glm(formula = diagnosis ~ texture_worst + area_worst + smoothness_worst + 
                             compactness_worst + concavity_worst + concave.points_worst + 
                             symmetry_worst, family = binomial(), data = data_worst)

summary(modele_lg_select_wo)

#AUC
auc_worst <- roc(data_worst$diagnosis, predict(modele_lg_select_wo, type="response"))$auc
auc_worst

# test de rapport de vraissemblance 
test_mean_wo <- anova(modele_lg_select, modele_lg_select_wo, test = "Chisq")
test_se_wo <- anova(modele_lg_select_se, modele_lg_select_wo, test = "Chisq")


# ACP
X <- cancer[, -which(names(cancer) == "diagnosis")]

# Normalisation
X_scaled <- scale(X)

# ACP
pca <- prcomp(X_scaled, center = TRUE, scale. = TRUE)
summary(pca)

# Sélection des 10 premières composantes (par ex.)
PCs <- as.data.frame(pca$x[, 1:10])
PCs$diagnosis <- cancer$diagnosis

# Modèle logistique sur les PCs
modele_pca <- glm(diagnosis ~ ., family = binomial, data = PCs)

# AUC
auc_pca <- roc(PCs$diagnosis, predict(modele_pca, type="response"))$auc
auc_pca



# Modèle avec pénalisation lasso
library(glmnet)

# X = toutes les variables numériques
X <- model.matrix(diagnosis ~ ., data=cancer)[, -1]
y <- cancer$diagnosis  # doit être 0/1

# Lasso avec validation croisée
set.seed(123)
fit_lasso <- cv.glmnet(X, y, family="binomial", alpha=1)

# Lambda optimal
fit_lasso$lambda.min
fit_lasso$lambda.1se

# Coefficients sélectionnés
coef(fit_lasso, s = "lambda.1se")

# Prédictions et AUC
pred_lasso <- predict(fit_lasso, newx = X, s="lambda.1se", type="response")
auc_lasso <- roc(y, as.vector(pred_lasso))$auc
auc_lasso

plot(fit_lasso)



# Modele regression avec sélection des variables 
data_cancer_lasso <- cancer %>% select(texture_mean, concave.points_mean, 
                                      radius_se, fractal_dimension_se, 
                                      radius_worst, texture_worst, smoothness_worst, 
                                      concavity_worst, concave.points_worst, 
                                      symmetry_worst, diagnosis)


modele_lg_select_lasso <- glm(formula = diagnosis ~., data=data_cancer_lasso,
                              family = binomial())

summary(modele_lg_select_lasso)


aic_modeles <- AIC(modele_lg_select, modele_lg_select_se, 
    modele_lg_select_wo, modele_lg_select_lasso)
aic_modeles <- as.data.frame(aic_modeles)


############################################################

# Import caret packages  
library(caret)
train_index <- createDataPartition(data_cancer_lasso$diagnosis, p=0.8, list = F, times = 1)

train_data <- data_cancer_lasso[train_index, ]
test_data <- data_cancer_lasso[-train_index, ]

# Variance 
variance_Predictor <- train_data %>% select(-diagnosis) %>% 
  nearZeroVar(saveMetrics = T)

variance_Predictor

# Analyse de la correltion 
train_cor <- train_data %>% select(-diagnosis)
correlation <- cor(train_cor)
correlation


# Selection de variables
library(randomForest)

# Sclae data 
train_scale_data <- preProcess(train_data, method = c("center", "scale"))
train_data <- predict(train_scale_data, train_data)
test_data <- predict(train_scale_data, test_data)

# random forest model 
set.seed(123)
df <- train_data
# train_data <- train_data %>% select(-texture_se)
rf_model <- randomForest(diagnosis~., data = train_data,importance = T)  
print(rf_model)

# Performance on data training 
accuracy_train <- sum(diag(rf_model$confusion))/sum(rf_model$confusion)
accuracy_train

# Importance variables 
importance(rf_model)

# plot importance variables 
varImpPlot(rf_model)


# Predict 
y_pred <- predict(rf_model, test_data)
conf_matrix <- confusionMatrix(y_pred, test_data$diagnosis, positive = "1")
conf_matrix



################################################

library(xgboost)


# Préparer les données 
X <- as.matrix(data_cancer_lasso[, -which(names(data_cancer_lasso) == "diagnosis")])
y <- ifelse(data_cancer_lasso$diagnosis == "M", 1, 0)  # M = Malignant, B = Benign


# Séparation train/test
set.seed(123)
trainIndex <- createDataPartition(y, p = .8, list = FALSE)
X_train <- X[trainIndex, ]
X_test  <- X[-trainIndex, ]
y_train <- y[trainIndex]
y_test  <- y[-trainIndex]

# Conversion en format DMatrix (optimisé pour XGBoost)
dtrain <- xgb.DMatrix(data = X_train, label = y_train)
dtest  <- xgb.DMatrix(data = X_test,  label = y_test)

# Paramètres de base
params <- list(
  booster = "gbtree",
  objective = "binary:logistic", # car variable binaire
  eval_metric = "error"
)

# Entraînement du modèle
xgb_model <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 100, # nombre d’arbres
  watchlist = list(train = dtrain, test = dtest),
  early_stopping_rounds = 10, # stop si plus d’amélioration
  verbose = 1
)

# Prédiction
pred_prob <- predict(xgb_model, X_test)
pred_class <- ifelse(pred_prob > 0.5, 1, 0)

# Évaluation
confusionMatrix(as.factor(pred_class), as.factor(y_test))


