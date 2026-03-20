#### Libraries ####
library(dplyr)
library(caret)
library(pROC)
library(ranger)
library(xgboost)
library(rcompanion)
library(ggplot2)
library(scales)

#### Data modeling ####

########################################################

#### Variabelscreening og reduktion ####

# Start med alle relevante variable
# Kun SP fjernes på forhånd pga. EDA
model_data <- cleaned %>%
  dplyr::select(-SP_grouped)

########################################################
#### Cramér's V-matrix for kategoriske variable ####

# Vælg kategoriske variable + binære indikatorvariable
cat_vars <- model_data %>%
  dplyr::select(-Cancelled) %>%
  dplyr::select(where(~ is.factor(.) || dplyr::n_distinct(.) == 2), InstallCode_num) %>%
  mutate(across(everything(), as.factor)) %>%
  dplyr::select(where(~ nlevels(.) > 1))

# Funktion til Cramér's V
cramers_v <- function(x, y) {
  unname(rcompanion::cramerV(x, y, bias.correct = TRUE))
}

# Byg matrix
cv_matrix <- sapply(cat_vars, function(x) {
  sapply(cat_vars, function(y) cramers_v(x, y))
})

# Sortér variable 
var_order <- names(sort(colMeans(cv_matrix), decreasing = TRUE))

# Gør matrix til dataframe
cv_df_plot <- as.data.frame(as.table(cv_matrix)) %>%
  rename(var1 = Var1, var2 = Var2, cramers_v = Freq) %>%
  mutate(
    var1 = factor(var1, levels = var_order),
    var2 = factor(var2, levels = var_order)
  ) %>%
  filter(as.numeric(var1) < as.numeric(var2))  # kun øvre trekant

# Plot
ggplot(cv_df_plot, aes(x = var2, y = var1, fill = cramers_v)) +
  
  geom_tile(color = "white", linewidth = 0.6) +
  
  geom_text(
    aes(
      label = sprintf("%.2f", cramers_v),
      fontface = ifelse(cramers_v >= 0.80, "bold", "plain"),
      color = ifelse(cramers_v >= 0.75, "white", "black")
    ),
    size = 3.6
  ) +
  
  scale_color_identity() +
  
  scale_fill_gradient2(
    low = "#F7FBFF",
    mid = "#6BAED6",
    high = "#08306B",
    midpoint = 0.40,
    limits = c(0, 1),
    name = "Cramér's V"
  ) +
  
  labs(
    title = "Cramér's V mellem kategoriske variable",
    x = NULL,
    y = NULL,
    caption = "Kilde: TDC NET"
  ) +
  
  coord_equal() +
  
  theme_minimal(base_size = 13) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 11,
      color = "black"   # 🔥 sort tekst
    ),
    
    axis.text.y = element_text(
      size = 11,
      color = "black"   # 🔥 sort tekst
    ),
    
    axis.title = element_text(color = "black"),
    
    plot.title = element_text(
      face = "bold",
      hjust = 0.5,
      size = 18,
      color = "black"
    ),
    
    legend.title = element_text(face = "bold", color = "black"),
    legend.text = element_text(color = "black"),
    
    plot.caption = element_text(
      hjust = 1,
      size = 10,
      colour = "grey40"
    ),
    
    plot.margin = margin(15, 20, 40, 15)
  )


########################################################
#### 2) Fjern redundante kategoriske variable ####

model_data <- model_data %>%
  dplyr::select(
    -DIY_Description,
    -Digging_needed,
    -HasCADY,
    -KAP
  )

########################################################
#### Træning og testdata ####

set.seed(123)

train_index <- createDataPartition(
  model_data$Cancelled,
  p = 0.8,
  list = FALSE
)

train_data <- model_data[train_index, , drop = FALSE]
test_data  <- model_data[-train_index, , drop = FALSE]

# ID-data til visualisering/dashboard
train_data_id <- cleaned_with_id[train_index, , drop = FALSE]
test_data_id  <- cleaned_with_id[-train_index, , drop = FALSE]

# Tjek klassefordeling
prop.table(table(model_data$Cancelled))
prop.table(table(train_data$Cancelled))
prop.table(table(test_data$Cancelled))

########################################################
#### Klassifikationsmodeller ####

########################################################
#### 1) Logistisk regression ####

log_model <- glm(
  Cancelled ~ .,
  data = train_data,
  family = binomial
)

summary(log_model)
exp(coef(log_model))

# Predikterede sandsynligheder på træningsdata
train_pred_prob <- predict(log_model, train_data, type = "response")

# ROC på træningsdata
train_roc_obj <- roc(train_data$Cancelled, train_pred_prob)

# Optimal cutoff via Youden's J
youden_cut <- coords(
  train_roc_obj,
  x = "best",
  best.method = "youden",
  ret = c("threshold", "sensitivity", "specificity")
)

youden_cut

cutoff_youden <- as.numeric(youden_cut["threshold"])

# Predikterede sandsynligheder på testdata
pred_prob <- predict(log_model, test_data, type = "response")

# Klassificér testdata
pred_class_youden <- ifelse(pred_prob > cutoff_youden, 1, 0)
pred_class_youden <- factor(pred_class_youden, levels = c(0, 1))

# Confusion matrix
cm_youden <- confusionMatrix(
  pred_class_youden,
  factor(test_data$Cancelled, levels = c(0, 1)),
  positive = "1"
)

cm_youden

#### Confusion matrix-plot ####

cm_plot_youden <- as.data.frame(cm_youden$table) %>%
  dplyr::mutate(
    Prediction = factor(
      Prediction,
      levels = c("0", "1"),
      labels = c("Ikke-annulleret ordre (0)", "Annulleret ordre (1)")
    ),
    Reference = factor(
      Reference,
      levels = c("0", "1"),
      labels = c("Ikke-annulleret ordre (0)", "Annulleret ordre (1)")
    ),
    Type = dplyr::case_when(
      Prediction == "Ikke-annulleret ordre (0)" & Reference == "Ikke-annulleret ordre (0)" ~ "Korrekt ikke-annulleret",
      Prediction == "Ikke-annulleret ordre (0)" & Reference == "Annulleret ordre (1)" ~ "Forkert ikke-annulleret",
      Prediction == "Annulleret ordre (1)" & Reference == "Ikke-annulleret ordre (0)" ~ "Forkert klassificeret som annulleret",
      Prediction == "Annulleret ordre (1)" & Reference == "Annulleret ordre (1)" ~ "Korrekt annulleret"
    ),
    Fill = dplyr::case_when(
      Type %in% c("Korrekt ikke-annulleret", "Korrekt annulleret") ~ "Korrekt",
      TRUE ~ "Forkert"
    )
  )

ggplot(cm_plot_youden, aes(x = Reference, y = Prediction, fill = Fill)) +
  geom_tile(color = "black", linewidth = 0.8) +
  geom_text(
    aes(label = paste0(Type, "\n", scales::number(Freq, big.mark = ".", decimal.mark = ","))),
    size = 5,
    fontface = "bold"
  ) +
  scale_fill_manual(values = c("Korrekt" = "#BDD7B0", "Forkert" = "#E7C0B3")) +
  labs(
    title = paste0(
      "Confusion matrix – logistisk regressionsmodel\n",
      "(Youden-cutoff fra træningsdata = ", round(cutoff_youden, 3), ")"
    ),
    x = "Faktisk ordrestatus",
    y = "Forudsagt ordrestatus",
    caption = "Kilde: TDC NET"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#### ROC-kurve og AUC ####

roc_obj <- roc(test_data$Cancelled, pred_prob)

roc_df <- data.frame(
  tpr = roc_obj$sensitivities,
  fpr = 1 - roc_obj$specificities
)

log_test_sens <- cm_youden$byClass["Sensitivity"]
log_test_spec <- cm_youden$byClass["Specificity"]

youden_point <- data.frame(
  fpr = 1 - as.numeric(log_test_spec),
  tpr = as.numeric(log_test_sens)
)

ggplot(roc_df, aes(x = fpr, y = tpr)) +
  geom_line(color = "#2C7FB8", linewidth = 1.2) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_point(
    data = youden_point,
    aes(x = fpr, y = tpr),
    color = "red",
    size = 3
  ) +
  annotate(
    "label",
    x = youden_point$fpr,
    y = youden_point$tpr,
    label = paste0("Youden cutoff = ", round(cutoff_youden, 3)),
    hjust = -0.05,
    vjust = -0.6,
    size = 4,
    fill = "white"
  ) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    title = "ROC-kurve – logistisk regressionsmodel",
    x = "1 − Specificitet (False Positive Rate)",
    y = "Sensitivitet (True Positive Rate)",
    caption = "Kilde: TDC NET"
  ) +
  annotate(
    "label",
    x = 0.82,
    y = 0.15,
    label = paste("AUC =", round(auc(roc_obj), 3)),
    size = 5,
    fill = "white"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

########################################################
#### 2) Random Forest ####

train_data_rf <- train_data
test_data_rf  <- test_data

train_data_rf$Cancelled <- factor(train_data_rf$Cancelled, levels = c(0, 1))
test_data_rf$Cancelled  <- factor(test_data_rf$Cancelled, levels = c(0, 1))

set.seed(123)

rf_model <- ranger(
  Cancelled ~ .,
  data = train_data_rf,
  num.trees = 500,
  mtry = 4,
  importance = "impurity",
  probability = TRUE,
  seed = 123
)

rf_model

# Predikterede sandsynligheder på træningsdata
rf_train_prob <- predict(rf_model, data = train_data_rf)$predictions[, "1"]

# ROC på træningsdata
rf_train_roc <- roc(train_data_rf$Cancelled, rf_train_prob)

# Optimal cutoff via Youden's J
rf_youden <- coords(
  rf_train_roc,
  x = "best",
  best.method = "youden",
  ret = c("threshold", "sensitivity", "specificity")
)

rf_youden

rf_cutoff_youden <- as.numeric(rf_youden["threshold"])

# Prediktion på testdata
rf_pred_prob <- predict(rf_model, data = test_data_rf)$predictions[, "1"]

rf_pred_class_youden <- ifelse(rf_pred_prob > rf_cutoff_youden, 1, 0)
rf_pred_class_youden <- factor(rf_pred_class_youden, levels = c(0, 1))

rf_cm_youden <- confusionMatrix(
  rf_pred_class_youden,
  test_data_rf$Cancelled,
  positive = "1"
)

rf_cm_youden

#### Confusion matrix-plot ####

rf_cm_plot <- as.data.frame(rf_cm_youden$table) %>%
  mutate(
    Prediction = factor(
      Prediction,
      levels = c("0", "1"),
      labels = c("Ikke-annulleret ordre (0)", "Annulleret ordre (1)")
    ),
    Reference = factor(
      Reference,
      levels = c("0", "1"),
      labels = c("Ikke-annulleret ordre (0)", "Annulleret ordre (1)")
    ),
    Type = case_when(
      Prediction == "Ikke-annulleret ordre (0)" & Reference == "Ikke-annulleret ordre (0)" ~ "Korrekt ikke-annulleret",
      Prediction == "Ikke-annulleret ordre (0)" & Reference == "Annulleret ordre (1)" ~ "Forkert ikke-annulleret",
      Prediction == "Annulleret ordre (1)" & Reference == "Ikke-annulleret ordre (0)" ~ "Forkert klassificeret som annulleret",
      Prediction == "Annulleret ordre (1)" & Reference == "Annulleret ordre (1)" ~ "Korrekt annulleret"
    ),
    Fill = case_when(
      Type %in% c("Korrekt ikke-annulleret", "Korrekt annulleret") ~ "Korrekt",
      TRUE ~ "Forkert"
    )
  )

ggplot(rf_cm_plot, aes(x = Reference, y = Prediction, fill = Fill)) +
  geom_tile(color = "black", linewidth = 0.8) +
  geom_text(
    aes(label = paste0(Type, "\n", scales::number(Freq, big.mark = ".", decimal.mark = ","))),
    size = 5,
    fontface = "bold"
  ) +
  scale_fill_manual(values = c("Korrekt" = "#BDD7B0", "Forkert" = "#E7C0B3")) +
  labs(
    title = paste0(
      "Confusion matrix – Random Forest\n",
      "(Youden-cutoff fra træningsdata = ", round(rf_cutoff_youden, 3), ")"
    ),
    x = "Faktisk ordrestatus",
    y = "Forudsagt ordrestatus",
    caption = "Kilde: TDC NET"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#### ROC-kurve og AUC ####

rf_roc <- roc(test_data_rf$Cancelled, rf_pred_prob)

rf_roc_df <- data.frame(
  tpr = rf_roc$sensitivities,
  fpr = 1 - rf_roc$specificities
)

rf_test_sens <- rf_cm_youden$byClass["Sensitivity"]
rf_test_spec <- rf_cm_youden$byClass["Specificity"]

rf_youden_point <- data.frame(
  fpr = 1 - as.numeric(rf_test_spec),
  tpr = as.numeric(rf_test_sens)
)

ggplot(rf_roc_df, aes(x = fpr, y = tpr)) +
  geom_line(color = "#2C7FB8", linewidth = 1.2) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_point(
    data = rf_youden_point,
    aes(x = fpr, y = tpr),
    color = "red",
    size = 3
  ) +
  annotate(
    "label",
    x = rf_youden_point$fpr,
    y = rf_youden_point$tpr,
    label = paste0("Youden cutoff = ", round(rf_cutoff_youden, 3)),
    hjust = -0.05,
    vjust = -0.6,
    size = 4,
    fill = "white"
  ) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    title = "ROC-kurve – Random Forest",
    x = "1 − Specificitet (False Positive Rate)",
    y = "Sensitivitet (True Positive Rate)",
    caption = "Kilde: TDC NET"
  ) +
  annotate(
    "label",
    x = 0.82,
    y = 0.15,
    label = paste("AUC =", round(auc(rf_roc), 3)),
    size = 5,
    fill = "white"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#### Variable importance ####

imp_df <- data.frame(
  Variable = names(rf_model$variable.importance),
  MeanDecreaseGini = as.numeric(rf_model$variable.importance)
)

imp_df <- imp_df[order(imp_df$MeanDecreaseGini, decreasing = TRUE), ]

ggplot(head(imp_df, 10),
       aes(x = reorder(Variable, MeanDecreaseGini),
           y = MeanDecreaseGini)) +
  geom_col(fill = "#0a3c66") +
  coord_flip() +
  labs(
    title = "Top 10 vigtigste variable – Random Forest",
    x = NULL,
    y = "Mean decrease in Gini",
    caption = "Kilde: TDC NET"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(face = "bold")
  )

########################################################
#### 3) XGBoost ####

train_data_xgb <- train_data
test_data_xgb  <- test_data

y_train <- train_data_xgb$Cancelled
y_test  <- test_data_xgb$Cancelled

train_x_raw <- train_data_xgb[, setdiff(names(train_data_xgb), "Cancelled")]
test_x_raw  <- test_data_xgb[, setdiff(names(test_data_xgb), "Cancelled")]

# Dummy-kodning
dummies <- dummyVars(~ ., data = train_x_raw, fullRank = TRUE)

x_train <- predict(dummies, newdata = train_x_raw)
x_test  <- predict(dummies, newdata = test_x_raw)

dtrain <- xgb.DMatrix(data = as.matrix(x_train), label = y_train)
dtest  <- xgb.DMatrix(data = as.matrix(x_test), label = y_test)

params <- list(
  objective = "binary:logistic",
  eval_metric = "auc",
  max_depth = 6,
  eta = 0.1,
  subsample = 0.8,
  colsample_bytree = 0.8
)

set.seed(123)

xgb_model <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 100,
  verbose = 0
)

# Prediktion på træningsdata
xgb_train_prob <- predict(xgb_model, dtrain)

# ROC på træningsdata
xgb_train_roc <- roc(y_train, xgb_train_prob)

# Optimal cutoff
xgb_youden <- coords(
  xgb_train_roc,
  x = "best",
  best.method = "youden",
  ret = c("threshold", "sensitivity", "specificity")
)

xgb_youden

xgb_cutoff_youden <- as.numeric(xgb_youden["threshold"])

# Prediktion på testdata
xgb_pred_prob <- predict(xgb_model, dtest)

xgb_pred_class_youden <- ifelse(xgb_pred_prob > xgb_cutoff_youden, 1, 0)
xgb_pred_class_youden <- factor(xgb_pred_class_youden, levels = c(0, 1))

xgb_cm_youden <- confusionMatrix(
  xgb_pred_class_youden,
  factor(y_test, levels = c(0, 1)),
  positive = "1"
)

xgb_cm_youden

#### Confusion matrix-plot ####

xgb_cm_plot <- as.data.frame(xgb_cm_youden$table) %>%
  mutate(
    Prediction = factor(
      Prediction,
      levels = c("0", "1"),
      labels = c("Ikke-annulleret ordre (0)", "Annulleret ordre (1)")
    ),
    Reference = factor(
      Reference,
      levels = c("0", "1"),
      labels = c("Ikke-annulleret ordre (0)", "Annulleret ordre (1)")
    ),
    Type = case_when(
      Prediction == "Ikke-annulleret ordre (0)" & Reference == "Ikke-annulleret ordre (0)" ~ "Korrekt ikke-annulleret",
      Prediction == "Ikke-annulleret ordre (0)" & Reference == "Annulleret ordre (1)" ~ "Forkert ikke-annulleret",
      Prediction == "Annulleret ordre (1)" & Reference == "Ikke-annulleret ordre (0)" ~ "Forkert klassificeret som annulleret",
      Prediction == "Annulleret ordre (1)" & Reference == "Annulleret ordre (1)" ~ "Korrekt annulleret"
    ),
    Fill = case_when(
      Type %in% c("Korrekt ikke-annulleret", "Korrekt annulleret") ~ "Korrekt",
      TRUE ~ "Forkert"
    )
  )

ggplot(xgb_cm_plot, aes(x = Reference, y = Prediction, fill = Fill)) +
  geom_tile(color = "black", linewidth = 0.8) +
  geom_text(
    aes(label = paste0(Type, "\n", scales::number(Freq, big.mark = ".", decimal.mark = ","))),
    size = 5,
    fontface = "bold"
  ) +
  scale_fill_manual(values = c("Korrekt" = "#BDD7B0", "Forkert" = "#E7C0B3")) +
  labs(
    title = paste0(
      "Confusion matrix – XGBoost\n",
      "(Youden-cutoff fra træningsdata = ", round(xgb_cutoff_youden, 3), ")"
    ),
    x = "Faktisk ordrestatus",
    y = "Forudsagt ordrestatus",
    caption = "Kilde: TDC NET"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#### ROC-kurve og AUC ####

xgb_roc <- roc(y_test, xgb_pred_prob)

xgb_roc_df <- data.frame(
  tpr = xgb_roc$sensitivities,
  fpr = 1 - xgb_roc$specificities
)

xgb_test_sens <- xgb_cm_youden$byClass["Sensitivity"]
xgb_test_spec <- xgb_cm_youden$byClass["Specificity"]

xgb_youden_point <- data.frame(
  fpr = 1 - as.numeric(xgb_test_spec),
  tpr = as.numeric(xgb_test_sens)
)

ggplot(xgb_roc_df, aes(x = fpr, y = tpr)) +
  geom_line(color = "#2C7FB8", linewidth = 1.2) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_point(
    data = xgb_youden_point,
    aes(x = fpr, y = tpr),
    color = "red",
    size = 3
  ) +
  annotate(
    "label",
    x = xgb_youden_point$fpr,
    y = xgb_youden_point$tpr,
    label = paste0("Youden cutoff = ", round(xgb_cutoff_youden, 3)),
    hjust = -0.05,
    vjust = -0.6,
    size = 4,
    fill = "white"
  ) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    title = "ROC-kurve – XGBoost",
    x = "1 − Specificitet (False Positive Rate)",
    y = "Sensitivitet (True Positive Rate)",
    caption = "Kilde: TDC NET"
  ) +
  annotate(
    "label",
    x = 0.82,
    y = 0.15,
    label = paste("AUC =", round(auc(xgb_roc), 3)),
    size = 5,
    fill = "white"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#### Variable importance ####

importance_matrix <- xgb.importance(
  feature_names = colnames(x_train),
  model = xgb_model
)

xgb_imp_df <- importance_matrix[, c("Feature", "Gain")]
xgb_imp_df <- xgb_imp_df[order(xgb_imp_df$Gain, decreasing = TRUE), ]

ggplot(head(xgb_imp_df, 10),
       aes(x = reorder(Feature, Gain), y = Gain)) +
  geom_col(fill = "#0a3c66") +
  coord_flip() +
  labs(
    title = "Top 10 vigtigste variable – XGBoost",
    x = NULL,
    y = "Gain (feature importance)",
    caption = "Kilde: TDC NET"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(face = "bold")
  )