library(dplyr)
library(corrplot)
library(h2o)
library(Metrics)
df <- read.csv("/home/poshan/Desktop/Summerschool_hackathon/soil-carbon-g-kg-prediction-spacetime/OGHSummerSchool2025_train_dataset.csv")

df_1 <- df |> select(!any_of(c("hackathon_id", "dataset_id")))


# Calculate correlation matrix
# Remove constant variables and handle NAs
cor_matrix <- df_1 %>%
  select(where(is.numeric)) %>%
  select(where(~ var(.x, na.rm = TRUE) > 0)) %>%  # Remove zero variance columns
  cor(use = "complete.obs")

# Replace any remaining NAs with 0
cor_matrix[is.na(cor_matrix)] <- 0

# Clear plot area
if(!is.null(dev.list())) dev.off()

# Calculate appropriate text size based on number of variables
n_vars <- ncol(cor_matrix)
# text_size <- max(0.3, min(0.8, 10/n_vars))  # Dynamic sizing

corrplot(cor_matrix, method = "color", type = "upper", 
         order = "hclust", tl.cex = 0.1, tl.col = "black",
         mar = c(0, 0, 2, 0))


# Get upper triangle only to avoid duplicates
cor_matrix_upper <- cor_matrix
cor_matrix_upper[lower.tri(cor_matrix_upper, diag = TRUE)] <- NA

library(reshape2)

# Convert to dataframe
correlation_df <- cor_matrix_upper %>%
  as.data.frame() %>%
  mutate(variable1 = rownames(.)) %>%
  melt(id.vars = "variable1", 
       variable.name = "variable2", 
       value.name = "correlation") %>%
  filter(!is.na(correlation)) %>%
  arrange(desc(abs(correlation)))

head(correlation_df, 20)



### VIF

only_env_variables <- df_1 |> select(-starts_with("A"))

# Find highly correlated variable pairs (> 0.96)
high_corr_pairs <- correlation_df %>%
  filter(abs(correlation) > 0.8) %>%
  arrange(desc(abs(correlation)))

print(high_corr_pairs)

# Extract unique variable names that are highly correlated
vars_to_remove <- unique(c(high_corr_pairs$variable1, high_corr_pairs$variable2))
print("Variables to remove due to high correlation:")
print(vars_to_remove)

# Remove them from covars
covars <- setdiff(names(only_env_variables), c("hzn_dep", "site_id", "soc", vars_to_remove))
formula_str <- paste("soc ~", paste(covars, collapse = " + "))


model <- lm(formula_str, data = df_1)

# Calculate VIF for all variables
library(car)


# Check which variables are aliased
alias_result <- alias(lm(as.formula(formula_str), data = df_1))

# If there are aliased variables, they'll be shown in alias_result$Complete
if (!is.null(alias_result$Complete)) {
  aliased_vars <- rownames(alias_result$Complete)
  print("Aliased variables to remove:")
  print(aliased_vars)
  
  # Remove aliased variables from covars
  covars <- setdiff(covars, aliased_vars)
  
  # Create new formula
  formula_str <- paste("soc ~", paste(covars, collapse = " + "))
  
  # Fit model again
  model <- lm(as.formula(formula_str), data = df_1)
  
  # Now VIF should work
  vif_values <- vif(model)
  print(vif_values)
} else {
  print("No aliased variables found")
}

# Get variables with VIF < 5
low_vif_vars <- names(vif_values[vif_values < 5])
print(low_vif_vars)


###modelling on the whole datasets including embeddings
# Update covars to only include low VIF variables

df_1 |> 
  select(starts_with("A")) |>
  select(-c("accum.ndvi_glad.landsat.seasconv_m_30m_s_YYYY0701_YYYY0831_eu_epsg.3035_v20240513",
            "accum.ndwi_glad.landsat.seasconv.m.yearly_p50_30m_s_YYYY0101_YYYY1231_eu_epsg.3035_v20240513",
            "accum.ndti_glad.landsat.seasconv.m.yearly_min_30m_s_YYYY0101_YYYY_eu_epsg.3035_v20240513",    
            "accum.ndvi_glad.landsat.seasconv.m.yearly_p50_30m_s_YYYY0101_YYYY1231_eu_epsg.3035_v20240513")) |> 
  names() -> 
  embedding_columns

remaining_predictors <- c("dataset_id")

predictors <- c(low_vif_vars, embedding_columns, "hzn_dep")


# formula_str <- paste("soc ~", paste(predictors, collapse = " + "))
# 
# 

 ###Random Forest

# Convert to H2O frame
h2o_df <- as.h2o(df_1)

# Split data (good practice)
split <- h2o.splitFrame(h2o_df, ratios = 0.85, seed = 123)
train <- split[[1]]
test <- split[[2]]

# Run Random Forest regression
rf_model <- h2o.randomForest(
  y = "soc",
  x = predictors,  # your predictor variables
  training_frame = train,
  validation_frame = test,  # optional
  ntrees = 500,      # More trees
  max_depth = 20,     # Deeper tree
  seed = 123
)

# Get OOB predictions (automatically calculated)
oob_predictions <- h2o.predict(rf_model, train)

# Model performance with OOB
h2o.performance(rf_model, train = TRUE)  # Uses OOB

# Final test set evaluation
test_performance <- h2o.performance(rf_model, test)


##fitting evaluations
predictions <- h2o.predict(rf_model, train)
actual <- as.vector(train$soc)
predicted <- as.vector(predictions$predict)
residuals <- actual - predicted

#residual plot
plot(residuals, 
     main = "Residual Plot")
abline(h = 0, col = "red", lty = 2)



##predict on the test datasets


test_df <- read.csv("/home/poshan/Desktop/Summerschool_hackathon/soil-carbon-g-kg-prediction-spacetime/OGHSummerSchool2025_solution_public.csv")
test.h2o <- as.h2o(test_df)
test_Results <- h2o.predict(rf_model, test.h2o) |> as.vector()


test_df |> select(any_of("hackathon_id")) -> submission
submission$soc <- test_Results


write.csv(submission, '/home/poshan/Desktop/Summerschool_hackathon/submission_poshan_3.csv', row.names = FALSE)



##old rf

# 
# rf_model <- randomForest(as.formula(formula_str), 
#                          data = df_1, importance = TRUE, proximity = TRUE, ntree = 50)
# 
# 
# plot(rf_model$predicted, df_1$soc)
# mae(log(df_1$soc + 0.01), log(rf_model$predicted++ 0.01))
# abline(0, 1, col = "red", lty = 2)
# cor(rf_model$predicted, df_1$soc)


# ##pca approach
# 
# ###library h2o
# no_of_pc <- 10
# ##principle component analysis on the environemntal variables
# library(h2o)
# 
# # Initialize H2O
# h2o.init()
# 
# # Convert dataframe to H2O frame
# h2o_df <- as.h2o(only_env_variables |> select(-c("site_id", "hzn_dep", "soc")))
# 
# 
# df_1 |> select(-any_of(c("pft.shrubs.be_esa.cci.lc_pc_300m_s_YYYY0101_YYYY1231_go_epsg.4326_v20230616", 
#                          "pft.shrubs.nd_esa.cci.lc_pc_300m_s_YYYY0101_YYYY1231_go_epsg.4326_v20230616", 
#                            "pft.trees.be_esa.cci.lc_pc_300m_s_YYYY0101_YYYY1231_go_epsg.4326_v20230616", 
#                          "pft.snowice_esa.cci.lc_pc_300m_s_YYYY0101_YYYY1231_go_epsg.4326_v20230616", 
#                          "pft.trees.nd_esa.cci.lc_pc_300m_s_YYYY0101_YYYY1231_go_epsg.4326_v20230616"))) -> df_1
# 
# h2o_df <- as.h2o(df_1)
# pca_model <- h2o.prcomp(h2o_df, k = 10, transform = "STANDARDIZE")
# # Get the PCA scores as H2O frame
# pca_scores <- h2o.predict(pca_model, h2o_df)
# 
# # Get cumulative variance explained
# variance_explained <- pca_model@model$importance[2,]  # Proportion of Variance
# cumulative_variance <- cumsum(variance_explained)
# 
# # Find number of components that explain 80% of variance
# num_components <- which(cumulative_variance >= 0.80)[1]
# print(paste("Use", num_components, "components for 80% variance"))
# 
# 
# # Convert to regular R dataframe
# pca_df <- as.data.frame(pca_scores)
# 
# 
# ## combine with the embedding data
# embedding_columns
# only_embeddings <- df_1 |> select(any_of(embedding_columns))
# 
# df_combine <- cbind(only_embeddings, pca_df)
# df_combine<- cbind(df_combine, df_1 |> select(any_of(c("soc", "site_id", "hzn_dep"))))
# 
# 
# ##run random forest
# covars = setdiff(names(df_combine), "soc")
# formula_str <- paste("soc ~", paste(covars, collapse = " + "))
# 
# rf_model_pca <- randomForest(as.formula(formula_str), 
#                          data = df_combine, importance = TRUE, proximity = TRUE, ntree =500)
# 
# 
# plot(rf_model_pca$predicted, df_combine$soc)
# mae(log(df_combine$soc + 0.01), log(rf_model_pca$predicted++ 0.01))
# abline(0, 1, col = "red", lty = 2)
# cor(rf_model_pca$predicted, df_combine$soc)
# 
# ##predict on the test datasets
# test <- read.csv("/home/poshan/Desktop/Summerschool_hackathon/soil-carbon-g-kg-prediction-spacetime/OGHSummerSchool2025_solution_public.csv")
# ##run pca on the test data as well
# test_env_variables <- test |> select(-starts_with("A"))
# 
# test_h2o_df <- as.h2o(test_env_variables |> select(-c("site_id", "hzn_dep")))
# 
# # Compute PCA
# test_pca_model <- h2o.prcomp(h2o_df, k = no_of_pc, transform = "STANDARDIZE")
# 
# # Get the PCA scores as H2O frame
# pca_scores <- h2o.predict(test_pca_model, test_h2o_df)
# 
# # Convert to regular R dataframe
# pca_df <- as.data.frame(pca_scores)
# 
# ### combine pca and only_embeddings
# test_only_embeddings <- test |> select(any_of(embedding_columns))
# 
# 
# 
# test_df_combine <- cbind(test_only_embeddings, pca_df)
# test_df_combine<- cbind(test_df_combine, test |> select(any_of(c("site_id", "hzn_dep"))))
# 
# test_Results <- predict(rf_model_pca, test_df_combine)
# 
# 
# library(dplyr)
# test |> select(any_of("hackathon_id")) -> submission
# submission$soc <- test_Results
# 
# 
# write.csv(submission, '/home/poshan/Desktop/Summerschool_hackathon/submission_poshan_1.csv',
#           row.names = FALSE)

