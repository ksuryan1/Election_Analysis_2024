library(tidyverse)
library(tidymodels)
library(tidyclust)
library(future)
Results <- read.csv("Election_Results.csv")
Results <- Results |>
  mutate(
    Per_White = White.Alone/Total.Race.Responses,
    Per_Black = Black.or.African.American.Alone/Total.Race.Responses,
    Per_Latino = Hispanic.or.Latino/Total.Race.Responses
  )

model <- lm(
  per_point_diff ~ 
    scale(Total.Population) +
    scale(HS_Grad_Rate) + 
    scale(MHI) +
    scale(Pov_Rate) +
    scale(UE_Rate) +
    scale(Per_White) +
    scale(Per_Black) +
    scale(Per_Latino),
  data = Results)

Results$Pred_Per_Point_diff <- predict(model, Results)

Results_clust <- subset(Results, select = c(1:3, 10:16, 23:25))

rec <- recipe( ~ ., 
               data = Results_clust) |>
  update_role(state_name, 
              county_fips, 
              County_Name, 
              Geography, 
              new_role = "id") |>
  step_normalize(all_numeric_predictors())

clust_specs <- hier_clust(num_clusters = tune())

wf <- workflow() |>
  add_recipe(rec) |>
  add_model(clust_specs) 

set.seed(123)
folds = vfold_cv(Results_clust, v = 5)

cluster_grid <- grid_regular(
  num_clusters(range = c(2, 
                         10)), 
  levels = 9)

plan(multisession)
set.seed(123)
tuned_results <- tune_cluster(
  wf,
  resamples = folds,
  grid = cluster_grid,
  metrics = cluster_metric_set(silhouette_avg)
)
plan(sequential)

#Don't run tuning grid, use the code below
saveRDS(tuned_results, "Cluster_tuning.RDS")

tuned_results <- readRDS("Cluster_tuning.RDS")
show_best(tuned_results, 
          metric = "silhouette_avg")
autoplot(tuned_results)

best_clust <- select_best(tuned_results, metric = "silhouette_avg")


final_wf <- wf |>
  update_model(hier_clust(num_clusters = best_clust$num_clusters)) |>
  fit(data = Results_clust)

Results_fin_clustered <- bind_cols(
  Results_clust,
  predict(final_wf, Results)  # adds .pred_cluster
)


Results_fin_clustered$Pred_Per_Point_diff <- predict(model, Results)


write.csv(Results_fin_clustered,
          "Election_Results_clust.csv", 
          row.names = FALSE)