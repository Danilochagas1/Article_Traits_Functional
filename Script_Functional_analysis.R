# =========================================================
# Basidioma consistency predicts strength against climate change in polyporoid fungi
#FUNECO-D-25-00155
#Created by RL Mendes-Alvarenga
# =========================================================

# =========================================================
# 1. PACKAGES
# =========================================================

packages <-c("tidyverse","glmmTMB","DHARMa","emmeans",
             "patchwork","ggeffects","sjPlot","car",
             "data.table", "broom.mixed") 

installed <- packages %in% rownames(installed.packages())
if(any(!installed)){install.packages(packages[!installed])}
lapply(packages, library, character.only = TRUE)

# =========================================================
# 2. IMPORT DATA
# =========================================================

data <- read.table("XXXXXXXXXX",header = TRUE)

# =========================================================
# 3. DATA ORGANIZATION
# =========================================================

str(data)

# Convert categorical variables
categorical_vars <- c("Species","Hyphae", "Spore",
  "Consistency","Life_strategies","Life_cycle",
  "Macroscopic","Pores","Context","Hymenial_cells",
  "Spore_shape","Spore_wall", "Scenario")

data[categorical_vars] <- lapply(
  data[categorical_vars], factor)

# Numeric variables
data$Ratio <- as.numeric(data$Ratio)
data$Volume <- as.numeric(data$Volume)
data$Grids <- as.numeric(data$Grids)

# =========================================================
# 4. AGGREGATE DATA BY SPECIES AND SCENARIO
# =========================================================

data_species <- data %>%
    group_by(Species,Scenario,
    Hyphae,Spore, Consistency,
    Life_strategies, Life_cycle,
    Macroscopic,Pores, Context,
    Hymenial_cells, Spore_shape,
    Spore_wall, Ratio,Volume) %>%
  
  summarise(Grids = mean(Grids),
    .groups = "drop")


# =========================================================
# 5. DEFINE TRAIT GROUPS
# =========================================================

# ---------------------------------------------------------
# Lifestyle traits
# ---------------------------------------------------------
lifestyle_traits <- c("Life_strategies","Life_cycle")

# ---------------------------------------------------------
# Basidiome traits
# ---------------------------------------------------------

basidiome_traits <- c("Macroscopic","Consistency",
  "Pores", "Context", "Hyphae","Hymenial_cells")

# ---------------------------------------------------------
# Spore traits
# ---------------------------------------------------------

spore_traits <- c("Spore","Spore_shape",
  "Ratio", "Volume","Spore_wall")

# =========================================================
# 6. MODELING TRAIT-BY-TRAIT ANALYSIS
# =========================================================
#=========================================================
# 6.1 LIFESTYLE TRAITS
# =========================================================
# =========================================================
# 6.1.1 LIFE STRATEGIES
# =========================================================

model_lifestyles <- glmmTMB(Grids ~ Scenario * Life_strategies,
                            
            family = tweedie(link = "log"),data = data_species)

summary(model_lifestyles)

car::Anova(model_lifestyles,type = 3)

lifestyles_emmeans <- emmeans(model_lifestyles, ~ Life_strategies | Scenario)

summary(lifestyles_emmeans)

pairs(lifestyles_emmeans)

plot_model(model_lifestyles ,
  type = "pred",terms = c("Scenario", "Life_strategies" )) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Life_strategies") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )



# =========================================================
# 6.1.2 LIFE CYCLE
# =========================================================

model_lifecycle <- glmmTMB(Grids ~ Scenario * Life_cycle,
                           
      family = tweedie(link = "log"),data = data_species)

summary(model_lifecycle)

car::Anova(model_lifecycle, type = 3)


lifecycle_emmeans <- emmeans(model_lifecycle,~ Life_cycle | Scenario)

summary(lifecycle_emmeans)

pairs(lifecycle_emmeans)

plot_model(model_lifecycle, type = "pred",terms = c("Scenario", "Life_cycle" )) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Life_cycle") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )


# =========================================================
# 6.2 BASIDIOME TRAITS
# =========================================================
# =========================================================
# 6.2.1 MACROSCOPIC MORPHOLOGY
# =========================================================

model_macro <- glmmTMB( Grids ~ Scenario * Macroscopic,
  family = tweedie(link = "log"),
  data = data_species)

summary(model_macro)

car::Anova(model_macro,type = 3)

macro_emmeans <- emmeans(model_macro, ~ Macroscopic | Scenario)

summary(macro_emmeans)

pairs(macro_emmeans)

plot_model(model_macro,type = "pred",terms = c("Scenario", "Macroscopic")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
    y = "Predicted spatial occupancy",
    color = "Morphology") +
  
  theme(panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    legend.position = "right",
    axis.title = element_text(
    face = "bold",
    size = 13 ),axis.text = element_text(
    color = "black",
    size = 11),
    legend.title = element_text(
    face = "bold" ))



# =========================================================
# 6.2.2 CONSISTENCY
# =========================================================

model_consistency <- glmmTMB(Grids ~ Scenario * Consistency,
  family = tweedie(link = "log"),data = data_species)

summary(model_consistency)

car::Anova(model_consistency,type = 3)

consistency_emmeans <- emmeans(model_consistency, ~ Consistency | Scenario)

summary(consistency_emmeans)

pairs(consistency_emmeans)

plot_model(model_consistency,type = "pred",terms = c("Scenario", "Consistency")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Consistency") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )

# =========================================================
# 6.2.3 PORE DENSITY
# =========================================================

model_pores <- glmmTMB( Grids ~ Scenario * Pores,
  
  family = tweedie(link = "log"),data = data_species)

summary(model_pores)

car::Anova(model_pores,type = 3)

pores_emmeans <- emmeans( model_pores,~ Pores | Scenario)

summary(pores_emmeans)

pairs(pores_emmeans)

plot_model(model_pores,type = "pred",terms = c("Scenario", "Pores")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Pores") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
          face = "bold" ) )

# =========================================================
# 6.2.4 CONTEXT THICKNESS
# =========================================================

model_context <- glmmTMB(Grids ~ Scenario * Context,
  family = tweedie(link = "log"),data = data_species)

summary(model_context)

car::Anova(model_context,type = 3)

context_emmeans <- emmeans( model_context,~ Context | Scenario)

summary(context_emmeans)

pairs(context_emmeans)

plot_model(model_context,type = "pred",terms = c("Scenario", "Context")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Context") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )

# =========================================================
# 6.2.5 HYPHAL SYSTEM
# =========================================================

model_hyphae <- glmmTMB( Grids ~ Scenario * Hyphae,
  
  family = tweedie(link = "log"), data = data_species)

summary(model_hyphae)

car::Anova(model_hyphae,type = 3)

hyphae_emmeans <- emmeans(model_hyphae,~ Hyphae | Scenario)

summary(hyphae_emmeans)

pairs(hyphae_emmeans)

plot_model(model_hyphae ,type = "pred",terms = c("Scenario", "Hyphae")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Hyphae") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
          face = "bold" ) )

# =========================================================
# 6.2.6 STERILE HYMENIAL CELLS
# =========================================================

model_hymenial <- glmmTMB(Grids ~ Scenario * Hymenial_cells,
  
  family = tweedie(link = "log"),data = data_species)

summary(model_hymenial)

car::Anova(model_hymenial,type = 3)

hymenial_emmeans <- emmeans(model_hymenial,~ Hymenial_cells | Scenario)

summary(hymenial_emmeans)

pairs(hymenial_emmeans)

plot_model(model_hymenial ,type = "pred",terms = c("Scenario", "Hymenial_cells" )) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Hymenial_cells") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )

#=========================================================
# 6.3 SPORE  TRAITS
# =========================================================
# =========================================================
# 6.3.1 BASIDIOSPORE SIZE CLASS
# =========================================================

model_sporesize <- glmmTMB(Grids ~ Scenario * Spore,
    family = tweedie(link = "log"),data = data_species)

summary(model_sporesize)

car::Anova(model_sporesize,type = 3)

sporesize_emmeans <- emmeans(model_sporesize, ~ Spore | Scenario)

summary(sporesize_emmeans)

pairs(sporesize_emmeans)

plot_model(model_sporesize, type = "pred",terms = c("Scenario", "Spore")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Spore") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )

# =========================================================
# 6.3.2 SPORE SHAPE
# =========================================================

model_sporeshape <- glmmTMB(Grids ~ Scenario * Spore_shape,
  
  family = tweedie(link = "log"),data = data_species)

summary(model_sporeshape)

car::Anova(model_sporeshape,type = 3)

sporeshape_emmeans <- emmeans(model_sporeshape, ~ Spore_shape | Scenario)

summary(sporeshape_emmeans)

pairs(sporeshape_emmeans)

plot_model(model_sporeshape ,type = "pred",terms = c("Scenario", "Spore_shape")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Spore_shape") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )

# =========================================================
# 6.3.3 SPORE WALL THICKNESS
# =========================================================

model_sporewall <- glmmTMB(Grids ~ Scenario * Spore_wall,
  
  family = tweedie(link = "log"),data = data_species)

summary(model_sporewall)
car::Anova(model_sporewall,type = 3)
sporewall_emmeans <- emmeans(model_sporewall, ~ Spore_wall | Scenario)
summary(sporewall_emmeans)
pairs(sporewall_emmeans)

plot_model(model_sporewall,type = "pred",terms = c("Scenario", "Spore_wall")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Spore_wall") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )

# =========================================================
# 6.3.4 SPORE LENGTH/WIDTH RATIO
# =========================================================

model_ratio <- glmmTMB(Grids ~ Scenario * Ratio,
  
  family = tweedie(link = "log"),data = data_species)

summary(model_ratio)

car::Anova(model_ratio,type = 3)

Ratio_emmeans <- emmeans(model_ratio, ~ Ratio | Scenario)

summary(Ratio_emmeans)



plot_model(model_ratio,type = "pred",terms = c("Scenario", "Ratio")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Ratio") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        lgend.title = element_text(
          face = "bold" ) )
###or#############
#scatter + smooth#
##################

plot_ratio_scatter <- ggplot(data_species,
  aes(Ratio,Grids,color = Scenario)) +
    geom_point(
    size = 3,
    alpha = 0.7) +
  
  geom_smooth(method = "lm",se = TRUE,
    color = "black") +
    theme_bw(base_size = 14) +
  
  scale_color_grey(start = 0.2,
    end = 0.7) +
    labs(
    x = "Spore length/width ratio (Q)",
    y = "Spatial occupancy",
    color = "Scenario") +
  theme(panel.grid = element_blank(),
      axis.line = element_line(
      color = "black"),
      axis.title = element_text(
      face = "bold"),
      legend.title = element_text(
      face = "bold"))

plot_ratio_scatter


# =========================================================
# 6.3.5 SPORE VOLUME
# =========================================================

model_volume <- glmmTMB(Grids ~ Scenario * Volume,
  
  family = tweedie(link = "log"),data = data_species)

summary(model_volume)

car::Anova(model_volume,type = 3)
Volume_emmeans <- emmeans(model_volume, ~ Volume | Scenario)
summary(Volume_emmeans)

plot_model(model_volume,type = "pred",terms = c("Scenario", "Volume")) + 
  theme_bw(base_size = 14) +
  scale_color_grey(
  start = 0.1,
  end = 0.6) +
  scale_fill_grey(
  start = 0.1,
  end = 0.6) +
  
  labs( x = "Climate scenario",
        y = "Predicted spatial occupancy",
        color = "Volume") +
  
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "right",
        axis.title = element_text(
        face = "bold",
        size = 13 ),axis.text = element_text(
        color = "black",
        size = 11),
        legend.title = element_text(
        face = "bold" ) )


###or#############
#scatter + smooth#
##################


plot_volume_scatter <- ggplot(data_species,
    aes(
    Volume,
    Grids,
    color = Scenario)) +
  
  geom_point(size = 3,alpha = 0.7) +
  
  geom_smooth( method = "lm",se = TRUE,
    color = "black") +
  
  theme_bw(base_size = 14) +
  
  scale_color_grey(start = 0.2,end = 0.7) +
    labs(x = expression(
      "Spore volume (" * mu * "m"^3 * ")"),
    y = "Spatial occupancy",
    color = "Scenario") +
  
  theme(panel.grid = element_blank(),
    axis.line = element_line(
      color = "black"),
    axis.title = element_text(
      face = "bold"),
    legend.title = element_text(
      face = "bold"))

plot_volume_scatter

# =========================================================
# 7.  MODEL COMPARISON
# =========================================================


aic_results <- AIC(model_lifestyles, model_lifecycle,model_macro,model_consistency,
                   model_pores, model_context, model_hyphae,model_hymenial,
                   model_sporesize,model_sporeshape, model_sporewall,model_ratio,
                   model_volume)

write.csv( aic_results, "Model_AIC_comparison.csv")


# =========================================================
# 8. MODEL DIAGNOSTICS
# =========================================================

# =========================================================
# 8.1 LIFE STRATEGIES
# =========================================================

simulation_lifestyles <- simulateResiduals(model_lifestyles)

plot(simulation_lifestyles)

testDispersion(simulation_lifestyles)

testZeroInflation(simulation_lifestyles)

# =========================================================
# 8.2 LIFE CYCLE
# =========================================================

simulation_lifecycle <- simulateResiduals(model_lifecycle)

plot(simulation_lifecycle)

testDispersion(simulation_lifecycle)

testZeroInflation(simulation_lifecycle)

# =========================================================
# 8.3 MACROSCOPIC MORPHOLOGY
# =========================================================

simulation_macro <- simulateResiduals(model_macro)

plot(simulation_macro)

testDispersion(simulation_macro)

testZeroInflation(simulation_macro)

# =========================================================
# 8.4 CONSISTENCY
# =========================================================

simulation_consistency <- simulateResiduals(model_consistency)

plot(simulation_consistency)

testDispersion(simulation_consistency)

testZeroInflation(simulation_consistency)

# =========================================================
# 8.5 PORE DENSITY
# =========================================================

simulation_pores <- simulateResiduals(model_pores)

plot(simulation_pores)

testDispersion(simulation_pores)

testZeroInflation(simulation_pores)

# =========================================================
# 8.6 CONTEXT THICKNESS
# =========================================================

simulation_context <- simulateResiduals(model_context)

plot(simulation_context)

testDispersion(simulation_context)

testZeroInflation(simulation_context)

# =========================================================
# 8.7 HYPHAL SYSTEM
# =========================================================

simulation_hyphae <- simulateResiduals(model_hyphae)

plot(simulation_hyphae)

testDispersion(simulation_hyphae)

testZeroInflation(simulation_hyphae)

# =========================================================
# 8.8 HYMENIAL CELLS
# =========================================================

simulation_hymenial <- simulateResiduals(model_hymenial)

plot(simulation_hymenial)

testDispersion(simulation_hymenial)

testZeroInflation(simulation_hymenial)

# =========================================================
# 8.9 SPORE SIZE
# =========================================================

simulation_sporesize <- simulateResiduals(model_sporesize)

plot(simulation_sporesize)

testDispersion(simulation_sporesize)

testZeroInflation(simulation_sporesize)

# =========================================================
# 8.10 SPORE SHAPE
# =========================================================

simulation_sporeshape <- simulateResiduals(model_sporeshape)

plot(simulation_sporeshape)

testDispersion(simulation_sporeshape)

testZeroInflation(simulation_sporeshape)

# =========================================================
# 8.11 SPORE WALL
# =========================================================

simulation_sporewall <- simulateResiduals(model_sporewall)

plot(simulation_sporewall)

testDispersion(simulation_sporewall)

testZeroInflation(simulation_sporewall)

# =========================================================
# 8.12 SPORE RATIO
# =========================================================

simulation_ratio <- simulateResiduals(model_ratio)

plot(simulation_ratio)

testDispersion(simulation_ratio)

testZeroInflation(simulation_ratio)

# =========================================================
# 8.13 SPORE VOLUME
# =========================================================

simulation_volume <- simulateResiduals(model_volume)

plot(simulation_volume)

testDispersion(simulation_volume)

testZeroInflation(simulation_volume)

# =========================================================
# 9. EXTRACT MODEL RESULTS
# =========================================================

library(broom.mixed)

extract_model_results <- function(model, trait){
  
  broom.mixed::tidy(model) %>%
    
    filter(component == "cond") %>%
    
    mutate(Trait = trait)}

# =========================================================
# 9.1 COMBINE ALL MODEL RESULTS
# =========================================================

all_results <- bind_rows(
  
  extract_model_results(
    model_lifestyles,
    "Life_strategies"),
  
  extract_model_results(
    model_lifecycle,
    "Life_cycle"),
  
  extract_model_results(
    model_macro,
    "Macroscopic"),
  
  extract_model_results(
    model_consistency,
    "Consistency"),
  
  extract_model_results(
    model_pores,
    "Pores"),
  
  extract_model_results(
    model_context,
    "Context"),
  
  extract_model_results(
    model_hyphae,
    "Hyphae"),
  
  extract_model_results(
    model_hymenial,
    "Hymenial_cells"),
  
  extract_model_results(
    model_sporesize,
    "Spore"),
  
  extract_model_results(
    model_sporeshape,
    "Spore_shape"),
  
  extract_model_results(
    model_sporewall,
    "Spore_wall"),
  
  extract_model_results(
    model_ratio,
    "Ratio"),
  
  extract_model_results(
    model_volume,
    "Volume"))

all_results

# =========================================================
# 9.2 FALSE DISCOVERY RATE CORRECTION
# =========================================================

all_results$Adjusted_pvalue <- p.adjust(
  
  all_results$p.value,method = "fdr")

all_results

# =========================================================
# 9.3 SAVE COMPLETE RESULTS TABLE
# =========================================================

write.csv(all_results,"Complete_functional_trait_results.csv",
  
  row.names = FALSE)

# =========================================================
# 10. EFFECT SIZE INTERPRETATION
# =========================================================

trait_models <- list(
  model_lifestyles,
  model_lifecycle,
  model_macro,
  model_consistency,
  model_pores,
  model_context,
  model_hyphae,
  model_hymenial,
  model_sporesize,
  model_sporeshape,
  model_sporewall,
  model_ratio,
  model_volume)

effect_sizes <- lapply(
   trait_models,
  function(x){
  exp(fixef(x)$cond)})

# =========================================================
# 11. DELTA OCCUPANCY ANALYSIS
# =========================================================

# =========================================================
# 11.1 FUNCTION TO CALCULATE OCCUPANCY CHANGE
# =========================================================

calculate_occupancy_change <- function(trait){
    data_species %>%
     group_by(Scenario,Trait_level = as.character(
      .data[[trait]] )) %>%
    
    summarise( Mean_occupancy = mean(Grids),
      .groups = "drop" ) %>%
    
    pivot_wider(names_from = Scenario,
      values_from = Mean_occupancy) %>%
    
    mutate(Percent_change_Optimistic =
         ((Optimistic - Actual) /
           Actual) * 100,
       Percent_change_Pessimistic =
         ((Pessimistic - Actual) /
           Actual) * 100,
      Trait = trait) %>%
    
    dplyr::select(Trait,
      Trait_level,
       Actual,
      Optimistic,
      Pessimistic,
       Percent_change_Optimistic,
      Percent_change_Pessimistic)}


# =========================================================
# 11.2 LIFESTYLE TRAITS
# =========================================================

occupancy_lifestyles <- bind_rows(
 calculate_occupancy_change(
    "Life_strategies"),
  calculate_occupancy_change(
    "Life_cycle"))

occupancy_lifestyles

# =========================================================
# 11.3 BASIDIOME TRAITS
# =========================================================

occupancy_basidiome <- bind_rows(
  calculate_occupancy_change(
    "Macroscopic"),
  calculate_occupancy_change(
    "Consistency"),
   calculate_occupancy_change(
    "Pores"),
  calculate_occupancy_change(
    "Context"),
  calculate_occupancy_change(
    "Hyphae"),
   calculate_occupancy_change(
    "Hymenial_cells"))

occupancy_basidiome

# =========================================================
# 11.4 SPORE TRAITS
# =========================================================

occupancy_spores <- bind_rows(
  calculate_occupancy_change(
    "Spore"),
  calculate_occupancy_change(
    "Spore_shape"),
  calculate_occupancy_change(
    "Spore_wall"),
   calculate_occupancy_change(
    "Ratio"),
  calculate_occupancy_change(
    "Volume"))

occupancy_spores

# =========================================================
# 11.5 COMBINE ALL FUNCTIONAL TRAITS
# =========================================================

occupancy_all_traits <- bind_rows(
  occupancy_lifestyles,
  occupancy_basidiome,
  occupancy_spores)

occupancy_all_traits

View(occupancy_basidiome)

# =========================================================
# 11.6 SAVE RESULTS
# =========================================================

write.csv(occupancy_lifestyles,"Occupancy_change_lifestyle_traits.csv",
  row.names = FALSE)

write.csv(occupancy_basidiome,"Occupancy_change_basidiome_traits.csv",
  
  row.names = FALSE)

write.csv(occupancy_spores,  "Occupancy_change_spore_traits.csv",
  row.names = FALSE)

write.csv(occupancy_all_traits, "Occupancy_change_all_traits.csv",
  
  row.names = FALSE)

# =========================================================
# 12.FOREST PLOT
# =========================================================

# =========================================================
# 12.1 DEFINE FUNCTIONAL GROUPS
# =========================================================

all_results <- all_results %>%
  
  mutate(Trait_group = case_when(
      Trait %in% c(
        "Life_strategies",
        "Life_cycle") ~
        "Lifestyle traits",
      
      Trait %in% c(
        "Macroscopic",
        "Consistency",
        "Pores",
        "Context",
        "Hyphae",
        "Hymenial_cells") ~
        "Basidiome traits",
      
      Trait %in% c(
        "Spore",
        "Spore_shape",
        "Spore_wall",
        "Ratio",
        "Volume") ~
         "Spore traits"))



# =========================================================
# 12.2 REMOVE INTERCEPTS AND MISSING VALUES
# =========================================================

forest_data <- all_results %>%
  filter(term != "(Intercept)") %>%
  filter(!is.na(estimate))



# =========================================================
# 12.3 COMMON FOREST PLOT THEME
# =========================================================

forest_theme <- theme_bw(base_size = 13) +
  theme(panel.grid = element_blank(),
        legend.position = "none",
        strip.background = element_rect(
        fill = "grey85"),
        strip.text = element_text(
          face = "bold"),
        axis.title = element_text(
          face = "bold"),
        axis.text = element_text(
          color = "black"))

# =========================================================
# 12.4 LIFESTYLE TRAITS
# =========================================================

forest_lifestyle <- forest_data %>%
  filter(Trait_group == "Lifestyle traits") %>%
  
  ggplot(aes(estimate,reorder(term, estimate),
      color = estimate > 0)) +
  
  geom_vline(xintercept = 0,
    linetype = "dashed",
    color = "black") +
  
  geom_point(size = 3) +
  
  geom_errorbarh(
    aes(xmin = estimate -
        (1.96 * std.error),
      xmax = estimate +
        (1.96 * std.error)),
    height = 0.2) +
  
  facet_wrap(~ Trait,
    scales = "free_y") +
  
  scale_color_manual(
    values = c(
      "TRUE" = "black",
      "FALSE" = "grey60")) +
  
  labs(x = "Coefficient estimate",
    y = "Model term") +
  forest_theme

forest_lifestyle

# =========================================================
# 12.5 BASIDIOME TRAITS
# =========================================================

forest_basidiome <- forest_data %>%
  
  filter(Trait_group == "Basidiome traits") %>%
  
  ggplot(aes(estimate,
    reorder(term, estimate),
    color = estimate > 0)) +
  
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "black") +
  
  geom_point(size = 3) +
  
  geom_errorbarh(
    
    aes(xmin = estimate -
        (1.96 * std.error),
      
      xmax = estimate +
        (1.96 * std.error)),
    
    height = 0.2) +
  
  facet_wrap(~ Trait,
    scales = "free_y") +
  
  scale_color_manual(
    values = c(
      "TRUE" = "black",
      "FALSE" = "grey60")) +
  
  labs(x = "Coefficient estimate",
    y = "Model term") +
  forest_theme

forest_basidiome

# =========================================================
# 12.6 SPORE TRAITS
# =========================================================

forest_spores <- forest_data %>%
  filter(Trait_group == "Spore traits") %>%
  
  ggplot(aes(estimate,
        reorder(term, estimate),
        color = estimate > 0)) +
  
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "black") +
  
  geom_point(
    size = 3) +
  
  geom_errorbarh(
    aes(xmin = estimate -
        (1.96 * std.error),
      xmax = estimate +
        (1.96 * std.error)),
    height = 0.2) +
  
  facet_wrap(~ Trait,scales = "free_y") +
  
  scale_color_manual(
    values = c(
      "TRUE" = "black",
      "FALSE" = "grey60")) +
  
  labs(x = "Coefficient estimate",
    y = "Model term") +
  forest_theme

forest_spores

# =========================================================
# 12.7 SAVE FIGURES
# =========================================================

ggsave("Forest_Lifestyle_traits.png",
       forest_lifestyle, width = 19,
       height = 8, units = "cm",dpi = 600)

ggsave("Forest_Basidiome_traits.png",
       forest_basidiome, width = 28,
       height = 16,units = "cm",dpi = 600)

ggsave("Forest_Spore_traits.png",
       forest_spores,width = 26,
       height = 12,units = "cm",dpi = 600)

# =========================================================
# 13. COMBINED PREDICTED OCCUPANCY FIGURES
# =========================================================

# =========================================================
# COMMON GRAPHICAL THEME
# =========================================================

prediction_theme <- theme_bw(base_size = 12) +
  
  theme(panel.grid = element_blank(),
    axis.line = element_line(
      color = "black"),
    
    legend.position = "right",
    
    axis.title = element_text(
      face = "bold",
      size = 11),
    
    axis.text = element_text(
      color = "black",
      size = 10),
    
    plot.title = element_text(
      face = "bold",
      hjust = 0.5),
    
    legend.title = element_text(
      face = "bold"))

# =========================================================
# 13.1 LIFESTYLE TRAITS
# =========================================================

plot_Life_strategies <- plot_model(
   model_lifestyles,
  type = "pred",
  terms = c(
    "Scenario",
    "Life_strategies")) +
  
  prediction_theme +
  scale_color_grey(
    start = 0.1,
    end = 0.6 ) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6 ) +
  labs(
    title = "Life strategies",
    x = "Climate scenario",
    y = "Predicted occupancy")

plot_Life_cycle <- plot_model(
  model_lifecycle,
  type = "pred",
  terms = c(
    "Scenario",
    "Life_cycle")) +
  
  prediction_theme +
  scale_color_grey(
    start = 0.1,
    end = 0.6 ) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs( title = "Life cycle",
    x = "Climate scenario",
    y = "Predicted occupancy")

combined_lifestyle_traits <- (
  plot_Life_strategies +
    plot_Life_cycle) +
  
  plot_layout(ncol = 2)

combined_lifestyle_traits



# =========================================================
# 13.2 BASIDIOME TRAITS
# =========================================================

plot_Macroscopic <- plot_model(
  model_macro,type = "pred",
  terms = c(
    "Scenario",
    "Macroscopic")) +
  prediction_theme +
   scale_color_grey(
    start = 0.1,
    end = 0.6) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6 ) +
  
  labs(title = "Morphology",
    x = "Climate scenario",
    y = "Predicted occupancy")

plot_Consistency <- plot_model(
  model_consistency,
  type = "pred",
  terms = c(
    "Scenario",
    "Consistency")) +
  
  prediction_theme +
  scale_color_grey(
    start = 0.1,
    end = 0.6) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs(title = "Consistency",
    x = "Climate scenario",
    y = "Predicted occupancy")

plot_Pores <- plot_model(
  model_pores,
  type = "pred",
  terms = c(
    "Scenario",
    "Pores" )) +
  
  prediction_theme +
  scale_color_grey(
    start = 0.1,
    end = 0.6) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs(title = "Pore density",
     x = "Climate scenario",
    y = "Predicted occupancy")

plot_Context <- plot_model(
  model_context,
  type = "pred",
  terms = c(
    "Scenario",
    "Context")) +
  
  prediction_theme +
  
  scale_color_grey(
    start = 0.1,
    end = 0.6) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs(title = "Context thickness",
    x = "Climate scenario",
    y = "Predicted occupancy")

plot_Hyphae <- plot_model(
  model_hyphae,
  type = "pred",
  terms = c(
    "Scenario",
    "Hyphae")) +
   prediction_theme +
  scale_color_grey(
    start = 0.1,
    end = 0.6) +
  scale_fill_grey(
    start = 0.1,
    end = 0.6 ) +
  
  labs(title = "Hyphal system",
    x = "Climate scenario",
    y = "Predicted occupancy")


plot_Hymenial_cells <- plot_model(
  model_hymenial,
  type = "pred",
  terms = c(
    "Scenario",
    "Hymenial_cells")) +
  
  prediction_theme +
  scale_color_grey(
    start = 0.1,
    end = 0.6 ) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6 ) +
  
  labs(title = "Sterile hymenial cells",
    x = "Climate scenario",
    y = "Predicted occupancy")
combined_basidiome_traits <- (
  
  plot_Macroscopic +
    plot_Consistency +
    plot_Pores +
    plot_Context +
    plot_Hyphae +
    plot_Hymenial_cells) +
  plot_layout(ncol = 2)

combined_basidiome_traits

# =========================================================
# 13.3 SPORE TRAITS
# =========================================================

plot_Spore_size <- plot_model(
  model_sporesize,
  type = "pred",
  terms = c(
    "Scenario",
    "Spore" )) +
  
  prediction_theme +
  scale_color_grey(
    start = 0.1,
    end = 0.6 ) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs(title = "Spore size",
    x = "Climate scenario",
    y = "Predicted occupancy" )

plot_Spore_shape <- plot_model(
  model_sporeshape,
  type = "pred",
  terms = c(
    "Scenario",
    "Spore_shape")) +
  
  prediction_theme +
  
  scale_color_grey(
    start = 0.1,
    end = 0.6) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs(title = "Spore shape",
    
    x = "Climate scenario",
    
    y = "Predicted occupancy")

plot_Spore_wall <- plot_model(
  model_sporewall,
  type = "pred",
  terms = c(
    "Scenario",
    "Spore_wall")) +
  
  prediction_theme +
  
  scale_color_grey(
    start = 0.1,
    end = 0.6) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs( title = "Spore wall thickness",
    
    x = "Climate scenario",
    
    y = "Predicted occupancy")

plot_Ratio <- plot_model(
  model_ratio,
  type = "pred",
  terms = c(
    "Scenario",
    "Ratio")) +
  
  prediction_theme +
  
  scale_color_grey(
    start = 0.1,
    end = 0.6) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs(title = "Length/width ratio",
    x = "Climate scenario",
    y = "Predicted occupancy")

plot_Volume <- plot_model(
  model_volume,
  type = "pred",
  terms = c(
    "Scenario",
    "Volume")) +
  
  prediction_theme +
  
  scale_color_grey(
    start = 0.1,
    end = 0.6) +
  
  scale_fill_grey(
    start = 0.1,
    end = 0.6) +
  
  labs(title = "Spore volume",
    x = "Climate scenario",
    y = "Predicted occupancy")

combined_spore_traits <- (
    plot_Spore_size +
    plot_Spore_shape +
    plot_Spore_wall +
    plot_Ratio +
    plot_Volume) +
  
  plot_layout(ncol = 2)

combined_spore_traits

#########################
combined_lifestyle_traits
combined_basidiome_traits
combined_spore_traits
########################

# =========================================================
# 14. SAVE FIGURES
# =========================================================


ggsave( "Figure 5.png",
      combined_lifestyle_traits, width = 12,
      height = 5, dpi = 600)
ggsave( "Fugure 6.png",
        combined_basidiome_traits, width = 12,
        height = 10, dpi = 600)
ggsave( "Figure 7.png",
        combined_spore_traits, width = 12,
        height = 10, dpi = 600)

# =========================================================
# 15. FINAL SYNTHESIS TABLE
# =========================================================

final_synthesis <- all_results %>%
  
  filter(term != "(Intercept)") %>%
  
  mutate(Response_direction = case_when(estimate > 0 ~ "Gain",
      
      estimate < 0 ~ "Loss"),
    
    Statistical_support = case_when(Adjusted_pvalue < 0.05
      ~ "Strong", Adjusted_pvalue < 0.10~ "Moderate",TRUE
      ~ "Weak"))

final_synthesis

# =========================================================
# 15.1 SAVE FINAL SYNTHESIS
# =========================================================

write.csv(final_synthesis,"Final_trait_synthesis.csv",
    row.names = FALSE)
