library(ggplot2)
library(dplyr)
library(rstatix)
library(ggpubr)
library(tidyr)
library(gridExtra) # For arranging plots

# 1. Improved Enrichment Function
enrich_df <- function(df, coords_start_pos, target, playername) {
  out <- df
  # 1. Center the coordinates
  out$X_Centered <- out$X_Position - coords_start_pos[1]
  out$Y_Centered <- -(out$Y_Position - coords_start_pos[2])
  
  out$distance_from_target <- sqrt((out$X_Position - target[1])^2 + 
                                   (out$Y_Position - target[2])^2)
  
  # 2. Add Experiment Structure metadata
  n_blocks <- 4
  trials_per_block <- 50
  
  # Create a Phase identifier for easier plotting/stats later
  phase_seq <- c(rep("Baseline", 10), rep("Perturbation", 30), rep("Washout", 10))
  out$Phase <- rep(phase_seq, times = n_blocks)
  out[which(df$Feedback_type == ""),]$Feedback_type = "normal"
  
  # Your perturbation logic (Stepped increase every 3 trials?)
  out$perturbation <- rep(c(rep(0, 10),
                            cumsum(rep(c(0.2, 0, 0), times = 10)),
                            rep(0, 10)), times = n_blocks)
  
  out$perturbation_bool <- rep(c(rep(FALSE, 10), rep(TRUE, 30), rep(FALSE, 10)), times = n_blocks)
  
  out$player <- playername
  
  # 3. Geometric Calculations
  out$distance <- sqrt(out$X_Centered^2 + out$Y_Centered^2)
  
  # Calculate Angle in Radians and Degrees
  out$radians <- atan2(out$Y_Centered, out$X_Centered)
  out$degrees <- out$radians * (180 / pi)
  
  # Add a Trial Index (Global and per Block) for learning curves
  out$Trial_Global <- 1:nrow(out)
  out$Block <- rep(1:n_blocks, each = trials_per_block)
  out$Trial_in_Block <- rep(1:trials_per_block, times = n_blocks)
  
  return(out)
}

select_main_phases = function(df){
  out = df[which(df$perturbation_bool == T),]
  out = out[which(out$distance_from_target <= 1000),]
  out
}

custom_save <- function(plt, folder = "", name = "", size=1, height = 1, width = 1.5, background = "white"){

  #print(plt)
  ggsave(paste0(folder, name, ".png"), plt,
         height = height*2000*size,
         width = width*2000*size,
         units = "px",
         dpi = 500,
         create.dir = T ,
         bg = "white")
}

# ---------------------------------------------------------
# 2. Data Loading & Binding
# ---------------------------------------------------------

df_Andre <- enrich_df(read.csv("Andre.csv"),
                      coords_start_pos = c(853, 947),
                      target = c(160, 260),
                      playername = "Andre")
#df_Nicas <- enrich_df(read.csv("Niclas.csv"), c(0, 0), "Niclas"))

df_And <- select_main_phases(df_Andre)
#df_Nic <- select_main_phases(df_Niclas)

#df_both_long <- bind_rows(df_Andre, df_Niclas)
df_both_long <- df_Andre

#df_both <- bind_rows(df_And, df_Nic)
df_both <- df_And

# ---------------------------------------------------------
# 3. Advanced Visualization
# ---------------------------------------------------------

# Plot A: Spatial Trajectories (The "Nicer" version of your plot)
# We use coord_fixed() because 1 pixel in X should equal 1 pixel in Y
p1_spatial <- ggplot(df_both, aes(x = X_Centered, y = Y_Centered)) + 
  #geom_path(aes(group = Block, color = Phase), alpha = 0.3) + # Shows the path movement
  geom_point(aes(shape = player, color = Feedback_type), size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray") +
  coord_fixed() + 
  theme_minimal() +
  labs(title = "Spatial Trajectories",
       #subtitle = "Centered at Start Position",
       x = "X Position", 
       y = "Y Position") +
  theme(legend.position = "right")

p1_spatial

# Plot B: Learning Curve (Angle over Time)
# In RL, we look for a change in angle to compensate for perturbation
p2_learning <- ggplot(df_both, aes(x = Trial_in_Block, y = degrees, shape = player, color = Feedback_type)) +
  geom_point(alpha = 0.5) +
  geom_smooth(se = FALSE, span = 0.3) + # Loess smoother to show trend
  theme_bw() +
  labs(title = "Learning Curve: Angular Adaptation",
       subtitle = "Shaded area indicates Perturbation Phase",
       x = "Trial Number (within Block)",
       y = "Movement Angle (Degrees)")

p2_learning

# Plot C: Boxplot of Error/Deviation by Phase
p3_stats <- ggplot(df_both, aes(x = Feedback_type, y = distance_from_target, fill = Feedback_type, shape = player)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.6) +
  geom_jitter(width = 0.2, alpha = 0.3) +
  theme_light() +
  labs(title = "Performance Distribution by Phase", y = "Eucl. dist. from target") +
  theme(legend.position = "none")

# Display plots
p3_stats

# We perform a Wilcoxon test (non-parametric t-test equivalent) pairwise between groups
stat.test <- df_both %>%
  t_test(distance_from_target ~ Feedback_type) %>%
  adjust_pvalue(method = "holm") %>%    # Correct for multiple comparisons
  add_significance("p.adj") %>%         # Add stars (*, **, ns)
  add_xy_position(x = "Feedback_type")  # Automatically calculate bar positions

stat.test

# 2. Create the Plot with Stats
p3_stats_with_significance <- p3_stats + 
  stat_pvalue_manual(
    stat.test, 
    label = "p.adj.signif", 
    tip.length = 0.01,
    hide.ns = FALSE,  # Set to TRUE if you want to hide "ns" (non-significant) results
    inherit.aes = FALSE
  ) +
  # Add a little extra space at the top so the bars don't get cut off
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15)))

# Display
p3_stats_with_significance

custom_save(p1_spatial, name = "spatial_plot")
custom_save(p2_learning, name = "radian_angles")
custom_save(p3_stats_with_significance, name = "boxplot")
