
# main.R
source("cleaning.R")
data <- merged_clean
df <- merged_clean
library(ggpubr)
# -----------------------------
# 2. Descriptive statistics
# -----------------------------

# DIAGNOSIS repartition
dg <- data %>% count(DIAGNOSIS)

# Compute percentages
dg <- dg %>%
  mutate(pct = round(n / sum(n) * 100, 1),
         label = paste0(pct, "%"))

str(data)

# Define custom colors (soft for first two, strong for Eclampsia)
my_colors <- c("#B0C4DE",        # light steel blue
               "#87CEFA",  # light sky blue
               "#104E8B")     # dark strong blue


library(ggpie)
# Pie chart
ggpie(dg, "n", label = "label", fill = "DIAGNOSIS", color = "white",
      lab.pos = "in", lab.font = c(5, "black", 12)) +
  scale_fill_manual(values = my_colors) +
  theme(legend.position = "right")


#################################
my_colors2 <- c("#E6E6FA",  # lavender (light, gentle)
               "#9370DB",  # medium purple
               "#4B0082")  # indigo (deep, strong)
write.csv(data,"data.csv")
data %>%
  group_by(AGE_GROUP, DIAGNOSIS) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(AGE_GROUP) %>%
  mutate(pct = count / sum(count) * 100,
         label = paste0(round(pct, 1), "%")) %>%
  ggplot(aes(x = AGE_GROUP, y = pct, fill = DIAGNOSIS)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  
  # Add percentage labels
  geom_text(aes(label = label),
            position = position_dodge(width = 0.9),
            vjust = -0.3,
            fontface = "bold",
            color = "black", size = 3) +
  
  labs(
       y = "Count", x = "Age Group") +
  # White background
  
  theme(
    panel.background = element_blank()
    
  )+
  scale_fill_manual(values = my_colors)


##########################
library(patchwork)
cont_vars <- data[, c(2,5,10,11,12,13,14)]

make_density <- function(var) {
  ggplot(df, aes_string(x = var, fill = "DIAGNOSIS")) +
    geom_density(alpha = 0.4) +
    labs() 
}

# Generate all plots
plot_list <- lapply(cont_vars, make_density)

# Combine them into one grid (patchwork syntax)
final_plot <- wrap_plots(plotlist = plot_list, ncol = 2)

# Show the grid
print(final_plot)


library(tidyverse)
library(gtsummary)
library(gridExtra)
library(scales)



str(data1)



datades <- as.data.frame(data)
datades$MPREGNANCY <- as.character(datades$MPREGNANCY)
datades$RHESUS
datades$LOXEN
# Table 1: datades# Table 1: Baseline characteristics stratified by outcome
table1 <- datades %>%
  select(
    PULSE, AGE_GROUP, MPREGNANCY, PARITY, TEMPERATURE, 
    RHESUS, SYSTOLIC, DIASTOLIC, PLATELET,
    LOXEN, CESAREAN, GA, DIAGNOSIS, MCOMPLICATIONS
  ) %>%
  tbl_summary(
    by = MCOMPLICATIONS,
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      PULSE ~ "Pulse Rate (bpm)",
      AGE_GROUP ~ "Age Group",
      MPREGNANCY ~ "Multiple Pregnancy",
      PARITY ~ "Parity",
      TEMPERATURE ~ "Temperature (°C)",
      RHESUS ~ "Rhesus",
      SYSTOLIC ~ "Systolic BP (mmHg)",
      DIASTOLIC ~ "Diastolic BP (mmHg)",
      PLATELET ~ "Platelet Count (×10³/μL)",
      LOXEN ~ "LOXEN Treatment",
      DIAGNOSIS ~ "DIAGNOSIS",
      GA ~ "Gestational Age (days)",
      CESAREAN ~ "Cesarean"
    )
  ) %>%
  add_p(test = all_continuous() ~ "t.test") %>%
  add_overall() %>%
  bold_labels() %>%
  modify_caption("**Table 1. Baseline Characteristics by Maternal Complications Status**") %>%
  add_significance_stars()
print(table1)



# Prepare data
plot_data <- datades %>%
  mutate(
    Outcome = ifelse(MCOMPLICATIONS == "YES", "Complications", "No Complications")
  )

# A) Pulse distribution
p1 <- ggplot(plot_data, aes(x = PULSE, fill = Outcome)) +
  geom_histogram(bins = 20, alpha = 0.7, position = "identity") +
  scale_fill_manual(values = c("#2E86AB", "#A23B72")) +
  labs(x = "Pulse Rate (bpm)", y = "Count", title = "Pulse distribution") +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    plot.title = element_text(face = "bold", size = 11)
  )

# B) Blood pressure
p2 <- ggplot(plot_data, aes(x = SYSTOLIC, y = DIASTOLIC, color = Outcome)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  scale_color_manual(values = c("#2E86AB", "#A23B72")) +
  labs(
    x = "Systolic BP (mmHg)", 
    y = "Diastolic BP (mmHg)",
    title = "Blood Pressure Profile"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    plot.title = element_text(face = "bold", size = 11)
  )

# C) Temperature count
p3 <- ggplot(plot_data, aes(x = Outcome, y = TEMPERATURE, fill = Outcome)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  scale_fill_manual(values = c("#2E86AB", "#A23B72")) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
  labs(
    x = NULL, 
    y = "Temperature (°C)",
    title = "Temperature distribution"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 11)
  )

# D) Gestational age
p4 <- ggplot(plot_data, aes(x = GA, fill = Outcome)) +
  geom_density(alpha = 0.6) +
  scale_fill_manual(values = c("#2E86AB", "#A23B72")) +
  labs(
    x = "Gestational Age (days)", 
    y = "Density",
    title = "Gestational Age Distribution"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    plot.title = element_text(face = "bold", size = 11)
  )

# Combine plots
fig1 <- grid.arrange(p1, p2, p3, p4, ncol = 2,
                     top = "Figure 1. Distribution of Key Clinical Variables")







# A) Class distribution (pour justifier l'augmentation)
class_dist <- datades %>%
  count(MCOMPLICATIONS) %>%
  mutate(
    Percentage = n / sum(n) * 100,
    Label = sprintf("%s\n(n=%d, %.1f%%)", 
                    ifelse(MCOMPLICATIONS == "YES", "Complications", "No Complications"),
                    n, Percentage)
  )

p_imbalance <- ggplot(class_dist, aes(x = "", y = n, fill = MCOMPLICATIONS)) +
  geom_col(width = 1, alpha = 0.8) +
  geom_text(aes(label = Label), 
            position = position_stack(vjust = 0.5),
            size = 4, fontface = "bold", color = "white") +
  coord_polar("y") +
  scale_fill_manual(
    values = c("NO" = "#2E86AB", "YES" = "#A23B72"),
    labels = c("No complications", "Complications")
  ) +
  labs(title = "a) Outcome class distribution") +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 12),
    legend.position = "bottom",
    legend.title = element_blank()
  )

# B) Types of complications
complications_data <- data %>%
  filter(MCOMPLICATIONS == "YES") %>%
  select(ECLAMPSIA, BLOOD_TRANSFUSION, HEPATIC_DYSFUNCTION, 
         PLACENTA_ABRUPTION, ANTEPARTUM_HEMORRHAGE, 
         POSTPARTUM_HEMORRHAGE, MICUA, TONIC_CLONIC) %>%
  summarise(across(everything(), ~sum(. == "1"))) %>%
  pivot_longer(everything(), names_to = "Complication", values_to = "Count") %>%
  mutate(
    Complication = str_replace_all(Complication, "_", " "),
    Complication = str_to_title(Complication),
    Percentage = Count / sum(data$MCOMPLICATIONS == "YES") * 100
  ) %>%
  arrange(desc(Count))

p_complications <- ggplot(complications_data, 
                          aes(x = reorder(Complication, Count), y = Count)) +
  geom_col(fill = "#A23B72", alpha = 0.8, width = 0.7) +
  geom_text(aes(label = sprintf("%d (%.1f%%)", Count, Percentage)),
            hjust = -0.1, size = 3.5, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    x = NULL,
    y = "Number of Cases",
    title = "b) Types of maternal complications"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.text.y = element_text(size = 10),
    panel.grid.major.y = element_blank()
  )

# Combine
fig2 <- grid.arrange(p_imbalance, p_complications, ncol = 2,
                     widths = c(1, 1.6),
                     top = "Figure 2. Outcome Distribution and Complication Types")




# Prepare categorical data
cat_data <- datades %>%
  select(MCOMPLICATIONS, REFERRED, RHESUS, LOXEN, 
         PARITY, AGE_GROUP, DIAGNOSIS) %>%
  pivot_longer(-MCOMPLICATIONS, names_to = "Variable", values_to = "Value") %>%
  count(Variable, Value, MCOMPLICATIONS) %>%
  group_by(Variable, Value) %>%
  mutate(
    Total = sum(n),
    Percentage = n / Total * 100
  ) %>%
  ungroup() %>%
  filter(MCOMPLICATIONS == "YES") %>%
  mutate(
    Variable = case_when(
      Variable == "REFERRED" ~ "Referred Patient",
      Variable == "RHESUS" ~ "Rhesus factor",
      Variable == "LOXEN" ~ "Loxen Treatment",
      Variable == "PARITY" ~ "Parity",
      Variable == "AGE_GROUP" ~ "Age Group",
      Variable == "DIAGNOSIS" ~ "Diagnosis",
      TRUE ~ Variable
    )
  )

p_categorical <- ggplot(cat_data, aes(x = Value, y = Percentage, fill = Variable)) +
  geom_col(alpha = 0.8, width = 0.7) +
  geom_text(aes(label = sprintf("%.1f%%", Percentage)),
            vjust = -0.5, size = 3) +
  facet_wrap(~Variable, scales = "free", ncol = 3) +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.1))) +
  labs(
    x = NULL,
    y = "Complication Rate (%)",
    title = "Figure 3. Complication Rates by Categorical Variables"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    strip.text = element_text(face = "bold", size = 10),
    panel.spacing = unit(1, "lines")
  )

print(p_categorical)



table2 <- datades %>%
  select(DIAGNOSIS, AGE, SYSTOLIC, DIASTOLIC, TEMPERATURE, 
         GA, PULSE) %>%
  tbl_summary(
    by = DIAGNOSIS,
    statistic = list(
      all_continuous() ~ "{median} ({p25}, {p75})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      AGE ~ "Age (years)",
      SYSTOLIC ~ "Systolic BP (mmHg)",
      DIASTOLIC ~ "Diastolic BP (mmHg)",
      TEMPERATURE ~ "Temperature (°C)",
      GA ~ "Gestational Age (days)",
      PULSE ~ "Pulse Rate (bpm)"
    )
  ) %>%
  add_p() %>%
  bold_labels() %>%
  add_significance_stars()%>%
  modify_caption("**Table 2. Clinical Characteristics by Diagnosis**")

print(table2)
###################################


library(kableExtra)
library(tidyverse)
library(gtsummary)
library(gridExtra)
library(scales)
datades <- read.csv("D:/DiskD/Master_program/Thesis2025/codes/datades.csv")

# A) Class distribution (pour justifier l'augmentation)
class_dist <- datades %>%
  count(MCOMPLICATIONS) %>%
  mutate(
    Percentage = n / sum(n) * 100,
    Label = sprintf("n=%d\n(%.1f%%)", n, Percentage)
  )

p_imbalance <- ggplot(class_dist, aes(x = "", y = n, fill = MCOMPLICATIONS)) +
  geom_col(width = 1, alpha = 0.8) +
  geom_text(aes(label = Label), 
            position = position_stack(vjust = 0.5),
            size = 4, fontface = "bold", color = "white") +
  coord_polar("y") +
  scale_fill_manual(
    values = c("NO" = "#2E86AB", "YES" = "#A23B72"),
    labels = c("No complications", "Complications")
  ) +
  labs(title = "a) Outcome class distribution") +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 10),
    legend.position = "bottom",
    legend.title = element_blank()
  )

# B) Types of complications
complications_data <- datades %>%
  filter(MCOMPLICATIONS == "YES") %>%
  select(ECLAMPSIA, BLOOD_TRANSFUSION, HEPATIC_DYSFUNCTION, 
         PLACENTA_ABRUPTION, ANTEPARTUM_HEMORRHAGE, 
         POSTPARTUM_HEMORRHAGE, MICUA, TONIC_CLONIC) %>%
  summarise(across(everything(), ~sum(. == "1"))) %>%
  pivot_longer(everything(), names_to = "Complication", values_to = "Count") %>%
  mutate(
    Complication = str_replace_all(Complication, "_", " "),
    Complication = str_to_title(Complication),
    Percentage = Count / sum(datades$MCOMPLICATIONS == "YES") * 100
  ) %>%
  arrange(desc(Count))
complications_data[1,1] <- "MICUA"

p_complications <- ggplot(complications_data, 
                          aes(x = reorder(Complication, Count), y = Count)) +
  geom_col(fill = "#A23B72", alpha = 0.8, width = 0.7) +
  geom_text(aes(label = sprintf("%d (%.1f%%)", Count, Percentage)),
            hjust = -0.1, size = 3) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    x = NULL,
    y = "Number of Cases",
    title = "b) Types of maternal complications"
  ) +
  theme_minimal(base_size = 9) +
  theme(
    plot.title = element_text( size = 10),
    axis.text.y = element_text(size = 11),
    panel.grid.major.y = element_blank()
  )

# Combine
fig2 <- grid.arrange(p_imbalance, p_complications, ncol = 2,
                     widths = c(1, 2))
############################

library(readxl)
results_clean <- read_excel("D:/DiskD/Master_program/Thesis2025/codes/performance-summary.xlsx")
# ============================================================================
# FIGURE: STATISTICAL MODELS PERFORMANCE ACROSS DATASETS
# ============================================================================

library(tidyverse)
library(ggplot2)
library(patchwork)
results_clean <- results_clean %>%
  mutate(
    F1_Score = as.numeric(F1_Score),
    AUC = as.numeric(AUC),
    Accuracy = as.numeric(Accuracy)
  )
# Filter statistical models only
stat_models <- results_clean %>%
  filter(Model_Type == "Statistical")

# Prepare data for plotting
stat_long <- stat_models %>%
  dplyr::select(Model_Clean, Dataset, AUC, Accuracy, F1_Score) %>%
  pivot_longer(cols = c(AUC, Accuracy, F1_Score),
               names_to = "Metric",
               values_to = "Value") %>%
  filter(!is.na(Value))

# Create faceted plot
fig_stat_performance <- ggplot(stat_long, 
                               aes(x = Model_Clean, y = Value, fill = Model_Clean)) +
  
  # Bar plots
  geom_col(alpha = 0.8, width = 0.7) +
  
  # Add value labels
  geom_text(aes(label = sprintf("%.3f", Value)), 
            vjust = -0.3, size = 3, fontface = "bold") +
  
  # Facet by metric and dataset
  facet_grid(Metric ~ Dataset, scales = "free_y") +
  
  # Colors
  scale_fill_manual(values = c(
    "Logistic Reg" = "#0077B6",
    "Ridge" = "#90E0EF",
    "LogitBoost" = "#6C757D",
    "Bayesian LR" = "#64B5A2"
  )) +
  
  
  # Clinical thresholds
  geom_hline(data = data.frame(Metric = "AUC", threshold = 0.70),
             aes(yintercept = threshold), 
             linetype = "dashed", color = "#F77F00", size = 0.8) +
  
  geom_hline(data = data.frame(Metric = "Accuracy", threshold = 0.70),
             aes(yintercept = threshold), 
             linetype = "dashed", color = "#F77F00", size = 0.8) +
  
  # Labels
  labs(
    x = NULL,
    y = "Score",
    caption = "Dashed line indicates clinical benchmark (0.70)"
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray50"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    axis.text.y = element_text(size = 9),
    strip.text = element_text(face = "bold", size = 10),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  )

print(fig_stat_performance)




library(tidyverse)
library(ggplot2)
library(patchwork)

results_clean <- results_clean %>%
  mutate(
    F1_Score = as.numeric(F1_Score),
    AUC = as.numeric(AUC),
    Accuracy = as.numeric(Accuracy)
  )
# Filter ML models only
ml_models <- results_clean %>%
  filter(Model_Type == "Machine Learning")

# Prepare data
ml_long <- ml_models %>%
  dplyr::select(Model_Clean, Dataset, AUC, Accuracy, F1_Score) %>%
  pivot_longer(cols = c(AUC, Accuracy, F1_Score),
               names_to = "Metric",
               values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  mutate(Metric = factor(Metric, levels = c("AUC", "Accuracy", "F1_Score"),
                         labels = c("AUC", "Accuracy", "F1-Score")))
library(ggrepel)
# Create plot with data labels
fig_ml_performance <- ggplot(ml_long, aes(x = Dataset, y = Value, color = Model_Clean, group = Model_Clean)) +
  # Lines connecting points
  geom_line(size = 1, alpha = 0.7) +
  # Points
  geom_point(size = 2, alpha = 0.8) +
  # Add data labels
  
  geom_text_repel(
    aes(label = sprintf("%.2f", Value)),
    size = 3.5,  # Increased from 2.5
    color = "black",
    fontface = "bold",
    show.legend = FALSE,
    max.overlaps = 20,
    box.padding = 0.5,
    point.padding = 0.3
  )  +
  # Facet by metric
  facet_wrap(~Metric, ncol = 1, scales = "free_y") +
  # Colors for each ML model
  scale_color_manual(
    values = c(
      "gbm" = "#2E7D32",      # Darker green
      "rf" = "#F57C00",       # Orange (more visible than yellow)
      "xgb" = "#333333",      # Teal
      "svm_rad" = "#4A708B",  # Darker blue
      "svm_poly" = "#283593", # Indigo
      "nnet" = "#6A1B9A"      # Purple (more visible than light gray)
    ),
    name = "Model"
  ) +
  # Reference line
  geom_hline(
    data = data.frame(Metric = c("AUC", "Accuracy"), y = 0.70),
    aes(yintercept = y),
    linetype = "dashed",
    color = "red",
    size = 0.8
  ) +
  labs(
    x = "Dataset",
    y = "Score"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray50"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    strip.text = element_text(face = "bold", size = 11),
    legend.position = "bottom", 
    legend.title = element_text(face = "bold", size = 14),
    legend.text = element_text(size = 13),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  ) +
  guides(color = guide_legend(nrow = 2))

print(fig_ml_performance)

c("#0000EE", "#FF4500", "#4A708B", "#333333", "#008B45")

# Save with higher resolution for presentations
ggsave("ml-fig.png", fig_ml_performance, 
       width = 12, height = 10, dpi = 300, bg = "white")





library(tidyverse)
library(fmsb)
library(scales)

# Calculate mean performance for each model type
comparison_radar <- results_clean %>%
  group_by(Model_Type) %>%
  summarise(
    AUC = mean(AUC, na.rm = TRUE),
    Accuracy = mean(Accuracy, na.rm = TRUE),
    NPV = mean(NPV, na.rm = TRUE),
    Sensitivity = mean(Sensitivity, na.rm = TRUE),
    F1_Score = mean(F1_Score, na.rm = TRUE),
    .groups = "drop"
  )

# Prepare data for radar chart (fmsb format)
radar_data <- comparison_radar %>%
  dplyr::select(-Model_Type) %>%
  as.data.frame()

rownames(radar_data) <- comparison_radar$Model_Type

# Add max and min rows (required by fmsb)
radar_data <- rbind(
  rep(0.80, 5),  # Maximum
  rep(0.30, 5),  # Minimum
  radar_data
)

# Create beautiful radar chart
par(mar = c(1, 1, 3, 1), bg = "white")

radarchart(
  radar_data,
  axistype = 1,
  
  # Polygon colors
  pcol = c("#0077B6", "#9D4EDD"),  # Statistical (blue), ML (purple)
  pfcol = c(alpha("#0077B6", 0.3), alpha("#9D4EDD", 0.3)),
  plwd = 3,
  plty = 1,
  
  # Grid
  cglcol = "grey70",
  cglty = 1,
  cglwd = 1.5,
  
  # Axis labels
  axislabcol = "grey20",
  caxislabels = c("0.30", "0.43", "0.55", "0.68", "0.80"),
  calcex = 1,
  
  # Variable labels
  vlcex = 1.2,
  vlabels = c("AUC", "Accuracy", "NPV", "Sensitivity", "F1-Score")
)

# Add legend
legend(
  x = "topright",
  legend = c(
    sprintf("Statistical Models (n=20) ", 
            comparison_radar$AUC[comparison_radar$Model_Type == "Statistical"]),
    sprintf("ML Models (n=30) ", 
            comparison_radar$AUC[comparison_radar$Model_Type == "Machine Learning"])
  ),
  col = c("#0077B6", "#9D4EDD"),
  lty = 1,
  lwd = 3,
  cex = 0.9,
  bty = "n",
  text.col = "grey20"
)

# Add central annotation
text(0, 0, 
     paste0("p = ", sprintf("%.3f", 
                            wilcox.test(
                              results_clean %>% filter(Model_Type == "Machine Learning") %>% pull(AUC),
                              results_clean %>% filter(Model_Type == "Statistical") %>% pull(AUC)
                            )$p.value)),
     cex = 1.1, font = 2, col = "grey30")

results_clean <- read_excel("D:/DiskD/Master_program/Thesis2025/codes/performance-summary.xlsx")
# Prepare data
results_clean <- results_clean %>%
  mutate(
    F1_Score = as.numeric(F1_Score),
    AUC = as.numeric(AUC),
    Accuracy = as.numeric(Accuracy)
  )
plot_data <- results_clean %>%
  mutate(
    Augmentation = case_when(
      grepl("Initial", Dataset) ~ "Original",
      grepl("KDE", Dataset) ~ "KDE",
      grepl("Copula", Dataset) ~ "Copula"
    ),
    Level = case_when(
      grepl("100", Dataset) ~ "100%",
      grepl("200", Dataset) ~ "200%",
      TRUE ~ "0%"
    )
  )

# Create plot
as <- ggplot(plot_data, aes(x = Level, y = Sensitivity, fill = Augmentation)) +
  geom_boxplot(position = position_dodge(0.8), width = 0.7, alpha = 0.8) +
  
  # Horizontal faceting for wide layout
  facet_wrap(~ Model_Type, ncol = 4, nrow = 1) +  # All models in one row
  
  labs(
    x = "Augmentation Level",
    y = "Sensitivity",
    fill = "Augmentation Method"
  ) +
  
  scale_fill_manual(
    values = c(
      "Original" = "#999999", 
      "KDE" = "#E69F00", 
      "Copula" = "#56B4E9"
    ),
    labels = c(
      "Original" = "Original Data",
      "KDE" = "KDE Augmentation",
      "Copula" = "Copula Augmentation"
    )
  ) +
  
  theme_bw(base_size = 14) +
  theme(
    # Strip text (facet labels) - larger and bold
    strip.text = element_text(face = "bold", size = 13),
    strip.background = element_rect(fill = "gray90", color = "gray50"),
    
    # Axis text
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14, face = "bold"),
    
    # Legend
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 13),
    legend.text = element_text(size = 12),
    legend.key.size = unit(1, "cm"),
    legend.box.spacing = unit(0.2, "cm"),
    
    # Title
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    
    # Panel
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Margins
    plot.margin = margin(10, 15, 10, 15)
  ) +
  
  # Legend in single row
  guides(fill = guide_legend(nrow = 1))

# Save with wide aspect ratio
ggsave("aug-fig.png", as, 
       width = 16, height = 6, dpi = 300, bg = "white")





library(tidyverse)
library(ggplot2)
library(patchwork)
library(caret)
library(gbm)
library(gridExtra)
best_ml_model <- readRDS("D:/DiskD/Master_program/Thesis2025/codes/best_ml_model.rds")


# Extract importance
ml_importance <- varImp(best_ml_model, scale = TRUE)$importance %>%
  rownames_to_column("Variable") %>%
  rename(Importance = Overall) %>%
  arrange(desc(Importance)) %>%
  head(10)  # Top 15

# Clean variable names
ml_importance <- ml_importance %>%
  mutate(
    Variable_Clean = str_replace_all(Variable, "_", " "),
    Variable_Clean = str_to_title(Variable_Clean)
  )

# Create plot
fig_ml_importance <- ggplot(ml_importance, 
                            aes(x = reorder(Variable_Clean, Importance), 
                                y = Importance)) +
  
  geom_col(fill = "#104E8B", alpha = 0.8, width = 0.6) +
  
  geom_text(aes(label = round(Importance, 1)), 
            hjust = -0.2, size = 3.5, fontface = "bold") +
  
  coord_flip() +
  
  labs(
    
    x = NULL,
    y = "Importance Score (Scaled to 100)"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray50"),
    axis.text.y = element_text(size = 11),
    axis.title.x = element_text(face = "bold", size = 11),
    # panel.grid.major.y = element_blank(),
    # panel.grid.minor = element_blank(),
    # panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    # plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  ) +
  
  # Use ylim instead of xlim (because of coord_flip)
  ylim(0, max(ml_importance$Importance) * 1.15)

best_stat_model <- readRDS("D:/DiskD/Master_program/Thesis2025/codes/best_stat_model.rds")

# Extract significant variables from Bayesian LR
library(arm)

# Get model summary
bayesian_summary <- summary(best_stat_model$finalModel)

# Extract coefficients with p-values
stat_coefs <- as.data.frame(bayesian_summary$coefficients) %>%
  rownames_to_column("Variable") %>%
  rename(
    Coefficient = Estimate,
    SE = `Std. Error`,
    z_value = `z value`,
    p_value = `Pr(>|z|)`
  ) %>%
  filter(Variable != "(Intercept)") %>%
  # FILTER SIGNIFICANT VARIABLES (p < 0.05)
  filter(p_value < 0.05) %>%
  arrange(desc(abs(Coefficient)))

# If you have MORE than 15 significant variables, take top 15
if (nrow(stat_coefs) > 15) {
  stat_coefs <- stat_coefs %>% head(15)
}

# Calculate Odds Ratios
stat_coefs <- stat_coefs %>%
  mutate(
    OR = exp(Coefficient),
    CI_lower = exp(Coefficient - 1.96 * SE),
    CI_upper = exp(Coefficient + 1.96 * SE),
    Direction = ifelse(Coefficient > 0, "Risk Factor", "Protective"),
    Variable_Clean = str_replace_all(Variable, "_", " "),
    Variable_Clean = str_to_title(Variable_Clean)
  )


# Determine axis limits
coef_range <- range(stat_coefs$Coefficient)
x_min <- min(coef_range[1] * 1.3, coef_range[1] - 0.5)
x_max <- max(coef_range[2] * 1.4, coef_range[2] + 0.5)

# Create plot
fig_stat_coef <- ggplot(stat_coefs, 
                        aes(x = reorder(Variable_Clean, abs(Coefficient)), 
                            y = Coefficient,
                            fill = Direction)) +
  
  # Bars
  geom_col(alpha = 0.8, width = 0.7) +
  
  # Zero line
  geom_hline(yintercept = 0, linetype = "solid", color = "black", linewidth = 1) +
  
  # OR labels with confidence intervals
  geom_text(aes(label = sprintf("OR: %.2f\n(%.2f-%.2f)", OR, CI_lower, CI_upper),
                y = Coefficient + ifelse(Coefficient > 0, 
                                         max(abs(Coefficient)) * 0.20,
                                         -max(abs(Coefficient)) * 0.20)),
            size = 2.8, fontface = "bold", color = "gray20", lineheight = 0.9) +
  
  # Colors
  scale_fill_manual(
    values = c("Risk Factor" = "#C1121B", "Protective" = "#458B74"),
    name = "Effect"
  ) +
  
  # Expand y-axis
  scale_y_continuous(
    limits = c(x_min, x_max),
    expand = expansion(mult = c(0.05, 0.05))
  ) +
  
  coord_flip() +
  
  labs(
    x = NULL,
    y = "Coefficient (Log Odds Ratio)",
    caption = "Only variables with p < 0.05 shown. Error bars represent 95% CI."
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    axis.text.y = element_text(size = 11),
    axis.title.x = element_text(face = "bold", size = 9),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0)
  )
pp <- grid.arrange(fig_stat_coef, fig_ml_importance,nrow= 1)
print(pp)











library(caret)
library(ggplot2)
library(dplyr)

# Load your saved models
gbm_model <-  readRDS("D:/DiskD/Master_program/Thesis2025/codes/best_ml_model.rds")
bayesian_model <- readRDS("D:/DiskD/Master_program/Thesis2025/codes/best_stat_model.rds")  

# Load your test data
# test_data should have your predictors and MCOMPLICATIONS outcome

# Get predicted probabilities
gbm_probs <- predict(gbm_model, newdata = test_data, type = "prob")[, "YES"]
bayesian_probs <- predict(bayesian_model, newdata = test_data, type = "prob")[, "YES"]

# Actual outcomes (0/1)
actual <- ifelse(test_data$MCOMPLICATIONS == "YES", 1, 0)

library(rms)
library(CalibrationCurves)

# Function to create calibration data
create_calibration_data <- function(predicted, actual, n_bins = 10) {
  # Create bins
  bins <- cut(predicted, breaks = quantile(predicted, probs = seq(0, 1, length.out = n_bins + 1)),
              include.lowest = TRUE)
  
  # Calculate observed and predicted proportions per bin
  calib_data <- data.frame(
    predicted = predicted,
    actual = actual,
    bin = bins
  ) %>%
    group_by(bin) %>%
    summarise(
      mean_predicted = mean(predicted),
      observed_prop = mean(actual),
      n = n(),
      .groups = "drop"
    )
  
  return(calib_data)
}

# Create calibration data
gbm_calib <- create_calibration_data(gbm_probs, actual, n_bins = 10)
bayesian_calib <- create_calibration_data(bayesian_probs, actual, n_bins = 10)


# Hosmer-Lemeshow test function
hosmer_lemeshow <- function(predicted, actual, g = 10) {
  # Create groups
  breaks <- quantile(predicted, probs = seq(0, 1, length.out = g + 1))
  groups <- cut(predicted, breaks = breaks, include.lowest = TRUE)
  
  # Observed and expected in each group
  obs_exp <- data.frame(
    predicted = predicted,
    actual = actual,
    group = groups
  ) %>%
    group_by(group) %>%
    summarise(
      observed = sum(actual),
      expected = sum(predicted),
      n = n(),
      .groups = "drop"
    )
  
  # Chi-square statistic
  chi_sq <- sum((obs_exp$observed - obs_exp$expected)^2 / 
                  (obs_exp$expected * (1 - obs_exp$expected / obs_exp$n)))
  
  # P-value (df = g - 2)
  p_value <- 1 - pchisq(chi_sq, df = g - 2)
  
  return(list(
    chi_square = chi_sq,
    df = g - 2,
    p_value = p_value,
    groups_data = obs_exp
  ))
}

# Perform Hosmer-Lemeshow test
hl_gbm <- hosmer_lemeshow(gbm_probs, actual, g = 10)
hl_bayesian <- hosmer_lemeshow(bayesian_probs, actual, g = 10)



# Calibration slope and intercept
# Ideal: intercept = 0, slope = 1

# GBM
calib_model_gbm <- glm(actual ~ gbm_probs, family = binomial)
gbm_intercept <- coef(calib_model_gbm)[1]
gbm_slope <- coef(calib_model_gbm)[2]

# Bayesian
calib_model_bayesian <- glm(actual ~ bayesian_probs, family = binomial)
bayesian_intercept <- coef(calib_model_bayesian)[1]
bayesian_slope <- coef(calib_model_bayesian)[2]



# Brier Score: measures accuracy of probabilistic predictions
# Lower is better, range [0, 1]

brier_score <- function(predicted, actual) {
  mean((predicted - actual)^2)
}

# Calculate Brier scores
brier_gbm <- brier_score(gbm_probs, actual)
brier_bayesian <- brier_score(bayesian_probs, actual)

# Brier Skill Score (relative to baseline)
baseline_prob <- mean(actual)
brier_baseline <- mean((baseline_prob - actual)^2)

bss_gbm <- 1 - (brier_gbm / brier_baseline)
bss_bayesian <- 1 - (brier_bayesian / brier_baseline)

# Plot calibration curves
p_calib <- ggplot() +
  # Perfect calibration line
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", 
              color = "black", size = 1) +
  
  # GBM calibration
  geom_line(data = gbm_calib, 
            aes(x = mean_predicted, y = observed_prop, color = "GBM"),
            size = 1.2) +
  geom_point(data = gbm_calib,
             aes(x = mean_predicted, y = observed_prop, color = "GBM"),
             size = 3) +
  
  # Bayesian calibration
  geom_line(data = bayesian_calib,
            aes(x = mean_predicted, y = observed_prop, color = "Bayesian LR"),
            size = 1.2) +
  geom_point(data = bayesian_calib,
             aes(x = mean_predicted, y = observed_prop, color = "Bayesian LR"),
             size = 3) +
  
  scale_color_manual(values = c("GBM" = "#9D4EDD", "Bayesian LR" = "#0077B6")) +
  
  labs(
    x = "Predicted Probability",
    y = "Observed Proportion",
    color = "Model"
  ) +
  
  coord_fixed(ratio = 1, xlim = c(0, 1), ylim = c(0, 1)) +
  
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

print(p_calib)



a <- results_clean %>%
  group_by(Model) %>%
  summarise(
    AUC = mean(AUC, na.rm = TRUE),
    Accuracy = mean(Accuracy, na.rm = TRUE),
    NPV = mean(NPV, na.rm = TRUE),
    Sensitivity = mean(Sensitivity, na.rm = TRUE),
    F1_Score = mean(F1_Score, na.rm = TRUE),
    .groups = "drop"
  )
s <- (a[4,2]*0.4) + (a[4,3]*0.3) + (a[4,6]*0.3)



(a[1,2]*0.4) + (a[1,3]*0.3) + (a[1,6]*0.3)