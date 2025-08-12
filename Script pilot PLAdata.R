setwd(r"(C:\Users\Gebruiker\Downloads\Thesis data)")

plantdata <- read.table(
  file="pixel_tab.txt",
  header = TRUE
)

positions <-  read.table(
  file="Camera_plant_positions.txt",
  header = TRUE,
  sep = "\t"
)

library(ggplot2)
library(dplyr)

positions$position <- as.integer(
  gsub(
    "position ",
    "",
    positions$position
  )
)


positions$Camera <- gsub(
  "Camera ",
  "uEye00",
  positions$Camera
)

colnames(positions)[1] <- "cam_id"

merged_data <- merge(plantdata, positions, by = c("cam_id", "position"))


merged_data$HAT <- merged_data$hour + 24 * (merged_data$day - min(merged_data$day))


max_HAT <- max(merged_data$HAT)
final_PLA <- merged_data %>% filter(HAT == max_HAT)

final_PLA$treatment <- factor(final_PLA$treatment, levels = c("1 uM", "12.5 uM", "25 uM", "37.5 uM", "50 uM", "1 mM"))

final_PLA$accession <- factor(final_PLA$accession)


final_PLA <- final_PLA %>%
  filter(PLA >= 1000)


avg_per_treatment <- final_PLA %>%
  group_by(treatment) %>%
  summarise(mean_PLA = mean(PLA, na.rm = TRUE))


avg_per_treatment_accession <- final_PLA %>%
  group_by(treatment, accession) %>%
  summarise(mean_PLA = mean(PLA, na.rm = TRUE))


print(avg_per_treatment)
print(avg_per_treatment_accession)


ggplot(final_PLA, aes(x = treatment, y = PLA, fill = accession)) +
  geom_boxplot() +
  labs(
    title = 'Projected Leaf Area by Treatment and Accession',
    x = 'Treatment concentration',
    y = 'PLA'
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18),       # Titel van de plot
    axis.title = element_text(size = 14),                      # X- en Y-as titels
    axis.text = element_text(size = 12),                       # Tick labels op assen
    legend.title = element_text(size = 14),                    # Titel in legenda
    legend.text = element_text(size = 12)                      # Tekst in legenda
  )



anova_result <- aov(PLA ~ treatment, data = final_PLA)

summary(anova_result)

TukeyHSD(anova_result)



