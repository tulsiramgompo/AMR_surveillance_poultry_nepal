#Making Error barplots for the publications 
##library(readr)
library(readr)
library(ggplot2)
library(dplyr)
library(ggthemes)
setwd("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data")
production_CI_plot<-read_csv("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data\\prop_production_cofidence_interval_plots_mic_mmodified_02.csv")
dim(production_CI_plot)
str(production_CI_plot)
table(production_CI_plot$Antimicrobials)

# Define your list of antimicrobial in the desired order (focusing on critically important ones)
antimicrobials <- c(
  "Ampicillin",
  "Ceftriaxone",
  "Ciprofloxacin",
  "Colistin",
  "Gentamicin",
  "Nalidixic acid",
  "Trimethoprim sulfamethoxazole"
)


# Create a named vector for ypos assignment
ypos_mapping <- setNames(seq(1, length(antimicrobials)), antimicrobials)

# Convert Antimicrobials to a factor with levels in the specified order
production_CI_plot <- production_CI_plot %>%
  mutate(Antimicrobials = factor(Antimicrobials, levels = antimicrobials))

# Add ypos to your data frame based on the mapping
production_CI_plot <- production_CI_plot %>%
  mutate(ypos = ypos_mapping[Antimicrobials])

# Create plot
ggplot(production_CI_plot, aes(x = Prop_est, y = Antimicrobials)) +
  theme_bw() +
  geom_point() + 
  geom_errorbarh(
    aes(xmin = Lower_bound, xmax = upper_bond),
    height = 0.2
  ) +
  facet_grid(Birds ~ .) +
  scale_x_continuous(name = "Resistance proportion", limits = c(0, 1)) +
  scale_y_discrete(limits = rev(antimicrobials)) +
  geom_text(
    aes(x = xpos, y = Antimicrobials, label = label),
    colour = "black", size = 2.75,
    vjust = -0.5   # moves label slightly above the CI bar
  ) +
  theme(axis.title.y = element_text(vjust = 1))

## Adding color to significance bar
production_CI_plot <- production_CI_plot %>%
  mutate(
    highlight = ifelse(Antimicrobials == "Gentamicin", "Gentamicin", "Other")
  )
#plot
ggplot(production_CI_plot, aes(x = Prop_est, y = Antimicrobials)) +
  theme_bw() +
  
  # Points coloured by highlight
  geom_point(aes(colour = highlight)) +
  
  # Error bars coloured by highlight
  geom_errorbarh(
    aes(xmin = Lower_bound, xmax = upper_bond, colour = highlight),
    height = 0.2
  ) +
  
  facet_grid(Birds ~ .) +
  scale_x_continuous(name = "Resistance proportion", limits = c(0, 1)) +
  scale_y_discrete(limits = rev(antimicrobials)) +
  
  # Labels stay black
  geom_text(
    aes(x = xpos, y = Antimicrobials, label = label),
    colour = "black", size = 2.75,
    vjust = -0.5
  ) +
  
  # Colour scale: Gentamicin highlighted, others black
  scale_colour_manual(
    values = c(
      "Gentamicin" = "blue",
      "Other" = "black"
    )
  ) +
  
  # Remove legend
  guides(colour = "none") +
  
  theme(axis.title.y = element_text(vjust = 1))

# Save plot

ggsave(
  filename = "CI_plot_poultry_AMR_05042026.png",
  plot = last_plot(),
  width = 10,
  height = 10,
  dpi = 300
)

