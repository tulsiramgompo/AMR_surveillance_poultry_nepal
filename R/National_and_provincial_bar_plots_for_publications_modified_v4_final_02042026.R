
library(readr)
library(dplyr)
library(AMR)
library(readr)
library(ggplot2)
library(ggthemes)
library(gridExtra)
library(tidyr)
options(AMR_locale = "en")
getwd()
setwd("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data")
# province_wide_ecoli_data<-read_csv("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data\\nation_data_mdro_final_hatchery_removed_03_imputation_final_set_2.csv")
province_wide_ecoli_data<-read_csv("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data\\nation_data_mdro_final_hatchery_removed_03_imputation_final_set_3_14072025.csv")
province_wide_ecoli_data
str(province_wide_ecoli_data)
# Decoding for the microorganism
province_wide_ecoli_data<-province_wide_ecoli_data %>%
  mutate (bacteria = as.mo (Organism_isolated),
          bacteria_name = mo_name (Organism_isolated  ))
province_wide_ecoli_data
mo_uncertainties()

#Calculate the overall Resistance proportion and sensitivity proportion
head(province_wide_ecoli_data)
province_wide_ecoli_data <- province_wide_ecoli_data %>% # this is working after that
mutate(across(where(is_sir_eligible), as.sir))
province_wide_ecoli_data
str(province_wide_ecoli_data)
# calculate the Resistance proportion
resistance_proportion <- province_wide_ecoli_data %>%
  group_by(Organism_isolated ) %>%
  proportion_df(combine_SI = TRUE)# if you want to keep S,I and R use combine_SI=FALSE)
head(resistance_proportion)
resistance_proportion

# Set order of names alphabetically within antibiotic class
ab_order <- c("Ampicillin", "Amoxicillin_clavulanic_acid", "Piperacillin_tazobactam", "Cefuroxime", 
              "Cefuroxime_axetil", "Ceftriaxone", "Cefoperazone_sulbactam", "Cefepime", 
              "Ertapenem", "Imipenem", "Meropenem", "Nalidixic_acid", "Ciprofloxacin", 
              "Amikacin", "Gentamicin", "Tigecycline", "Trimethoprim_sulfamethoxazole", 
              "Colistin", "Nitrofurantoin")

# Set labels for plot without underscores and with class appended to start of name
ab_labels <- c("Ampicillin", "Amoxicillin/clavulanic acid", "Piperacillin/tazobactam", "Cefuroxime", 
               "Cefuroxime Axetil", "Ceftriaxone", "Cefoperazone/sulbactam", "Cefepime", 
               "Ertapenem", "Imipenem", "Meropenem", "Nalidixic Acid", "Ciprofloxacin", 
               "Amikacin", "Gentamicin", "Tigecycline", "Trimethoprim/sulfamethoxazole", 
               "Colistin", "Nitrofurantoin")

# Define the classes for each antimicrobial
ab_classes <- c("Beta-lactam", "Beta-lactam", "Beta-lactam", 
                "Cephalosporin", "Cephalosporin", "Cephalosporin", 
                "Cephalosporin", "Cephalosporin", "Carbapenem", 
                "Carbapenem", "Carbapenem", "Quinolone", "Quinolone", 
                "Aminoglycoside", "Aminoglycoside", "Glycylcycline", 
                "Sulfonamide", "Polymyxin", "Nitrofuran")

# Create a named vector to map each antimicrobial to its class
class_mapping <- setNames(ab_classes, ab_labels)

# Print the mapping
print(class_mapping)

# Create a new labels vector that combines antimicrobial names with their classes


ab_labels_with_classes <- paste(ab_labels, "(", ab_classes, ")", sep = "")
ab_labels_with_classes <- gsub("\\(", " (", ab_labels_with_classes) #space after bracket


# Set labels for regions from west to east 
province_order <- c("Koshi", "Madesh", "Bagmati", "Gandaki", "Lumbini", "Karnali", "Farwestern")
province_wide_ecoli_data$Province_ordered <- factor(province_wide_ecoli_data$Province, levels = province_order) # appending new cols to total 
#existing data frame.


# Reorder the Legend factor levels to ensure "R" is first
# Set "R" to be first

#Plot nationals
# Create the national-wide plot with flipped coordinates
# Create a custom color palette
custom_palette <- c("SI" = "lightblue", "R" = "orange")

g_national <- province_wide_ecoli_data %>%
  ggplot() +
  geom_sir(translate_ab = FALSE, combine_SI = TRUE, x = "antibiotic", width = 0.7) +
  
  # PERCENT SCALE (0–100)
  scale_y_continuous(
    breaks = seq(0, 1, 0.1),      # raw proportions
    labels = seq(0, 100, 10)      # pretty labels
  ) +
  
  scale_x_discrete(limit = rev(ab_order), labels = rev(ab_labels_with_classes)) +
  ylab("Proportion (%)") +
  xlab("Antimicrobial") +
  labs(fill = "Legend", title = "National prevalence of resistance 
       (N = 464)") +
  
  theme_classic() +
  theme(
    axis.title.y = element_text(face = "bold", size = 10),
    axis.text.y  = element_text(size = 10),
    axis.title.x = element_text(face = "bold", size = 10),
    axis.text.x  = element_text(size = 8),
    legend.title = element_text(face = "bold", size = 12),
    legend.text  = element_text(size = 12),
    legend.position = "none",
    plot.title = element_text(face= "bold",hjust = 0.5, size = 12)
  ) +
  
  scale_fill_manual(
    values = custom_palette,
    labels = c("SI" = "Susceptible", "R" = "Resistant")
  ) +
  
  coord_flip()

print(g_national)
#Legend slight left for combine plot

g_national <- g_national +
  theme(
    plot.title = element_text(face = "bold", size = 12, hjust = 0.10)  # move slightly left
  )


##########################################310/12/2025#########################################
## For region faceted 
# Step 1: Pivot to long format

# Step 1: Pivot to long format for S/I/R columns
sir_columns <- province_wide_ecoli_data %>% 
  select(where(is_sir_eligible)) %>% 
  names()

province_long <- province_wide_ecoli_data %>%
  pivot_longer(
    cols = all_of(sir_columns),
    names_to = "antibiotic",
    values_to = "interpretation"
  ) %>%
  mutate(
    interpretation = toupper(as.character(interpretation)),
    interpretation = ifelse(interpretation %in% c("S", "I", "R"), interpretation, NA),
    interpretation = ifelse(interpretation == "S" | interpretation == "I", "SI", interpretation)
  )
# Antibiotic in order
province_long <- province_long %>%
  mutate(antibiotic = factor(antibiotic, levels = c(
    "Ampicillin", "Amoxicillin_clavulanic_acid", "Piperacillin_tazobactam", "Cefuroxime",
    "Cefuroxime_axetil", "Ceftriaxone", "Cefoperazone_sulbactam", "Cefepime",
    "Ertapenem", "Imipenem", "Meropenem", "Nalidixic_acid", "Ciprofloxacin",
    "Amikacin", "Gentamicin", "Tigecycline", "Trimethoprim_sulfamethoxazole",
    "Colistin", "Nitrofurantoin"
  )))

ab_labels <- c(
  "Ampicillin" = "Ampicillin",
  "Amoxicillin_clavulanic_acid" = "Amoxicillin/clavulanic acid",
  "Piperacillin_tazobactam" = "Piperacillin/tazobactam",
  "Cefuroxime" = "Cefuroxime",
  "Cefuroxime_axetil" = "Cefuroxime Axetil",
  "Ceftriaxone" = "Ceftriaxone",
  "Cefoperazone_sulbactam" = "Cefoperazone/sulbactam",
  "Cefepime" = "Cefepime",
  "Ertapenem" = "Ertapenem",
  "Imipenem" = "Imipenem",
  "Meropenem" = "Meropenem",
  "Nalidixic_acid" = "Nalidixic Acid",
  "Ciprofloxacin" = "Ciprofloxacin",
  "Amikacin" = "Amikacin",
  "Gentamicin" = "Gentamicin",
  "Tigecycline" = "Tigecycline",
  "Trimethoprim_sulfamethoxazole" = "Trimethoprim/sulfamethoxazole",
  "Colistin" = "Colistin",
  "Nitrofurantoin" = "Nitrofurantoin"
)


# Step 2: Calculate proportions per antibiotic per province
# province_summary <- province_summary %>%
#   mutate(antibiotic = factor(antibiotic, levels = names(ab_labels)))

# #province sample size to append  in plot
province_labels <- c(
  "Koshi"       = "Koshi (n=81)",
  "Madesh"      = "Madesh (n=47)",
  "Bagmati"     = "Bagmati (n=162)",
  "Gandaki"     = "Gandaki (n=62)",
  "Lumbini"     = "Lumbini (n=43)",
  "Karnali"     = "Karnali (n=36)",
  "Farwestern"  = "Farwestern (n=33)"
)

# Step 3: Calculate proportions per antibiotic per province
province_summary <- province_long %>%
  group_by(Province, antibiotic, interpretation) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(Province, antibiotic) %>%
  mutate(percent = count / sum(count) * 100)


# Order the province label
province_levels <- c("Koshi", "Madesh", "Bagmati", "Gandaki", "Lumbini", "Karnali", "Farwestern")
province_summary <- province_summary %>%
  mutate(Province = factor(Province, levels = province_levels))


# Step 3: Faceted bar plot

g_region <-ggplot(province_summary, aes(x = antibiotic, y = percent, fill = interpretation)) +
  geom_col(width =0.9, position = "stack") +
  scale_fill_manual(values = c("SI" = "lightblue", "R" = "orange"),
                    labels = c("SI" = "Susceptible", 
                               "R"  = "Resistant")
  ) +              
  scale_x_discrete(limit = rev(ab_order), labels = ab_labels) +
  facet_wrap(~ Province, ncol = 3, labeller = labeller(Province = province_labels)) +
  #facet_wrap(~ Province, ncol = 3) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 10),      # raw proportions
    labels = seq(0, 100, 10),
  ) +
 
coord_flip() +
  ylab("Proportion (%)") +
  xlab("Antimicrobial") +
  labs(fill = " ", title = "Provincial prevalences of resistance") +
  theme_minimal() +
  theme(
    axis.title.y = element_text(face = "bold", size = 10),
    axis.title.x = element_text(face = "bold", size = 10),
    axis.text.y = element_text( size = 9,family = "Arial"),
    axis.text.x  = element_text( size = 10,family = "Arial"),
    strip.text = element_text( face= "bold",size = 10),
    plot.title = element_text(face= "bold",hjust = 0.5,size = 12)
  )  
g_region
#positioning at bottomm right corner legend 
g_region <- g_region +
  theme(legend.position = c(0.85, 0.1))   # (x, y) inside panel
g_region
#A

# Display the plot
print(g_region)

# #Arranging the plots
# library(gridExtra)
# 
# # Combine the national plot and province plots with adjusted widths
# grid.arrange(g_national, g_region, ncol = 2, widths = c(1, 2))  # Adjust widths as needed

##Alternatively, using the patch work to make new layouts




######################################################################################################

#Save the work

library(patchwork)

# Combine the plots
combined_plot <- g_national + g_region + 
  plot_layout(ncol = 2, widths = c(0.25, 0.75))

#
tiff("AMR_prevalence_national_provincial_final_10122025.tiff",
     width = 8, height = 4, units = "in", res = 300, compression = "lzw", family = "Arial")

print(combined_plot)

dev.off()


print(combined_plot)
dev.off()



##############################Statistical tests to show differences between the provinces across the antimicrobial (03/03/2026) ###############################################################
# Provincial summary shows the data frame
province_summary
View(province_summary)

province_summary %>%
  group_by(antibiotic) %>%
  summarise(p = chisq.test(table(Province, interpretation))$p.value)


# Global test across all antimicrobial
#The chi‑square test answers:
  # “Is the proportion of R significantly different across antimicrobial?”
#Run following code
tab <- xtabs(count ~ antibiotic + interpretation, data = province_summary)
chisq.test(tab)

## Does the proportion of R for Ampicillin differ across provinces?
##This is a one‑factor, multi‑level categorical comparison, and the correct test is:
#Hypothesis testing
#𝐻0: Proportion of R in AMP is the same in all provinces
#𝐻a:  At least one province differs for AMP resistance.
#This is a single‑factor, multi‑level comparison (Province has 7 levels)

amp_tab <- xtabs(count ~ Province + interpretation,
                 data = subset(province_summary, antibiotic == "Ampicillin"))
chisq.test(amp_tab) #p-value = 0.03596


#Run for all antimcrobials.

# 1. Compute raw p-values
results <- province_summary %>%
  group_by(antibiotic) %>%
  do({
    tab <- xtabs(count ~ Province + interpretation, data = .)
    data.frame(
      antibiotic = unique(.$antibiotic),
      p_value = chisq.test(tab)$p.value
    )
  })

# 2. Add adjusted p-values
results$adj_p_BH   <- p.adjust(results$p_value, method = "BH")
results$adj_p_bonf <- p.adjust(results$p_value, method = "bonferroni")

# 3. Add significance labels (using BH, recommended)
results$significant_BH <- ifelse(results$adj_p_BH < 0.05,
                                 "Significant", "Not significant")

# 4. (Optional) Add Bonferroni significance
results$significant_bonf <- ifelse(results$adj_p_bonf < 0.05,
                                   "Significant", "Not significant")

# View final table
results


install.packages("writexl")
library(writexl)

write_xlsx(results, "AMR_province_pvalues.xlsx")

# Run loop to test all antimicrobial

library(dplyr)
library(purrr)

# Get list of antimicrobial
antibiotics <- unique(province_summary$antibiotic)

# Function to run chi-square test for one antimicrobial
run_test <- function(ab) {
  df_ab <- subset(province_summary, antibiotic == ab)
  tab_ab <- xtabs(count ~ Province + interpretation, data = df_ab)
  
  # Compute expected counts
  expected <- suppressWarnings(chisq.test(tab_ab)$expected)
  
  if(any(expected < 5)) {
    # Use Monte Carlo simulation when chi-square assumptions fail
    pval <- chisq.test(tab_ab, simulate.p.value = TRUE, B = 10000)$p.value
    method <- "Chi-square (simulated)"
  } else {
    pval <- chisq.test(tab_ab)$p.value
    method <- "Chi-square"
  }
  
  data.frame(
    antibiotic = ab,
    method = method,
    p_value = pval
  )
}

##
library(dplyr)

results <- province_summary %>%
  group_by(antibiotic) %>%
  do({
    tab <- xtabs(count ~ Province + interpretation, data = .)
    data.frame(
      antibiotic = unique(.$antibiotic),
      p_value = chisq.test(tab)$p.value
    )
  })

results


# Apply to all antimicrobial
##map_df() applies run_test() to every antimicrobial and binds all results into one clean table.
results <- map_df(antibiotics, run_test) 
results

#There is significant difference among antimicrobial across provinces.

# 95%CI
province_CIs <- province_summary %>%
  group_by(antibiotic, Province) %>%
  summarise(
    R = sum(count[interpretation == "R"]),
    N = sum(count),
    prop = R / N,
    lower = prop.test(R, N)$conf.int[1],
    upper = prop.test(R, N)$conf.int[2],
    .groups = "drop"
  )
province_CIs

#CIs plots

library(ggplot2)

ggplot(province_CIs, aes(x = prop, y = Province)) +
  geom_point() +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2) +
  facet_wrap(~ antibiotic, scales = "free_x") +
  labs(
    x = "Resistance proportion (95% CI)",
    y = "Province",
    title = "Resistance proportions with 95% CIs for each antimicrobial"
  ) +
  theme_bw() +
  theme(strip.text = element_text(size = 10))

# Provincial level adjsusted p-values

province_pvals <- province_summary %>%
  group_by(antibiotic, Province) %>%
  summarise(
    R = sum(count[interpretation == "R"]),
    N = sum(count),
    p_value = prop.test(R, N)$p.value,
    .groups = "drop"
  ) %>%
  group_by(antibiotic) %>%
  mutate(p_adj = p.adjust(p_value, method = "BH"))
province_pvals 


#check significant rows
province_pvals %>% filter(p_adj < 0.05)

#Non-sig
a<-province_pvals %>% filter(p_adj >0.05)

print(a,n=15)
print(a, n = Inf)

## To see
province_tests <- province_summary %>%
  group_by(antibiotic) %>%
  summarise(
    test = list(chisq.test(table(Province, interpretation))),
    p_value = test[[1]]$p.value
  ) %>%
  mutate(p_adj = p.adjust(p_value, method = "BH"))
province_tests


## Final adjustmnet methods

# Fisher exact and Monte carlo simulation (added 16032026)
results <- province_summary %>%
  group_by(antibiotic) %>%
  summarise(
    p_value = {
      tab <- xtabs(count ~ Province + interpretation)
      
      if (min(dim(tab)) < 2) NA # removes having ony one columns as in case of meropenem, only one cell of "IS" as all of them are susceptible.
      else fisher.test(tab, simulate.p.value = TRUE, B = 10000)$p.value
    }
  ) %>%
  mutate(
    p_adj = p.adjust(p_value, method = "BH") #Adjustment of the p-values for FDR correction by Benjamini–Hochberg procedure, a method used to adjust p-values for multiple testing by controlling the False Discovery Rate (FDR).
  )
results

