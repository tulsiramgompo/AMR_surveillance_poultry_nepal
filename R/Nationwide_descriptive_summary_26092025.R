library(readr)
library(dplyr)
library(AMR)
library(readr)
library(ggplot2)
library(ggthemes)
options(AMR_locale = "en")
getwd()
setwd("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data")
national_wide_ecoli_data<-read_csv("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data\\nation_data_mdro_final_hatchery_removed_03_imputation_final_set_2.csv")
national_wide_ecoli_data
str(national_wide_ecoli_data)
# Decoding for the microorganism
national_wide_ecoli_data<-national_wide_ecoli_data %>%
  mutate (bacteria= as.mo (Organism_isolated  ),
          bacteria_name = mo_name (Organism_isolated  ))
national_wide_ecoli_data
mo_uncertainties()

#Calculate the overall Resistance proportion and sensitivity proportion
national_wide_ecoli_data <- national_wide_ecoli_data%>%
  mutate(across(where(is_sir_eligible), as.sir))
str(national_wide_ecoli_data)

# calculate the Resistance proportion and confidence intervals
resistance_proportion_1 <- national_wide_ecoli_data %>%
  group_by(Organism_isolated ) %>%
  proportion_df(combine_SI = TRUE)  # if you want to keep S,I and R use combine_SI=FALSE)
head(resistance_proportion_1)

# Sort the resistance proportions for R values with 95% CI
sorted_resistance_R_CI <- resistance_proportion_1 %>%
  filter(interpretation == "R") %>%  # Filter for resistant cases
  arrange(desc(value))  # Sort by value in descending order

# Display the sorted results
print(sorted_resistance_R_CI)

# Save the sorted results to an Excel file
write_xlsx(sorted_resistance_R_CI, "sorted_resistance_R_CI.xlsx")


# summary of all drug bug combinations 
x <- bug_drug_combinations(national_wide_ecoli_data)
x
a<-format(x) # drugs with The Anatomical Therapeutic Chemical (ATC) codes of WHO
a


# Extract the table from the plot
library(gridExtra)
my_table <- tableGrob(a)
# Save the extracted table as an image
grid.arrange(my_table)

#bug_drug_combinations with gram negatives (example_Organism_Name, with FUN )
y<-bug_drug_combinations(national_wide_ecoli_data, 
                         FUN = mo_gramstain)
y
format(y)

# group by production types:

out <- national_wide_ecoli_data %>%
  group_by(Production_type) %>%
  dplyr::select("Ampicillin","Amoxicillin_clavulanic_acid","Piperacillin_tazobactam","Cefuroxime","Cefuroxime_axetil",
                "Ceftriaxone","Cefoperazone_sulbactam","Cefepime","Ertapenem","Imipenem","Meropenem","Amikacin",
                "Gentamicin","Nalidixic_acid","Ciprofloxacin","Tigecycline","Nitrofurantoin","Colistin","Trimethoprim_sulfamethoxazole") %>%
  summarise(across(c(aminoglycosides(),quinolones(),penicillins(),tetracyclines(),cephalosporins(),carbapenems(),
                     polymyxins(),trimethoprims()),resistance)) 

out