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
province_wide_ecoli_data<-read_csv("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data\\nation_data_mdro_final_hatchery_removed.csv")

province_wide_ecoli_data<-read_csv("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data\\nation_data_mdro_final_hatchery_removed_03_imputation_final_set_2.csv")
province_wide_ecoli_data
str(province_wide_ecoli_data)
# Decoding for the microorganism
province_wide_ecoli_data<-province_wide_ecoli_data %>%
  mutate (bacteria = as.mo (Organism_isolated),
          bacteria_name = mo_name (Organism_isolated))
province_wide_ecoli_data
mo_uncertainties()

#Calculate the overall Resistance proportion and sensitivity proportion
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
#
# drug bug combinations important
x <- bug_drug_combinations(province_wide_ecoli_data)
x
a<-format(x)
a
View(a)


# group by province wise for the plots:

out <- province_wide_ecoli_data %>%
  group_by(Province ) %>%
  dplyr::select("Ampicillin","Amoxicillin_clavulanic_acid","Piperacillin_tazobactam","Cefuroxime","Cefuroxime_axetil",
                "Ceftriaxone","Cefoperazone_sulbactam","Cefepime","Ertapenem","Imipenem","Meropenem","Amikacin",
                "Gentamicin","Nalidixic_acid","Ciprofloxacin","Tigecycline","Nitrofurantoin","Colistin","Trimethoprim_sulfamethoxazole") %>%
  summarise(across(c(aminoglycosides(),quinolones(),penicillins(),tetracyclines(),cephalosporins(),carbapenems(),
                     polymyxins(),trimethoprims()),resistance))

out
View(out)


# Extract the table from the plot
library(gridExtra)
my_table <- tableGrob(out)
# Save the extracted table as an image
grid.arrange(my_table)

# Province list
table(province_wide_ecoli_data$Province)
# Province wise tables
Province_01<- bug_drug_combinations(province_wide_ecoli_data[province_wide_ecoli_data$Province == "Koshi",],
                                    FUN = mo_gramstain)         
head(Province_01)
format(Province_01, translate_ab = "name (atc)")

#Saving files in Excel
library(writexl)
write.table(Province_01, "clipboard", sep = "\t", row.names = FALSE) #Then C+V on new excel

Province_02<- bug_drug_combinations(province_wide_ecoli_data[province_wide_ecoli_data$Province == "Madesh",],
                                    FUN = mo_gramstain)
Province_02
B<-format(Province_02)
write.table(B, "clipboard", sep = "\t", row.names = FALSE) #Then C+V on new excel

Province_03<- bug_drug_combinations(province_wide_ecoli_data[province_wide_ecoli_data$Province == "Bagmati",],
                                    FUN = mo_gramstain)
Province_03
C<-format(Province_03)
write.table(C, "clipboard", sep = "\t", row.names = FALSE) #Then open new exceel file and do (control and V) and see the plots.

Province_04<- bug_drug_combinations(province_wide_ecoli_data[province_wide_ecoli_data$Province == "Gandaki",],
                                    FUN = mo_gramstain)
Province_04
D<-format(Province_04)
write.table(D, "clipboard", sep = "\t", row.names = FALSE) #Then C+V on new excel

Province_05<- bug_drug_combinations(province_wide_ecoli_data[province_wide_ecoli_data$Province == "Lumbini",],
                                    FUN = mo_gramstain)
Province_05
E<-format(Province_05)
write.table(E, "clipboard", sep = "\t", row.names = FALSE) #Then C+V on new excel

Province_06<- bug_drug_combinations(province_wide_ecoli_data[province_wide_ecoli_data$Province == "Karnali",],
                                    FUN = mo_gramstain)
Province_06
F<-format(Province_06)
write.table(F, "clipboard", sep = "\t", row.names = FALSE) #Then C+V on new excel

Province_07<- bug_drug_combinations(province_wide_ecoli_data[province_wide_ecoli_data$Province == "Farwestern",],
                                    FUN = mo_gramstain)
Province_07
F<-format(Province_07)
write.table(F, "clipboard", sep = "\t", row.names = FALSE) #Then C+V on new excel


