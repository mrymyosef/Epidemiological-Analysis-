# تحميل المكتبات
library(readxl)
library(dplyr)
library(flextable)
library(officer)
library(janitor)
library(writexl)


# قراءة الملف (غيري المسار حسب مكان الملف عندك)
 data <- read_excel("~/Desktop/ Epidemiological .xlsx")

# حساب التكرار والنسبة المئوية
bacteria_summary <- data %>%
  group_by(`bacterial species`) %>%
  summarise(Frequency = n()) %>%
  mutate(Percentage = round((Frequency / sum(Frequency)) * 100, 2))


bacteria_summary$Species <- recode(bacteria_summary$`bacterial species`,
                                   `1` = "ACINETOBACTER BAUMANNII",
                                   `2` = "ESCHERICHIA COLI ",
                                   `3` = "KLEBSIELLA PNEUMONIAE ",
                                   `4` = "PSEUDOMONAS AERUGINOSA ")


library(ggplot2)

# Bar chart for frequency
ggplot(bacteria_summary, aes(x = Species, y = Frequency, fill = Species)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_text(aes(label = paste0(Frequency, " (", Percentage, "%)")), 
            vjust = -0.5, size = 4) +
  labs(title = "Distribution of Bacterial Species",
       x = "Bacterial Species",
       y = "Frequency") +
  theme_minimal() +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 25, hjust = 1))


# إعادة ترتيب الجدول لعرض الأسماء
final_table <- bacteria_summary %>%
  select(Species, Frequency, Percentage)


# إنشاء جدول منسق APA
ft <- flextable(final_table)
ft <- set_header_labels(ft,
                        Species = "Bacterial species",
                        Frequency = "Frequency",
                        Percentage = "Percentage (%)") %>%
  autofit() %>%
  bold(part = "header") %>%
  align(align = "center", part = "all")

# إضافة جدول وعنوان ونوت لملف Word
doc <- read_docx() %>%
  body_add_par("Table 1", style = "heading 1") %>%
  body_add_par("Distribution of Bacterial Species (N = 530)", style = "Normal") %>%
  body_add_flextable(ft) %>%
  body_add_par("Note. Percentages are rounded to one decimal place.", style = "Normal")





-----------------------

# حساب التكرار والنسبة المئوية
source_infection_summary <- data %>%
  group_by(`Source of infection`) %>%
  summarise(Frequency = n()) %>%
  mutate(Percentage = round((Frequency / sum(Frequency)) * 100, 2))

# إنشاء جدول منسق APA
ft <- flextable(final_table)
ft <- set_header_labels(ft,
                        Species = "Source of infection",
                        Frequency = "Frequency",
                        Percentage = "Percentage (%)") %>%
  autofit() %>%
  bold(part = "header") %>%
  align(align = "center", part = "all")

source_infection_summary$Species <- recode(source_infection_summary$`Source of infection`,
                                   `1` = "MISCELLANEOUS",
                                   `2` = "RESPIRATORY ",
                                   `3` = "BLOOD ",
                                   `4` = "URINE ",
                                   `5` = " SCREENING")
library(ggplot2)

ggplot(source_infection_summary, aes(x = Species, y = Frequency, fill = Species)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_text(aes(label = paste0(Frequency, " (", Percentage, "%)")),
            vjust = -0.5, size = 4) +
  labs(title = "Distribution of Sources of Infection",
       x = "Source of Infection",
       y = "Frequency") +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 25, hjust = 1)
  )




# إعادة ترتيب الجدول لعرض الأسماء
final_table <- source_infection_summary %>%
  select(Species, Frequency, Percentage)





# إضافة جدول وعنوان ونوت لملف Word
doc <- read_docx() %>%
  body_add_par("Table 1", style = "heading 1") %>%
  body_add_par("Distribution of Source of infection (N = 530)", style = "Normal") %>%
  body_add_flextable(ft) %>%
  body_add_par("Note. Percentages are rounded to one decimal place.", style = "Normal")




---------------------------------------------------------
  # حساب التكرار والنسبة المئوية
  Site_infection_summary <- data %>%
  group_by(`Site of infection`) %>%
  summarise(Frequency = n()) %>%
  mutate(Percentage = round((Frequency / sum(Frequency)) * 100, 2))

# إنشاء جدول منسق APA
ft <- flextable(final_table)
ft <- set_header_labels(ft,
                        Species = "Site of infection",
                        Frequency = "Frequency",
                        Percentage = "Percentage (%)") %>%
  autofit() %>%
  bold(part = "header") %>%
  align(align = "center", part = "all")

Site_infection_summary <- Site_infection_summary %>%
  mutate(
    Species = recode(`Site of infection`,
                     `1` = "Abdominal Wall",
                     `2` = "SPUTUM",
                     `3` = "ABSCESS",
                     `4` = "VENOUS LINE",
                     `5` = "MID-STREAM URINE",
                     `6` = "RECTAL",
                     `7` = "PERITONEAL FLUID",
                     `8` = "Nasopharyngeal Aspirate",
                     `9` = "TISSUE",
                     `10` = "ENDOTRACHEAL",
                     `11` = "WOUND",
                     `12` = "BODY FLUID",
                     `13` = "PERIPHERAL LINE",
                     `14` = "CENTRAL LINE",
                     `15` = "CSF",
                     `16` = "CLEAN CATCH",
                     `17` = "Foot",
                     `18` = "Swab",
                     `19` = "Throat swab",
                     `20` = "PERITONEAL wash",
                     `21` = "PENILE",
                     `22` = "BAL",
                     `23` = "BILE DUCT",
                     `24` = "SCREENING",
                     `25` = "BLOOD",
                     `26` = "EYE",
                     `27` = "THROAT",
                     `28` = "PLEURAL FLUID",
                     `29` = "Hip",
                     `30` = "TRACHEA")
  ) %>%
  mutate(Species = trimws(Species)) 
                                         
                                         
# إعادة ترتيب الجدول لعرض الأسماء
                                         
final_table <- Site_infection_summary %>%
  select(Species, Frequency, Percentage)


# إضافة جدول وعنوان ونوت لملف Word
doc <- read_docx() %>%
  body_add_par("Table 1", style = "heading 1") %>%
  body_add_par("Distribution of site of infection (N = 530)", style = "Normal") %>%
  body_add_flextable(ft) %>%
  body_add_par("Note. Percentages are rounded to one decimal place.", style = "Normal")



print(doc, target = "site of infection_summary.docx")

# فتح الملف مباشرة
browseURL("site of infection_summary.docx")




------------------------------------------------
  
  # حساب التكرار والنسبة المئوية
  Fever_Related_summary <- data %>%
  group_by(`Fever_Related`) %>%
  summarise(Frequency = n()) %>%
  mutate(Percentage = round((Frequency / sum(Frequency)) * 100, 2))

# إنشاء جدول منسق APA
ft <- flextable(final_table)
ft <- set_header_labels(ft,
                        Species = "Fever_Related",
                        Frequency = "Frequency",
                        Percentage = "Percentage (%)") %>%
  autofit() %>%
  bold(part = "header") %>%
  align(align = "center", part = "all")

Fever_Related_summary$Species <- recode(Fever_Related_summary$`Fever_Related`,
                                         `0` = "No ",
                                         `1` = "Yes ")
                                         

# إعادة ترتيب الجدول لعرض الأسماء

final_table <- Fever_Related_summary %>%
  select(Species, Frequency, Percentage)


# إضافة جدول وعنوان ونوت لملف Word
doc <- read_docx() %>%
  body_add_par("Table 1", style = "heading 1") %>%
  body_add_par("Distribution of Fever_Related (N = 530)", style = "Normal") %>%
  body_add_flextable(ft) %>%
  body_add_par("Note. Percentages are rounded to one decimal place.", style = "Normal")




------------------------------------------------------------
  
  # حساب التكرار والنسبة المئوية
  No_related_risk_factors_summary <- data %>%
  group_by(`No_related_risk_factors`) %>%
  summarise(Frequency = n()) %>%
  mutate(Percentage = round((Frequency / sum(Frequency)) * 100, 2))


No_related_risk_factors_summary$Species <- recode(No_related_risk_factors_summary$`No_related_risk_factors`,
                                        `0` = "No ",
                                        `1` = "Yes ")


# إعادة ترتيب الجدول لعرض الأسماء

final_table <-No_related_risk_factors_summary %>%
  select(Species, Frequency, Percentage)


# إنشاء جدول منسق APA
ft <- flextable(final_table)
ft <- set_header_labels(ft,
                        Species = "No_related_risk_factors",
                        Frequency = "Frequency",
                        Percentage = "Percentage (%)") %>%
  autofit() %>%
  bold(part = "header") %>%
  align(align = "center", part = "all")

# إضافة جدول وعنوان ونوت لملف Word
doc <- read_docx() %>%
  body_add_par("Table 1", style = "heading 1") %>%
  body_add_par("Distribution of No_related_risk_factors (N = 530)", style = "Normal") %>%
  body_add_flextable(ft) %>%
  body_add_par("Note. Percentages are rounded to one decimal place.", style = "Normal")



-----------------------------------------------------------------------

  library(janitor)
library(dplyr)

# Crosstab counts
crosstab_counts <- tabyl(data, `Site of infection`, `bacterial species`) %>%
  adorn_totals(c("row", "col"))

# Crosstab column percentages
crosstab_perc <- tabyl(data, `Site of infection`, `bacterial species`) %>%
  adorn_percentages("col") %>%      # <-- change "row" to "col"
  adorn_totals(c("row", "col"))

# Combine counts and percentages into one table
crosstab_combined <- crosstab_counts
for (col in names(crosstab_counts)[-1]) {
  crosstab_combined[[col]] <- paste0(
    crosstab_counts[[col]], " (", round(crosstab_perc[[col]] * 100, 1), "%)"
  )
}

# Chi-square test (without totals row/col)
chi_data <- table(data$`Site of infection`, data$`bacterial species`)
chi_result <- chisq.test(chi_data)

# Optional: simulate p-value for small expected counts
chi_result_sim <- chisq.test(chi_data, simulate.p.value = TRUE, B = 10000)

# View results
crosstab_combined
chi_result
chi_result_sim

# المسار الصحيح بدون ~ بعد أي مجلد
file_path <- "/Users/mariamyoussef/Desktop/g.xlsx"

# تصدير الجدول
write_xlsx(crosstab_combined, path = file_path)

# فتح الملف مباشرة (Mac)
system(paste("open", shQuote(file_path)))


  
------------------------------------
  
  # Crosstab with raw counts
  crosstab_counts <- tabyl(data, `Source of infection`, `bacterial species`) %>%
  adorn_totals(c("row", "col"))

# Crosstab with row percentages (numeric, not formatted yet)
crosstab_perc <- tabyl(data, `Source of infection`, `bacterial species`) %>%
  adorn_percentages("row") %>%
  adorn_totals(c("row", "col"))

# Format both together: Count (XX.X%)
crosstab_combined <- crosstab_counts
for (col in names(crosstab_counts)[-1]) {
  crosstab_combined[[col]] <- paste0(
    crosstab_counts[[col]], " (", round(crosstab_perc[[col]] * 100, 1), "%)"
  )
}


# Chi-square test (without totals row/col)
chi_data <- table(data$`Source of infection`, data$`bacterial species`)
chi_result <- chisq.test(chi_data)

chisq.test(chi_data, simulate.p.value = TRUE, B = 10000)


# المسار الصحيح بدون ~ بعد أي مجلد
file_path <- "/Users/mariamyoussef/Desktop/gt.xlsx"

# تصدير الجدول
write_xlsx(crosstab_combined, path = file_path)

# فتح الملف مباشرة (Mac)
system(paste("open", shQuote(file_path)))

  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  -------------------------------------
  
  # Crosstab with raw counts
  crosstab_counts <- tabyl(data, `No_related_risk_factors`,`bacterial species`) %>%
  adorn_totals(c("row", "col"))

# Crosstab with row percentages (numeric, not formatted yet)
crosstab_perc <- tabyl(data, `No_related_risk_factors`, `bacterial species`) %>%
  adorn_percentages("row") %>%
  adorn_totals(c("row", "col"))

# Format both together: Count (XX.X%)
crosstab_combined <- crosstab_counts
for (col in names(crosstab_counts)[-1]) {
  crosstab_combined[[col]] <- paste0(
    crosstab_counts[[col]], " (", round(crosstab_perc[[col]] * 100, 1), "%)"
  )
}

# Chi-square test (without totals row/col)
chi_data <- table(data$`No_related_risk_factors`, data$`bacterial species`)
chi_result <- chisq.test(chi_data)

chisq.test(chi_data, simulate.p.value = TRUE, B = 10000)




# المسار الصحيح بدون ~ بعد أي مجلد
file_path <- "/Users/mariamyoussef/Desktop/g.xlsx"

# تصدير الجدول
write_xlsx(crosstab_combined, path = file_path)

# فتح الملف مباشرة (Mac)
system(paste("open", shQuote(file_path)))


----------------------
  
  # Crosstab with raw counts
  crosstab_counts <- tabyl(data, `Previous CRO`,`MDR status2`) %>%
  adorn_totals(c("row", "col"))

# Crosstab with row percentages (numeric, not formatted yet)
crosstab_perc <- tabyl(data, `Previous CRO`, `MDR status2`) %>%
  adorn_percentages("row") %>%
  adorn_totals(c("row", "col"))

# Format both together: Count (XX.X%)
crosstab_combined <- crosstab_counts
for (col in names(crosstab_counts)[-1]) {
  crosstab_combined[[col]] <- paste0(
    crosstab_counts[[col]], " (", round(crosstab_perc[[col]] * 100, 1), "%)"
  )
}


# Chi-square test (without totals row/col)
chi_data <- table(data$`Previous CRO`, data$`MDR status2`)
chi_result <- chisq.test(chi_data)

chisq.test(chi_data, simulate.p.value = TRUE, B = 10000)



# المسار الصحيح بدون ~ بعد أي مجلد
file_path <- "/Users/mariamyoussef/Desktop/gb.xlsx"

# تصدير الجدول
write_xlsx(crosstab_combined, path = file_path)

# فتح الملف مباشرة (Mac)
system(paste("open", shQuote(file_path)))

----------------------------------------------------
  
  No_antibiotic_summary <- data %>%
  group_by(`No_antibiotic`) %>%
  summarise(Frequency = n()) %>%
  mutate(Percentage = round((Frequency / sum(Frequency)) * 100, 2))


No_antibiotic_summary$Species <- recode(No_antibiotic_summary$`No_antibiotic`,
                                   `0` = "no",
                                   `1` = "yes")

# إعادة ترتيب الجدول لعرض الأسماء
final_table <-No_antibiotic_summary %>%
  select(Species, Frequency, Percentage)


# إنشاء جدول منسق APA
ft <- flextable(final_table)
ft <- set_header_labels(ft,
                        Species = "No_antibiotic",
                        Frequency = "Frequency",
                        Percentage = "Percentage (%)") %>%
  autofit() %>%
  bold(part = "header") %>%
  align(align = "center", part = "all")

# إضافة جدول وعنوان ونوت لملف Word
doc <- read_docx() %>%
  body_add_par("Table 1", style = "heading 1") %>%
  body_add_par("Distribution of  No_antibiotic (N = 530)", style = "Normal") %>%
  body_add_flextable(ft) %>%
  body_add_par("Note. Percentages are rounded to one decimal place.", style = "Normal")

print(doc, target = "No_antibiotic_table.docx")

browseURL("No_antibiotic_table.docx")
