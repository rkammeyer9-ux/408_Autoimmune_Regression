#Regression Final Project Code
{r}
library(tidyr)
library(ggplot2)
library(dplyr)
library(skimr)

#load the data
#data<-read.csv("/Users/rachelparks/Documents/Data/Autoimmune_Disorder_10k_with_All_Disorders.csv")
data <- read.csv(file.choose())
                 
#EDA
dim(data)
str(data)
summary(data$Diagnosis)
sort(table(data$Diagnosis), decreasing = TRUE)[c(1:5,111:116)]
data$Group<-ifelse(data$Diagnosis=="Normal","Normal","Disease")
table(data$Group)

#RA group
symptoms_ra<- colSums(ra[symptom_vars]==1, na.rm=TRUE)/nrow(ra)*100
symptom_df_ra<- data.frame(Symptom=names(symptoms_ra), Count=as.numeric(symptoms_ra))

ggplot(symptom_df_ra, aes(x=Symptom, y = Count)) + geom_col(fill = "purple") + labs(title= "Symptom vs. Percent of RA Patients", y="Percent of Patients") + coord_flip()

symptoms_ra

#explore categorical variables
ggplot(data, aes(x=Gender))+geom_bar(fill="springgreen4", width=0.75)+theme_minimal()
ggplot(data, aes(x = Age)) +geom_histogram(binwidth = 7.5, boundary = 0, fill = "springgreen3", color = "white") + theme_minimal()

#investigate CBC
cbc_vars <- c(
  "WBC_Count",
  "RBC_Count",
  "Hemoglobin",
  "Hematocrit",
  "PLT_Count",
  "MCV",
  "MCH",
  "MCHC",
  "RDW",
  "MPV",
  "Reticulocyte_Count",
  "Neutrophils",
  "Lymphocytes",
  "Monocytes",
  "Eosinophils",
  "Basophils"
)

#boxplots- - CBC: Disease vs. Normal
cbc_data <- data %>%
  mutate(Diagnosis = ifelse(Diagnosis == "Normal", "Normal", "Disease")) %>%
  select(Diagnosis, all_of(cbc_vars))

cbc_long <- cbc_data %>%
  pivot_longer(
    cols = -Diagnosis,
    names_to = "var",
    values_to = "values"
  )

ggplot(cbc_long, aes(x = Diagnosis, y = values, fill = Diagnosis)) +
  geom_boxplot() +
  facet_wrap(~var, scales = "free_y") +
  labs(title = "CBC: Disease vs. Normal")+ theme_minimal()

#investigate outliers
ggplot(cbc_data,aes(x=RBC_Count, fill=Diagnosis))+geom_histogram(bins=50)
ggplot(cbc_data,aes(x=Hematocrit, fill=Diagnosis))+geom_histogram(bins=50)


#symptoms
symptom_vars <- c(
  "Brittle.hair.or.hair.loss",
  "Dizziness",
  "Dry.eyes.and.or.mouth",
  "Fatigue.or.chronic.tiredness",
  "General..unwell..feeling",
  "Joint.pain",
  "Low.grade.fever",
  "Rashes.and.skin.lesions",
  "Stiffness.in.the.joints",
  "Weight.loss"
)

# symptom heat map
symptoms<- colSums(data[symptom_vars]==1, na.rm=TRUE)/nrow(data)*100
symptom_df<- data.frame(Symptom=names(symptoms), Count=as.numeric(symptoms))

ggplot(symptom_df, aes(x = "Symptoms", y = reorder(Symptom, Count),fill = Count)) +
  geom_tile() +
  geom_text(aes(label = paste0(round(Count, 1), "%")), color = "black") + scale_fill_gradient(low = "lavender", high = "purple") +
  theme_minimal() +labs(title = "Symptom Prevalence Heatmap", fill = "Patients (%)")

#number of patients with Normal and symptoms
normal <- data[data$Diagnosis == "Normal", ]
has_symptom <- rowSums(normal[, symptom_vars] == 1, na.rm = TRUE) > 0

sum(has_symptom)

# heat map of RA symptoms
symptoms_ra<- colSums(ra[symptom_vars]==1, na.rm=TRUE)/nrow(ra)*100
symptom_df_ra<- data.frame(Symptom=names(symptoms_ra), Count=as.numeric(symptoms_ra))

ggplot(symptom_df_ra, aes(x = "Symptoms", y = reorder(Symptom, Count),fill = Count)) +
  geom_tile() +
  geom_text(aes(label = paste0(round(Count, 1), "%")), color = "black") + scale_fill_gradient(low = "lavender", high = "purple") +
  theme_minimal() +labs(title = "Symptom Prevalence Heatmap", fill = "Patients (%)")


#assess CBC multicollinearity
library(car)
cbc_data$Diagnosis <- factor(ifelse(cbc_data$Diagnosis == "Normal", "Normal","Disease"))
model <- glm(Diagnosis ~ ., family="binomial",data = cbc_data)
vif(model)

#autoimmune tests - disease group
disease <- dis_vs_norm[dis_vs_norm$Diagnosis == "Disease", ]
binary <- disease[, c(46:79)]

binary_long <- binary %>%
  pivot_longer(cols = everything(), names_to = "test", values_to = "result")

binary_long %>%
  group_by(test) %>% summarise( percent = mean(result == 1, na.rm=TRUE) * 100) %>%
  ggplot(aes(x = reorder(test, percent),
             y = percent)) + geom_col(fill = "slateblue2") +
  coord_flip() +labs(
    title = "Autoimmune Tests for Disease Group", x = "Test", y = "Percent Positive") + theme_minimal()

#autoimmune tests - disease vs. normal
binary <- dis_vs_norm[, 46:79] #select binary tests

dis_vs_norm$positive <- rowSums(binary == 1, na.rm = TRUE)

ggplot(dis_vs_norm, aes(x = positive, fill = Diagnosis)) + geom_bar(position = "dodge") + labs( title = "Number of Positive Autoimmune Tests",x = "Number of Positive Tests", y = "Number of Patients", fill = "Diagnosis") + theme_minimal()





