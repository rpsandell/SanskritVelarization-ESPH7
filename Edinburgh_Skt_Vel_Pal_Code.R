
# Code for generating visualizations and logistic regression models for: 
# "When Opacified Allophony Creates Variable Derived Environment Effects: Velar-Palatal Alternations in Sanskrit"
# at Ediburgh Symposium on Historical Phonology 7

# Set working directory
setwd("~/Documents/Dropbox/RyanTex/Abstractness_Vedic_Palatalization/Edinburgh/Liu_Velar_Palatal_Alternations/excel data")
# Load packages
library(tidyverse) # for dplyr functions, ggplot2, etc.
library(arm) # for bayesglm()
library(readxl) # for read_excel

# Read in data prepared by Hang Liu
pal_vel_data <- read_excel("data4r.xlsx")
# Count of number of word types in the data
nrow(pal_vel_data)
# Convert the column Outcome to a factor
#pal_vel_data_factors <- pal_vel_data %>% mutate_at(c("Outcome"), funs(str_replace(., "0", "Velar")))
#pal_vel_data_factors <- pal_vel_data_factors %>% mutate_at(c("Outcome"), funs(str_replace(., "1", "Palatal")))
pal_vel_data_factors$Outcome <- as.factor(pal_vel_data_factors$Outcome)

#Visualize the overall distribution of root-final palatals and velars in the data
ggplot(data = pal_vel_data_factors, aes(x=Outcome, fill=Outcome)) + geom_bar()

root_counts <- pal_vel_data %>% count(Root)
# Count number of distinct roots
nrow(root_counts)

suffix_counts <- pal_vel_data %>% count(Suffix)
# Count number of distinct suffixes
nrow(suffix_counts)

# Read in tables of palatal and velar proportions for roots and suffixes separately
root_df   <- read.table("counts_root.txt",   header=TRUE, sep="\t", stringsAsFactors=FALSE)
suffix_df <- read.table("counts_suffix.txt", header=TRUE, sep="\t", stringsAsFactors=FALSE)

# Generate new columns of total counts and proportions for the root_df and suffix_df dataframes
root_df <- root_df %>% mutate(SUM = p + v)
suffix_df <- suffix_df %>% mutate(SUM = p + v)

# Add proportion velar/palatal to root_df and suffix df
root_df <- root_df %>% mutate(Prop_Palatal = p/SUM)
root_df <- root_df %>% mutate(Prop_Velar = v/SUM)
suffix_df <- suffix_df %>% mutate(Prop_Palatal = p/SUM)
suffix_df<- suffix_df %>% mutate(Prop_Velar = v/SUM)



## 6. Role of Final Segment

# Add column for root-final segment in the full word-types data
  # Representation of root-final segments among the word types
  final_root_seg_types <- rep(0, times=697) # Create vector to be populated
  final_c <- grep("c[\\?!]?$", pal_vel_data_factors$Root)
  final_root_seg_types[final_c] <- "c"
  # [12] included to cover bhuj1 and bhuj2
  final_j <- grep("j[\\?!]?[12]?$", pal_vel_data_factors$Root)
  final_root_seg_types[final_j] <- "j" # Roots with "j" will need to manually be corrected to /j1/ and /j2/
  final_k <- grep("k[\\?!]?$", pal_vel_data_factors$Root)
  final_root_seg_types[final_k] <- "k"
  final_ch <- grep("ch[\\?!]?$", pal_vel_data_factors$Root)
  final_root_seg_types[final_ch] <- "ch"
  final_jh <- grep("jh[\\?!]?$", pal_vel_data_factors$Root)
  final_root_seg_types[final_jh] <- "jh"
  final_g <- grep("g[\\?!]?$", pal_vel_data_factors$Root)
  final_root_seg_types[final_g] <- "g"
  # to cover yach<yam
  yach_yam <- grep("yam$", pal_vel_data_factors$Root)
  final_root_seg_types[yach_yam] <- "ch"
  pal_vel_data_factors <- cbind(pal_vel_data_factors, final_root_seg_types)

  # Frequencies of root-final segments (by word-type) before splitting /j/ into /j1/, /j2/, /and /j/
  table(final_root_seg_types)

  # Add in /j2/ and /j1/ based on etymological data
  Root_final_seg_2 <- final_root_seg_types
  pal_vel_data_factors <- cbind(pal_vel_data_factors, Root_final_seg_2)
  #j2 is original palato-velar
  j2_roots <- c("khaJj","raj,raJj", "aj", "Rj/RJj/arj", "Rj", "paj", "bhiSaj", "bhRjj", "yaj", "rAj", "vaj", "sRj", "bhrAj", "mRj")
  for(i in 1:length(j2_roots)){
    current_root <- j2_roots[i]
    pal_vel_data_factors <- pal_vel_data_factors %>% mutate(Root_final_seg_2 = replace(Root_final_seg_2, Root == current_root, "j2"))
  }
  #j1 is an original plain velar
  j1_roots <- c("ej/Ij", "tarj", "bhuj1", "majj", "vij", "vRj", "vraj", "sphUrj", "tij", "tuj", "tyaj", "nij", "bhaj", "bhaJj", "bhuj2", "yuj", 
                "ruj", "svaj,svaJj", "aJj", "saj,saJj", "ubj?")
  for(i in 1:length(j1_roots)){
    current_root <- j1_roots[i]
    pal_vel_data_factors <- pal_vel_data_factors %>% mutate(Root_final_seg_2 = replace(Root_final_seg_2, Root == current_root, "j1"))
  }
  
# Generate visualization of Proportion of Outcomes by Final Segment
  x_labs_w_freq <- c("c (264)", "ch (24)", "g (4)", "j (40)", "j1 (196)", "j2 (149)", "jh (3)", "k (17)")
  ggplot(data = pal_vel_data_factors, aes(x=Root_final_seg_2, fill=Outcome)) + geom_bar(position = "fill") + xlab("Final Segment (Frequency)") +
    ylab("Proportion") + ggtitle("Proportion of Outcomes by Final Segment") + scale_x_discrete(labels = x_labs_w_freq)
  #+ geom_text(
  #aes(label = scales::percent(after_stat(..count..)/sum(after_stat(..count..)) ) ),
  #stat="count", position = "fill", 
  #size = 5
  #)

# Generate 2x2 table of distribution /c, j1/ vs. /j2/ = (5)
  pal_vel_data_factors %>% filter(Root_final_seg_2 == "c") %>% count(Outcome) # 192 palatal, 72 velar
  pal_vel_data_factors %>% filter(Root_final_seg_2 == "j1") %>% count(Outcome) # 145 palatal, 51 velar
  pal_vel_data_factors %>% filter(Root_Final_Seg_2 == "j2") %>% count(Outcome) # 133 palatal, 16 velar

velar_palatal_2x2_matrix <- matrix(c(123, 337, 16, 133), nrow=2, byrow=T)

# chi-squared test and associated statistics on (5)
chisq.test(velar_palatal_2x2_matrix)
fisher.test(velar_palatal_2x2_matrix) # for odds ratio
# Cramér's V: for df =1, is equivalent to chi-squared statistic divided by N
15.462/609 # very weak effect size --> significance mostly derives from sample size, not 

## 7. Role of word formation suffix

# Count number of distinct suffix types
nrow(suffix_counts)

# Manually observe the labels of the distinct suffix types and count the members of the -a- group
  # Code here with the relevant RegEx
unique(pal_vel_data_factors$Suffix)

# Proportion of suffixes with count > 2 without any velar outcomes

  # Number of palatal-only suffixes
  suffix_df %>% count(Prop_Palatal == 1) # 59/102 (57.8%)
  suffix_df %>% filter(SUM > 1) %>% count(Prop_Palatal == 1) # 27/59 (45.7%)
  
# Median and mean prop(velar) of suffixes with count > 1 
  
  suffix_df %>% filter(SUM > 1) %>% summary(Prop_Palatal)
  # Median 0.06667, mean .27063
  
# Proportion of suffix types with velar outcome well above the median (prop(velar) > 0.15)
  
  suffix_df %>% filter(SUM > 1) %>% count(Prop_Velar >= 0.15) 

# List most suffixes by frequency
  pal_vel_data_factors %>% count(Suffix, sort = TRUE)
  
# Generate column of suffixes with combined -a- suffixes for pal_vel_data_factors

  # Vector of most-frequent suffixes except -a-  
  frequent_suffixes <- c("ana", "ya", "ROOT", "aka", "in", "i", "as", "anIya", "ra")
  # dataframe including only those 9 suffixes
  pal_vel_freq_suffixes <- pal_vel_data_factors %>% filter(Suffix %in% frequent_suffixes)
  # Generate pal_vel_data_factors_a here
  forms_suffix_a <- grep("-a($|\\(|/$)", pal_vel_data_factors$Suffix)
  pal_vel_data_factors_a <- pal_vel_data_factors[forms_suffix_a, ]
  # Create temporary dataframe with single suffix "a" replacing the more specific suffixes
  pal_vel_data_factors_a_copy <- pal_vel_data_factors_a
  pal_vel_data_factors_a_copy$Suffix <- rep("a", times=119)
  # Create a dataframe with the 10 most frequent suffixes
  pal_vel_freq_suffixes_full <- rbind(pal_vel_data_factors_a_copy, pal_vel_freq_suffixes)
  # Number of word types represented by the 10 most frequent suffixes
  nrow(pal_vel_freq_suffixes_full)

# Generate visualization of Proportion of Outcomes by Suffix
freq_suffix_x_lab <- c("a (119)", "aka (39)", "ana (83)", "anīya (21)", "as (23)", "i (36)", "in (38)", "ra (15)", "RT (44)", "ya (56)")
ggplot(data = pal_vel_freq_suffixes_full, aes(x=Suffix, fill=Outcome)) + geom_bar(position = "fill") + xlab("Suffix (Frequency)") +
  ylab("Proportion") + ggtitle("Proportion of Outcomes by Suffix") + scale_x_discrete(labels = freq_suffix_x_lab)

## 8. Modeling I

# Generate further column with the suffix-initial segment
  # Use the dataframe with a-initial suffixes to identify a-initial suffixes
pal_vel_data_factors_Suffix <- as.character(pal_vel_data_factors$Suffix)
for(i in 1:length(pal_vel_data_factors_Suffix)){
  if(pal_vel_data_factors_Suffix[i] %in% unique(pal_vel_data_factors_a$Suffix)){
    pal_vel_data_factors_Suffix[i] <- "a"
  }
}
  # Replace any and all elements in the suffix coding that precede or follow the root-initial segment
pal_vel_data_factors_Suffix <- gsub("[FZL]G-", "", pal_vel_data_factors_Suffix)
pal_vel_data_factors_Suffix <- gsub("[\\(\\)\\*/]", "", pal_vel_data_factors_Suffix)
pal_vel_data_factors_Suffix <- gsub("Des.redup-", "", pal_vel_data_factors_Suffix)
pal_vel_data_factors_Suffix <- gsub("ROOT", "∅", pal_vel_data_factors_Suffix) # Replace "ROOT" with null set
Suffix_Initial_Seg <- gsub("(.).+$", "\\1", pal_vel_data_factors_Suffix)
pal_vel_data_factors <- cbind(pal_vel_data_factors, Suffix_Initial_Seg)
colnames(pal_vel_data_factors) <- c("Form", "Outcome", "Root", "Suffix", "Root_Final_Seg", "Root_Final_Seg_2", "Suffix_Initial_Seg")

# Observe strong correlations between Suffix and Suffix_Initial_Seg
  # /r/
  pal_vel_data_factors %>% filter(Suffix_Initial_Seg == "r") %>% count(Suffix, sort=TRUE)
  # /y/
  pal_vel_data_factors %>% filter(Suffix_Initial_Seg == "y") %>% count(Suffix, sort=TRUE)
  
## 9. Modeling II: Results

# Set independent variables to factors
pal_vel_data_factors$Suffix <- as.factor(pal_vel_data_factors$Suffix)
pal_vel_data_factors$Root <- as.factor(pal_vel_data_factors$Root)
pal_vel_data_factors$Root_Final_Seg_2 <- as.factor(pal_vel_data_factors$Root_Final_Seg_2)
pal_vel_data_factors$Suffix_Initial_Seg <- as.factor(pal_vel_data_factors$Suffix_Initial_Seg)

# Set reference levels
pal_vel_data_factors <- within(pal_vel_data_factors, Root_final_seg_2 <- relevel(Root_Final_Seg_2, ref = "j1") )
pal_vel_data_factors <- within(pal_vel_data_factors, Suffix <- relevel(Suffix, ref = "ita") )
pal_vel_data_factors <- within(pal_vel_data_factors, Root <- relevel(Root, ref = "kharj") )
# Reference level for Suffix_Initial_Seg left as "a".

# Generate Models A through H
  # Model A
UR_final_seg_model <- bayesglm(as.factor(Outcome) ~ 1 + Root_Final_Seg_2, family=binomial, data=pal_vel_data_factors)
  # Model B
Suffix_initial_seg_model <- bayesglm(as.factor(Outcome) ~ 1 + Suffix_Initial_Seg, family=binomial, data=pal_vel_data_factors)
  # Model C
Root_model <- bayesglm(as.factor(Outcome) ~ 1 + Root, family=binomial, data=pal_vel_data_factors)
  # Model D
Suffix_model <- bayesglm(as.factor(Outcome) ~ 1 + Suffix, family=binomial, data=pal_vel_data_factors)
  # Model E
full_model <- bayesglm(as.factor(Outcome) ~ 1 + Root_Final_Seg_2 + Suffix_Initial_Seg + Root + Suffix, family=binomial, data=pal_vel_data_factors)
  # Model F
three_pred_model <- bayesglm(as.factor(Outcome) ~ 1 + Root_Final_Seg_2 + Root + Suffix, family=binomial, data=pal_vel_data_factors)
  # Model G
two_pred_model_Phon <- bayesglm(as.factor(Outcome) ~ 1 + Root_Final_Seg_2 + Suffix, family=binomial, data=pal_vel_data_factors)
  # Model H
two_pred_model_Morph <- bayesglm(as.factor(Outcome) ~ 1 + Root + Suffix, family=binomial, data=pal_vel_data_factors) ##

# Assemble tables of AIC and other model fit statistics
aic_results <- c(UR_final_seg_model$aic, Suffix_initial_seg_model$aic, Root_model$aic, Suffix_model$aic, full_model$aic, three_pred_model$aic, two_pred_model_Phon$aic, two_pred_model_Morph$aic)
residual_deviance_results <- c(UR_final_seg_model$deviance, Suffix_initial_seg_model$deviance, Root_model$deviance, Suffix_model$deviance, full_model$deviance, three_pred_model$deviance, two_pred_model_Phon$deviance, two_pred_model_Morph$deviance)
null_deviance_results <- c(UR_final_seg_model$null.deviance, Suffix_initial_seg_model$null.deviance, Root_model$null.deviance, Suffix_model$null.deviance, full_model$null.deviance, three_pred_model$null.deviance, two_pred_model_Phon$null.deviance, two_pred_model_Morph$null.deviance)
chisq_deviance_values <- null_deviance_results - residual_deviance_results
df_values <- 696-c(UR_final_seg_model$df.residual, Suffix_initial_seg_model$df.residual, Root_model$df.residual, Suffix_model$df.residual, full_model$df.residual, three_pred_model$df.residual, two_pred_model_Phon$df.residual, two_pred_model_Morph$df.residual )
chisq_test_p_values <- c(1-pchisq(chisq_deviance_values[1], df_values[1]), 
                         1-pchisq(chisq_deviance_values[2], df_values[2]),
                         1-pchisq(chisq_deviance_values[3], df_values[3]),
                         1-pchisq(chisq_deviance_values[4], df_values[4]),
                         1-pchisq(chisq_deviance_values[5], df_values[5]),
                         1-pchisq(chisq_deviance_values[6], df_values[6]),
                         1-pchisq(chisq_deviance_values[7], df_values[7]),
                         1-pchisq(chisq_deviance_values[8], df_values[8]))

model_fit_stats_df <- data.frame(aic_results, residual_deviance_results, null_deviance_results, chisq_deviance_values,
                                 df_values, chisq_test_p_values)
rownames(model_fit_stats_df) <- c("A", "B", "C", "D", "E", "F", "G", "H")

## 10. Phonological analysis

# Cases of /j2/ with velar outcomes
pal_vel_data_factors %>% filter(Root_Final_Seg_2 == "j2") %>% filter(Outcome == "Velar") 
  # Distinct roots involved
pal_vel_data_factors %>% filter(Root_Final_Seg_2 == "j2") %>% filter(Outcome == "Velar") %>% count(Root)

## 11. Phonological Change
mod_G_velar_pref <- which(two_pred_model_Phon$coefficients > 0)
mod_G_velar_pref
length(mod_G_velar_pref) # two are final segment factors; thus 34 suffix factors
# Assuming that -(i)ya- and -in- are mostly "secondary" and therefore non-palatalizing
# the suffixes FG-ivA/Ms, FG-a/lA, and SuffixI should contain a historical */i/ or */e/ that conditioned palatalization
31/34







