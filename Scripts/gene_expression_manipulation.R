# Script to manipulate Gene expression data (GSE183947)

#get working directory
getwd()

#set working directory
setwd("C:/Users/DELL/Documents/Practice dplyr GE")

#loading libraries
library(tidyverse)
library(GEOquery)
library(dplyr)

# reading the data ....
fpkm_data <- read.csv("C:/Users/DELL/Downloads/GSE183947_fpkm.csv")
View(fpkm_data)
dim(fpkm_data)
head(fpkm_data)

#get metadata
gse <- getGEO(GEO = "GSE183947",GSEMatrix = TRUE)
View(gse)
metadata <- pData(phenoData(gse[[1]]))
head(metadata)


#selecting,renaming and modifying metadata

metadata.modified <- metadata %>%
  select(1,10,11,17) %>%
  rename(tissue = characteristics_ch1) %>%
  rename(metastasis = characteristics_ch1.1) %>%
  mutate(tissue = gsub("tissue:", "", tissue)) %>%
  mutate(metastasis = gsub("metastasis:", "", metastasis))
  
#looking at gene expression data....
head(fpkm_data)
dim(fpkm_data)

# reshaping data from wide to long...
dat.long <- fpkm_data %>%
  rename(gene = X) %>%
  gather(key = 'samples', value = 'FPKM', -gene)

head(dat.long)
  
#join dataframes = dat.long + metadata.modified....

dat.long <- dat.long %>%
  left_join(.,metadata.modified, by = c("samples" ="description")) 
  
#explore gene expression data...
#filter,group_by,summarize and arrange

 dat.long %>%
  filter(gene == 'BRCA1' | gene == 'BRCA2') %>%
  group_by(gene,tissue) %>%
   summarize(mean_FPKM = mean(FPKM),
             median_FPKM = median(FPKM)) %>%
   arrange(-mean_FPKM)

  
  
  
  
