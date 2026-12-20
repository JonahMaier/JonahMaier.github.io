library(dplyr)
library(tidyr)
library(tidyverse)
library(scales)

data <- read.csv("/Users/jonahmaier/Downloads/museumData.csv")
cleanData <- data[,c(1, 15, 3, 66, 67, 68, 59)]
cleanData$scientificName <- as.factor(cleanData$scientificName)

cleanData2 <- cleanData
names(cleanData2)

cleanData2$individualCount[is.na(cleanData2$individualCount)] <- 1

cleanData3 <- cleanData2

cleanData3$collectionCode <- ifelse(cleanData2$collectionCode == "PLUHERP", "Reptiles and Amphibians",
                                    ifelse(cleanData2$collectionCode == "PLUMAM", "Mammals",
                                           ifelse(cleanData2$collectionCode == "PLUORN", "Birds",
                                                  ifelse(cleanData2$collectionCode == "PLUICH", "Fish",NA))))



cleanData3$NumSpecies <- NA
cleanData3$NumSpecies[cleanData3$collectionCode == "Reptiles and Amphibians"] <- length(unique(cleanData2$scientificName[cleanData3$collectionCode == "Reptiles and Amphibians"]))
cleanData3$NumSpecies[cleanData3$collectionCode == "Fish"] <- length(unique(cleanData2$scientificName[cleanData3$collectionCode == "Fish"]))
cleanData3$NumSpecies[cleanData3$collectionCode == "Mammals"] <- length(unique(cleanData2$scientificName[cleanData3$collectionCode == "Mammals"]))
cleanData3$NumSpecies[cleanData3$collectionCode == "Birds"] <- length(unique(cleanData2$scientificName[cleanData3$collectionCode == "Birds"]))

cleanData5 <- cleanData2

print(level_counts <- with(cleanData5, table(scientificName, collectionCode)))
level_counts_df <- as.data.frame(level_counts)

ggplot(level_counts_df, aes(x = collectionCode, y = scientificName)) +
  geom_bar(stat = "identity", position = "dodge") +
  xlab("Collection Code") +
  ylab("Count") +
  ggtitle("Number of Factor Levels") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


cleanData4 <- cleanData3[,c(7,8,3)]

cleanData4$individualCount[cleanData3$collectionCode == "Reptiles and Amphibians"] <- sum(cleanData3$individualCount[cleanData3$collectionCode == "Reptiles and Amphibians"])
cleanData4$individualCount[cleanData3$collectionCode == "Fish"] <- sum(cleanData3$individualCount[cleanData3$collectionCode == "Fish"])
cleanData4$individualCount[cleanData3$collectionCode == "Birds"] <- sum(cleanData3$individualCount[cleanData3$collectionCode == "Birds"])
cleanData4$individualCount[cleanData3$collectionCode == "Mammals"] <- sum(cleanData3$individualCount[cleanData3$collectionCode == "Mammals"])


dat_long <- cleanData4 %>% gather("Category", "Count", -collectionCode)
dat_long

ggplot(dat_long, aes(x = reorder(collectionCode, -Count), y = Count, fill = Category)) +
  geom_col(position = "dodge") +
  labs(
    title = "Number of Specimens and Species in the PLU Collection", 
    x = "Category", 
    y = "Count") +
  scale_fill_hue(labels = c("Specimen", "Species")) +
  theme_bw()


ggplot(cleanData3, aes(x = reorder(collectionCode, - individualCount),
                            y = individualCount, fill = collectionCode)) +
  geom_bar(stat = "identity") + 
  scale_fill_brewer(palette="Dark2") +
  labs(
    title = "Number of Specimens in the PLU Collection", 
    x = "Type of Specimen", 
    y = "Count") +
  theme_bw() +
  theme(legend.position="none")

ggplot(cleanData3, aes(x = reorder(collectionCode, -NumSpecies), 
                       y = after_stat(cleanData3$NumSpecies / length(as.factor(cleanData3$NumSpecies))), fill = collectionCode)) +
  geom_col() +
  scale_fill_brewer(palette="Dark2") +
  theme_bw() +
  labs(
    title = "Number of Species in the PLU Collection", 
    x = "Type of Species", 
    y = "Count") +
  theme(legend.position="none")

