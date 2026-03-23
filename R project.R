# Install packages (run once)
install.packages(c("ggplot2","dplyr","corrplot"))

# Load libraries
library(ggplot2)
library(dplyr)
library(corrplot)

# Load Dataset

data <- read.csv("pica eating disorder.csv")

# Check column names
colnames(data)

# Rename columns for easier use
colnames(data)[1] <- "Country"
colnames(data)[2] <- "Code"
colnames(data)[3] <- "Year"
colnames(data)[4] <- "Anorexia_Cases"
colnames(data)[5] <- "Bulimia_Cases"

# Remove missing values
data <- na.omit(data)

# View dataset structure
str(data)
summary(data)
head(data)

# Basic Statistics

summary(data$Anorexia_Cases)
summary(data$Bulimia_Cases)

mean(data$Anorexia_Cases)
mean(data$Bulimia_Cases)

sd(data$Anorexia_Cases)
sd(data$Bulimia_Cases)

# Trend Analysis Over Years

yearly_cases <- data %>%
  group_by(Year) %>%
  summarise(
    Total_Anorexia = sum(Anorexia_Cases),
    Total_Bulimia = sum(Bulimia_Cases)
  )

# Line Graph
ggplot(yearly_cases, aes(x=Year)) +
  geom_line(aes(y=Total_Anorexia, color="Anorexia")) +
  geom_line(aes(y=Total_Bulimia, color="Bulimia")) +
  labs(title="Eating Disorder Cases Over Years",
       y="Total Cases")

# Top Countries with Highest Cases

country_cases <- data %>%
  group_by(Country) %>%
  summarise(
    Total_Anorexia = sum(Anorexia_Cases),
    Total_Bulimia = sum(Bulimia_Cases)
  ) %>%
  arrange(desc(Total_Anorexia)) %>%
  head(10)

# Bar Chart
ggplot(country_cases,
       aes(x=reorder(Country,Total_Anorexia),
           y=Total_Anorexia)) +
  geom_bar(stat="identity", fill="steelblue") +
  coord_flip() +
  labs(title="Top Countries with Highest Anorexia Cases")

# Histogram of Cases

ggplot(data, aes(x=Anorexia_Cases)) +
  geom_histogram(fill="orange", bins=30) +
  labs(title="Distribution of Anorexia Cases")

ggplot(data, aes(x=Bulimia_Cases)) +
  geom_histogram(fill="purple", bins=30) +
  labs(title="Distribution of Bulimia Cases")

# Correlation Analysis

numeric_data <- data %>%
  select(Anorexia_Cases, Bulimia_Cases)

cor_matrix <- cor(numeric_data)

corrplot(cor_matrix, method="color")

# Linear Regression Model

model1 <- lm(Anorexia_Cases ~ Year, data=data)
summary(model1)

model2 <- lm(Bulimia_Cases ~ Year, data=data)
summary(model2)

# Save Processed Dataset

write.csv(data,"processed_eating_disorder_data.csv",row.names=FALSE)

