load("titanic_train.RDATA")
head(titanic.train)
attach(titanic.train)
library(ggplot2)

# 1. UNIVARIATE ANALYSIS

# Analysis of Survival

su = table(Survived)
prop.table(su)
ggplot(titanic.train, aes(x = factor(Survived, levels = c(0, 1), labels = c("No", "Yes")))) +
  geom_bar(fill = "skyblue", 
           color = "black") +
  labs(title = "Bar Chart of Survival",
       x = "Survival", y = "Count") +
  theme_minimal()

# Analysis of Ticket Class

p = table(Pclass)
prop.table(p)
ggplot(titanic.train, aes(x = factor(Pclass, levels = c(1, 2, 3), labels = c("1st", "2nd", "3rd")))) +
  geom_bar(fill = "blue",
           color = "black") +
  labs(title = "Bar Chart of Ticket Class",
       x = "Ticket Class", y = "Count") +
  theme_minimal()

# Analysis of Sex

se = table(Sex)
prop.table(se)
ggplot(titanic.train, aes(x = factor(Sex, levels = c("female", "male"), labels = c("Females", "Males")))) +
  geom_bar(data = titanic.train[titanic.train$Sex == "female", ],
           fill = "pink",
           color = "black") +
  geom_bar(data = titanic.train[titanic.train$Sex == "male", ],
           fill = "blue",
           color = "black") +
  labs(title = "Bar Chart of Sex",
       x = "Sex", y = "Count") +
  theme_minimal()

# Analysis of Age

summary(Age)
r = round(sqrt(nrow(titanic.train)))
ggplot(titanic.train, aes(x = Age)) +
  geom_histogram(bins = r, fill = "skyblue",
                 color = "black") +
  labs(title = "Histogram of Age",
       x = "Age", y = "Count") +
  theme_minimal()
ggplot(titanic.train, aes(x = Age)) +
  geom_histogram(bins = r, fill = "skyblue",
                 color = "black",
                 aes(y = ..density..)) +
  labs(title = "Histogram of Age",y = "Density") +
  theme_minimal()
ggplot(titanic.train, aes(x = Age)) +
  geom_boxplot(fill = "skyblue", color = "darkblue") +
  labs(title = "Boxplot of Age", x = "Age") +
  theme_minimal()

# Analysis of Number of Siblings or Spouses Aboard the Titanic

summary(SibSp)
ggplot(titanic.train, aes(x = SibSp)) +
  geom_histogram(binwidth = 1, fill = "blue",
                 color = "black") +
  labs(title = "Histogram of Number of Siblings or Spouses Aboard the Titanic",
       x = "Number of Siblings or Spouses Aboard the Titanic", y = "Count") +
  theme_minimal()
ggplot(titanic.train, aes(x = SibSp)) +
  geom_histogram(binwidth = 1, fill = "blue",
                 color = "black",
                 aes(y = ..density..)) +
  labs(title = "Histogram of Number of Siblings or Spouses Aboard the Titanic",
       x = "Number of Siblings or Spouses Aboard the Titanic", y = "Count") +
  theme_minimal()
ggplot(titanic.train, aes(x = SibSp)) +
  geom_boxplot(fill = "blue", color = "darkblue") +
  labs(title = "Boxplot of Number of Siblings or Spouses Aboard the Titanic", x = "Number of Siblings or Spouses Aboard the Titanic") +
  theme_minimal()

# Analysis of Number of Parents or Children Aboard the Titanic

summary(Parch)
ggplot(titanic.train, aes(x = Parch)) +
  geom_histogram(binwidth = 1, fill = "green",
                 color = "black") +
  labs(title = "Histogram of Number of Parents or Children Aboard the Titanic",
       x = "Number of Parents or Children Aboard the Titanic", y = "Count") +
  theme_minimal()
ggplot(titanic.train, aes(x = Parch)) +
  geom_histogram(binwidth = 1, fill = "green",
                 color = "black",
                 aes(y = ..density..)) +
  labs(title = "Histogram of Number of Parents or Children Aboard the Titanic",
       x = "Number of Parents or Children Aboard the Titanic", y = "Count") +
  theme_minimal()
ggplot(titanic.train, aes(x = Parch)) +
  geom_boxplot(fill = "green", color = "darkblue") +
  labs(title = "Boxplot of Number of Parents or Children Aboard the Titanic", x = "Number of Parents or Children Aboard the Titanic") +
  theme_minimal()

# Analysis of Ticket Number

t = table(Ticket)
prop.table(t)

# Analysis of Passenger Fare

summary(Fare)
ggplot(titanic.train, aes(x = Fare)) +
  geom_histogram(bins = r, fill = "orange",
                 color = "black") +
  labs(title = "Histogram of Passenger Fare",
       x = "Passenger Fare", y = "Count") +
  theme_minimal()
ggplot(titanic.train, aes(x = Fare)) +
  geom_histogram(bins = r, fill = "orange",
                 color = "black",
                 aes(y = ..density..)) +
  labs(title = "Histogram of Passenger Fare",
       x = "Passenger Fare", y = "Density") +
  theme_minimal()
ggplot(titanic.train, aes(x = Fare)) +
  geom_boxplot(fill = "orange", color = "darkblue") +
  labs(title = "Boxplot of Fare", x = "Fare") +
  theme_minimal()

# Analysis of Cabin Number

c = table(Cabin)
prop.table(c)

# Analysis of Port of Embarkation

e = table(Embarked)
prop.table(e)
Embarked = droplevels(Embarked)
ggplot(titanic.train, aes(x = factor(Embarked, levels = c("C", "Q", "S"), labels = c("Cherbourg", "Queenstown", "Southampton")))) +
  geom_bar(fill = "orange",
           color = "black") +
  labs(title = "Bar Chart of Port of Embarkation",
       x = "Port of Embarkation", y = "Count") +
  theme_minimal()

detach(titanic.train)

# 2. BIVARIATE ANALYSIS

# Scatterplot Fare/Age/Survived

df = titanic.train
library(ggplot2)

ggplot(df, aes(Fare, Age, color = factor(Survived))) +
  geom_point(aes(color = Survived), alpha = 0.5) +
  geom_smooth(aes(color = Survived), method = "lm", se = F) +
  theme_minimal() +
  scale_color_manual(values = c("0" = "red", "1" = "darkgreen"), labels = c("No", "Yes")) +
  labs(title = "Scatter Plot of Fare and Age by Survival", color  = "Survived")

summary(df$Fare)

# Scatterplot Fare/Total Number of Family Members

df$FamMem = df$SibSp+df$Parch
ggplot(titanic.train) +
  geom_bar(aes(x = SibSp, y= after_stat(count)), fill = "blue", color = "black") +
  geom_bar(aes(x = Parch, y= -after_stat(count)), fill = "orange", color = "black") +
  theme_minimal() +
  labs(title = "Bar Plot of Parents and Children and Siblings and Spouses", x = "Relatives Aboard", y = "Parents and Children/Siblings and Spouses (Count)")

ggplot(df, aes(Fare, FamMem)) +
  geom_jitter(alpha = 0.5) +
  geom_smooth(method = "lm", se = F, color = "grey") +
  theme_minimal() +
  labs(title = "Jitter Scatter Plot of Fare and Family Members", y = "Total Number of Family Members")

cor(df$FamMem, df$Fare)
mean(df$Fare[df$FamMem == 0])
mean(df$Fare[df$FamMem > 0])
mean(as.numeric(as.character(df$Pclass[df$FamMem == 0])))
mean(as.numeric(as.character(df$Pclass[df$FamMem > 0])))

# Histogram Fare/Survived

b = round(sqrt(nrow(df)))

ggplot(df, aes(Fare, Survived, fill = factor(Survived))) +
  geom_histogram(data = df[df$Survived == "1", ], aes(y = after_stat(density)), bins = b, color = "black") +
  geom_histogram(data = df[df$Survived == "0", ], aes(y = -after_stat(density)), bins = b, color = "black") +
  theme_minimal() +
  scale_fill_manual(values = c("0" = "red", "1" = "darkgreen"), labels = c("Yes", "No")) +
  labs(title = "Histogram of Fare by Survival", y = "Density", fill = "Survived")

cor(df$Fare, as.numeric(as.character(df$Pclass)), method = "spearman")

# Histogram Age/Survived/Sex/Pclass

library(dplyr)
df = df %>%
  mutate(Sex = factor(Sex, levels = c("female", "male"), labels = c("Female", "Male")),
         Pclass = factor(Pclass, levels = c(1, 2, 3), labels = c("First Class", "Second Class", "Third Class")))

ggplot(df, aes(Age, Survived, fill = factor(Survived))) +
  geom_histogram(data = df[df$Survived == "1", ], aes(y = after_stat(count)), bins = b, color = "black") +
  geom_histogram(data = df[df$Survived == "0", ], aes(y = -after_stat(count)), bins = b, color = "black") +
  facet_wrap(Sex~Pclass) +
  theme_minimal() +
  scale_fill_manual(values = c("0" = "red", "1" = "darkgreen"), labels = c("Yes", "No")) +
  labs(title = "Histograms of Age by Survival for People of Same Sex and Ticket Class", y = "Frequency", fill = "Survived")

df = titanic.train
cor_results = df %>%
  group_by(as.numeric(Sex), as.numeric(as.character(Pclass))) %>%
  summarise(correlation = cor(Age, as.numeric(as.character(Survived)), use = "complete.obs")) %>%
  ungroup()

# Boxplot Family Structure Ratio/Survived

df = titanic.train
df$FamStrRat = df$SibSp/df$Parch
df$FamStrRat[is.infinite(df$FamStrRat)] = NA
sum(is.na(df$FamStrRat))/nrow(df)*100
qqnorm(df$FamStrRat)
qqline(df$FamStrRat)
df = df[!is.na(df$FamStrRat), ]

ggplot(df, aes(FamStrRat, fill = factor(Survived))) +
  geom_boxplot() +
  theme_minimal() +
  theme(axis.ticks.y=element_blank(), axis.text.y=element_blank()) +
  scale_fill_manual(values = c("0" = "red", "1" = "darkgreen"), labels = c("No", "Yes")) +
  labs(title = "Box Plot of Family Structure Ratio by Survival", x = "Family Structure Ratio", fill = "Survived")

# Boxplot Parch/Sex/Survived

df = titanic.train
df = df %>%
  mutate(Sex = factor(Sex, levels = c("female", "male"), labels = c("Female", "Male")))

ggplot(df, aes(Sex, Parch, fill = factor(Survived))) +
  geom_boxplot() +
  theme_minimal() +
  scale_fill_manual(values = c("0" = "red", "1" = "darkgreen"), labels = c("No", "Yes")) +
  labs(title = "Box Plot of Parents and Children Aboard by Sex and Survival", y = "Parents and Children Aboard", fill = "Survived")

df = titanic.train
df = df %>%
  mutate(Survived = factor(Survived, levels = c("0", "1"), labels = c("No", "Yes")))

ggplot(df, aes(Survived, Parch, fill = Sex)) +
  geom_boxplot() +
  theme_minimal() +
  scale_fill_manual(values = c("female" = "pink", "male" = "blue"), labels = c("Female", "Male")) +
  labs(title = "Box Plot of Parents and Children Aboard by Survival and Sex", y = "Parents and Children Aboard", fill = "Sex")

# Barchart Survived/Sex/Cabin Possession

df = titanic.train
df$CabPoss = rep(0, nrow(df))
df$CabPoss[df$Cabin != ""] = 1
df$CabPoss = factor(df$CabPoss, levels = c(0, 1), labels = c("No", "Yes"))
df = df %>%
  mutate(Sex = factor(Sex, levels = c("female", "male"), labels = c("Female", "Male")))
df = df %>%
  mutate(CabPoss = factor(CabPoss, levels = c("No", "Yes"), labels = c("No Cabin", "Cabin")))

ggplot(df, aes(x = CabPoss, fill = factor(Survived))) +
  geom_bar(color = "black") +
  facet_wrap(.~Sex) +
  geom_text(stat = "count", aes(label=after_stat(count)), position=position_stack(0.5)) +
  theme_minimal() +
  scale_fill_manual(values = c("0" = "red", "1" = "darkgreen"), labels = c("Not Survived", "Survived")) +
  labs(title = "Bar Chart of Cabin Possession by Sex and Survival", x = "Cabin Possession", y = "Frequency", fill = "Survived")

112/(57+112)
69/(5+69)
42/(304+42)
33/(46+33)
cor(as.numeric(df$CabPoss), as.numeric(df$Sex))
cor(df$Age, as.numeric(df$CabPoss))
cor(df$Fare, as.numeric(df$CabPoss))

# Barchart Survived/Pclass/Sex

df = titanic.train
df = df %>%
  mutate(Survived = factor(Survived, levels = c("0", "1"), labels = c("No", "Yes")),
         Pclass = factor(Pclass, levels = c(1, 2, 3), labels = c("First Class", "Second Class", "Third Class")))

ggplot(df, aes(x = Survived, fill = Sex)) +
  geom_bar(position = "fill", color = "black") +
  facet_wrap(.~Pclass) +
  theme_minimal() +
  scale_fill_manual(values = c("female" = "pink", "male" = "blue"), labels = c("Female", "Male")) +
  labs(title = "Bar Chart of Survival by Sex and Ticket Class", y = "")

df = titanic.train
mean(as.numeric(df$Sex)[df$Pclass == "1"])
mean(as.numeric(df$Sex)[df$Pclass == "2"])
mean(as.numeric(df$Sex)[df$Pclass == "3"])
mean(as.numeric(as.character(df$Survived)[df$Pclass == "1"]))
mean(as.numeric(as.character(df$Survived)[df$Pclass == "2"]))
mean(as.numeric(as.character(df$Survived)[df$Pclass == "3"]))

# Density Plot Age/Embarkation Group

df = titanic.train
df$EmbGroup = ifelse(df$Embarked == "S", "UK (Southampton)", "Outside UK")

ggplot(df, aes(x = Age, fill = factor(EmbGroup))) +
  geom_density(alpha = 0.5) +
  theme_minimal() +
  scale_fill_manual(values = c("Outside UK" = "gray", "UK (Southampton)" = "royalblue")) +
  labs(title = "Density Plot of Age by Embarkation Group", y = "Density", fill = "Embarkation Group")

df$FamMem = df$SibSp+df$Parch  
sum(df$FamMem[df$EmbGroup == "Outside UK"] == 0)/sum(df$FamMem == 0)
sum(df$EmbGroup == "Outside UK")/nrow(df)
df$AgeClasses = cut(df$Age, breaks = c(0, 18, 30, 50, 100), labels = c("Minor", "Young Adult", "Adult", "Senior"))
sum(df$AgeClasses[df$EmbGroup == "Outside UK"] == "Young Adult")/sum(df$AgeClasses == "Young Adult")
sum(df$Survived[df$EmbGroup == "Outside UK"] == "0")/sum(df$Survived == "0")

# Line Plot of Fare/Age Class

df = titanic.train
df$AgeClasses = cut(df$Age, breaks = c(0, 18, 30, 50, 100), labels = c("Minor", "Young Adult", "Adult", "Senior"))
average_fare_by_age_class = aggregate(Fare ~ AgeClasses, data = df, 
                                       FUN = function(x) c(mean = mean(x, na.rm = TRUE), 
                                                           se = sd(x, na.rm = TRUE) / sqrt(length(na.omit(x)))))
average_fare_by_age_class = do.call(data.frame, average_fare_by_age_class)
colnames(average_fare_by_age_class) = c("AgeClasses", "Fare", "SE")

ggplot(average_fare_by_age_class, aes(x = AgeClasses, y = Fare)) +
  geom_line(group = 1, size = 1) +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = Fare - SE, ymax = Fare + SE), width = 0.2) +
  labs(title = "Line Plot of Average Fare by Age Class with Error Intervals",
       x = "Age Class",
       y = "Average Fare") +
  theme_minimal()

df$FamMem = df$SibSp+df$Parch
df$FamStrRat = df$SibSp/df$Parch
df$FamStrRat[is.infinite(df$FamStrRat)] = NA
df$CabPoss = rep(0, nrow(df))
df$CabPoss[df$Cabin != ""] = 1
df$CabPoss = factor(df$CabPoss, levels = c(0, 1), labels = c("No", "Yes"))
df$EmbGroup = ifelse(df$Embarked == "S", "UK (Southampton)", "Outside UK")
new_df = df
new_df[] = lapply(df, function(x) if(is.numeric(x)) x else as.numeric(as.factor(x)))
cor(new_df)
library(GGally)
ggcorr(new_df, label = T)
cor(new_df$Pclass, new_df$CabPoss, method = "spearman")

df = df %>%
  mutate(Pclass = factor(Pclass, levels = c(1, 2, 3), labels = c("First Class", "Second Class", "Third Class")))
df = df %>%
  mutate(CabPoss = factor(CabPoss, levels = c("No", "Yes"), labels = c("No Cabin", "Cabin")))
pc = table(df$Pclass, df$CabPoss)
prop.table(pc)
sum(prop.table(pc))
apc = addmargins(pc)
appc = addmargins(prop.table(pc))
ppc1 = prop.table(pc, margin = 1)
ppc2 = prop.table(pc, margin = 2)

install.packages("xtable")
library(xtable)
lapc = xtable(apc)
lappc = xtable(appc)
lppc1 = xtable(ppc1)
lppc2 = xtable(ppc2)
