library(readr)
library(dplyr)
data<-read_csv("data.csv")
dim(data)
names(data)
summary(data)

# create proportion voted for trump
data <- data |>
  mutate(trump_share = amt_trump / (amt_trump+amt_harris))


# descriptive statistics for table 1

democrat <- data %>%
  filter(gov_republican == 0)

republican <- data %>%
  filter(gov_republican == 1)





# Table 1A: Democratic Governor States (n = 23)
min(democrat$trump_share)
max(democrat$trump_share)
sd(democrat$trump_share)
mean(democrat$trump_share)


min(democrat$gov_approv)
max(democrat$gov_approv)
sd(democrat$gov_approv)
mean(democrat$gov_approv)


# Table 1B: Republican Governor States (n = 27)

min(republican$trump_share)
max(republican$trump_share)
sd(republican$trump_share)
mean(republican$trump_share)


min(republican$gov_approv)
max(republican$gov_approv)
sd(republican$gov_approv)
mean(republican$gov_approv)

# Linear regression test

# 1. Create the scatter plot (x-axis first, y-axis second)
plot(democrat$gov_approv, democrat$trump_share,
     xlab = "Governor Approval Rating",
     ylab = "Trump Vote Share",
     main = "Trump Vote Share vs. Governor Approval (Democratic Governors)")

# 2. Fit the linear regression model (y ~ x)
linear_relationship <- lm(trump_share ~ gov_approv, data = democrat)

# 3. View the regression results (slope, intercept, R-squared, p-value)
summary(linear_relationship)

# 4. Add the red regression line to the active scatter plot
abline(linear_relationship, col = "red", lwd = 2)


#republican Linear regression

# 1. Create the scatter plot for Republican governor states (x-axis first, y-axis second)
plot(republican$gov_approv, republican$trump_share,
     xlab = "Governor Approval Rating",
     ylab = "Trump Vote Share",
     main = "Trump Vote Share vs. Governor Approval (Republican Governors)")

# 2. Fit the linear regression model (y ~ x)
linear_relationship_rep <- lm(trump_share ~ gov_approv, data = republican)

# 3. View the regression results (slope, intercept, R-squared, p-value)
summary(linear_relationship_rep)

# 4. Add the red regression line to the active scatter plot
abline(linear_relationship_rep, col = "red", lwd = 2)


# P-value for Democratic Governors
cor.test(democrat$gov_approv, democrat$trump_share)

# P-value for Republican Governors
cor.test(republican$gov_approv, republican$trump_share)

