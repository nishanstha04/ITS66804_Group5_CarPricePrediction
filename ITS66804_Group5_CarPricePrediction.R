# Loading Necessary libraries
library(dplyr)
library(caret)
library(randomForest)
library(ggplot2)
library(caret)
library(Metrics)
library(e1071)



#Loading Dataset
df<-read.csv("data.csv")

#Data Overview
head(df)

tail(df)
colnames(df)
str(df)
dim(df)
summary(df)
colSums(is.na(df))

str(df)
sum(duplicated(df))


#Detecting THE OULIERS
boxplot(df$price,
        main="Price Outliers",
        col="lightblue")

boxplot(df$enginesize,
        main="enginesize",
        col="lightblue")

boxplot(df$horsepower,
        main="Horsepower",
        col="lightblue")

#statistical overview of Data
#For Price
mean(df$price)
median(df$price)
sd(df$price)
min(df$price)
max(df$price)

#For Car Length
mean(df$carlength)
median(df$carlength)
sd(df$carlength)
min(df$carlength)
max(df$carlength)

#For CarHeight
mean(df$carheight)
median(df$carheight)
sd(df$carheight)
min(df$carheight)
max(df$carheight)

#Scatter plot for Horsepower vs Price
ggplot(df, aes(x = price, y = horsepower)) +
  geom_point(color = "red") +
  ggtitle("Scatter Plot: price vs horsepower") +
  xlab("price") +
  ylab("horsepower")

#Scatter plot for EngineSize vs Price
ggplot(df, aes(x = price, y = enginesize)) +
  geom_point(color = "red") +
  ggtitle("Scatter Plot: price vs EngineSize") +
  xlab("enginesize") +
  ylab("price")

#Scatter plot for curbweight vs Price
ggplot(df, aes(x = price, y = curbweight)) +
  geom_point(color = "red") +
  ggtitle("Scatter Plot: price vs curbweight") +
  xlab("price") +
  ylab("curbweight")

#Histogram for analyzing Distribution
hist(df$price,
     main="Histogram of Car Price",
     xlab='price',
     ylab='count',
     col='skyblue',
     breaks=10)

#Creating function to remove outliers 
remove_outliers <- function(data, column){
  
  Q1 <- quantile(data[[column]], 0.25)
  Q3 <- quantile(data[[column]], 0.75)
  IQR_value <- Q3 - Q1
  
  lower <- Q1 - 1.5 * IQR_value
  upper <- Q3 + 1.5 * IQR_value
  
  data <- data[data[[column]] >= lower & data[[column]] <= upper, ]
  
  return(data)
}

#Removing ouliers from respective columns names
df <- remove_outliers(df, "price")
df <- remove_outliers(df, "horsepower")
df <- remove_outliers(df, "enginesize")



summary(df)
#Visualizing the data
#Boxplot after rremoving outliers from DataSet
boxplot(df$price,
        main="Price Outliers",
        col="lightblue")

boxplot(df$enginesize,
        main="enginesize",
        col="lightblue")

boxplot(df$horsepower,
        main="Horsepower",
        col="lightblue")

#Histogram for analyzing Distribution
hist(df$price,
     main="Histogram of Car Price",
     xlab='price',
     ylab='count',
     col='skyblue',
     breaks=10)
#Distribution of Stroke
hist(df$stroke,
     main="Histogram of Stroke",
     xlab='Stroke',
     ylab='count',
     col='skyblue',
     breaks=10)
plot(df$enginesize, df$price,
     main = "Price vs Engine Size",
     xlab = "Engine Size",
     ylab = "Price",
     pch = 19,
     col = "red")


#Fuel Tyepe Distribution
ggplot(df, aes(fueltype)) +
  geom_bar(fill="orange") +
  theme_minimal()

#cylinder number
ggplot(data = df, aes(x =cylindernumber)) +
  geom_bar()

#DoorNumber number
ggplot(df, aes(x =doornumber)) +
  geom_bar(fill="steelblue") +
  ggtitle("Count of Door Number")

#Engine Type
ggplot(df, aes(x =enginetype)) +
  geom_bar(fill="steelblue") +
  ggtitle("Count of Engine Type")




#Boxplot for price and fuel type
boxplot(price ~ fueltype,
        data=df,
        main="Price vs Fuel Type",
        xlab="Fuel Type",
        ylab="Price",
        col="lightgreen")

#Cleaning and redefining brand name efficiently for further processing
df$brand <- sapply(strsplit(df$CarName, " "), `[`, 1)
df$brand <- tolower(df$brand)
df$brand <- as.factor(df$brand)

unique(df$brand)

#Correcting the wrong speels of brand names
df$brand[df$brand == "maxda"] <- "mazda"
df$brand[df$brand == "toyouta"] <- "toyota"
df$brand[df$brand == "vokswagen"] <- "volkswagen"
df$brand[df$brand == "vw"] <- "volkswagen"

df$brand
df$brand <- as.factor(df$brand)

# Step 3: Map rare brands to "other"
rare_brands <- names(which(table(df$brand) < 5))  # threshold can be adjusted
df$brand <- as.character(df$brand)
df$brand[df$brand %in% rare_brands] <- "other"
df$brand <- as.factor(df$brand)

ggplot(df, aes(x = brand, y = price)) +
  geom_boxplot(fill="lightblue") +
  theme(axis.text.x = element_text(angle = 90)) +
  ggtitle("Car Brand vs Price")

#Feature Engineering
#power to weight ratio
df$power_weight_ratio <- df$horsepower / df$curbweight

#Removing outliers of power to weight ratio
df <- remove_outliers(df, "power_weight_ratio")

#Plot of Power to Weight Ratio vs Price
ggplot(df, aes(x =power_weight_ratio, y = price)) +
  geom_point() +
  ggtitle("Power to Weight Ratio vs Price")


#calculating average mileage (combines city and highway mileage)
df$avg_mpg <- (df$citympg + df$highwaympg) / 2

#Removing outliers of average mileage
df <- remove_outliers(df, "avg_mpg")

#Distribution of Average MPG
ggplot(df, aes(x = avg_mpg)) +
  geom_histogram(fill = "powderblue", bins = 10) +
  labs(title = "Distribution of Average MPG",
       x = "Average MPG",
       y = "Count")

#calculating car volume
df$car_volume <- df$carlength * df$carwidth * df$carheight

#Removing outliers of car volume
df <- remove_outliers(df, "car_volume")


#plot of car volume vs price
ggplot(df, aes(x = car_volume, y = price)) +
  geom_point(color = "purple") +
  geom_smooth(method = "lm", color = "black") +
  labs(title = "Car Volume vs Price")

#calculating Engine Efficiency
df$engine_efficiency <- df$horsepower / df$enginesize

#Removing outliers of Engine Efficiency 
df <- remove_outliers(df, "engine_efficiency")

#plot of Engine Efficiency vs Car Price
ggplot(df, aes(x = engine_efficiency, y = price)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Engine Efficiency vs Car Price",
       x = "Engine Efficiency",
       y = "Price")


#Defining weight by category
df$weight_category <- cut(df$curbweight,
                          breaks = c(0,2000,3000,4000,6000),
                          labels = c("Light","Medium","Heavy","Very Heavy"))

#Price Distribution by Weight Category
ggplot(df, aes(x = weight_category, y = price, fill = weight_category)) +
  geom_boxplot() +
  labs(title = "Price Distribution by Weight Category",
       x = "Weight Category",
       y = "Price")

#HorsePower Category
df$power_category <- cut(df$horsepower,
                         breaks = c(0,100,150,200,400),
                         labels = c("Low","Medium","High","Very High"))

#Price Distribution by power Category
ggplot(df, aes(x = power_category, y = price, fill = power_category)) +
  geom_boxplot() +
  labs(title = "Price by Power Category")

#Price Category
df$price_category <- cut(df$price,
                         breaks = quantile(df$price, probs = seq(0,1,0.25)),
                         labels = c("Low","Medium","High","Luxury"),
                         include.lowest = TRUE)

#Bar Chart for Number of Cars by Price Category
ggplot(df, aes(x = price_category, fill = price_category)) +
  geom_bar() +
  labs(title = "Number of Cars by Price Category")

#Fuel Efficiency by Weight Category
ggplot(df, aes(x = weight_category, y = avg_mpg, fill = weight_category)) +
  geom_boxplot() +
  labs(title = "Fuel Efficiency by Weight Category",
       x = "Weight Category",
       y = "Average MPG")

#plot for Engine Efficiency vs Average MPG
ggplot(df, aes(x = engine_efficiency, y = avg_mpg)) +
  geom_point(color = "darkorange") +
  geom_smooth(method = "lm", color = "blue") +
  labs(title = "Engine Efficiency vs Average MPG")

#Making Machine Learning Model 

#removing unnecessary columns
df$car_ID <- NULL
df$CarName <- NULL
df$price_category <- NULL

#checking columns names 
names(df)


df <- df %>%
  mutate(across(where(is.character), as.factor))


#train and test (splitting dataset)

set.seed(123)
train_index <- createDataPartition(df$price, p = 0.8, list = FALSE)
train_data <- df[train_index, ]
test_data  <- df[-train_index, ]

# List factor columns with only 1 level
train_data <- train_data[, sapply(train_data, function(x) !(is.factor(x) && length(unique(x)) == 1))]
test_data <- test_data[, names(train_data)]


#Feature Scaling
preprocess <- preProcess(train_data, method = c("center", "scale"))
summary(preprocess)

#scaled data
train_scaled <- predict(preprocess, train_data)
test_scaled <- predict(preprocess, test_data)


#Training Random Forest Model
rf_model <- randomForest(price ~ ., data = train_scaled, ntree = 500)

#Training SVR model
svr_model <- svm(price ~ ., data = train_scaled, type = "eps-regression", kernel = "radial")

#Training Linear Model
lm_model <- lm(price ~ ., data = train_scaled)

#test_scaled$brand <- factor(test_scaled$brand, levels = levels(train_scaled$brand))

#Prediction of RF model
rf_pred <- predict(rf_model, newdata = test_scaled)
summary(rf_pred)

#Prediction of SVR model
svr_pred <- predict(svr_model, newdata = test_scaled)
summary(svr_pred)

##Prediction of Linear Regression model
lm_pred <- predict(lm_model, test_scaled)
summary(lm_pred)


#Feature Importance for random forest
varImpPlot(rf_model)

# Linear Regression
svr_rmse <- rmse(test_data$price, svr_pred)
svr_mae  <- mae(test_data$price, svr_pred)
svr_r2   <- cor(test_data$price, svr_pred)^2

# SVR
lm_rmse <- rmse(test_data$price, lm_pred)
lm_mae  <- mae(test_data$price, lm_pred)
lm_r2   <- cor(test_data$price, lm_pred)^2


# Random Forest
rf_rmse <- rmse(test_data$price, rf_pred)
rf_mae  <- mae(test_data$price, rf_pred)
rf_r2   <- cor(test_data$price, rf_pred)^2

#creating Data Frame
results <- data.frame(
  Model = c("Linear Regression", "Random Forest","Support Vector Regression"),
  RMSE = c(lm_rmse, rf_rmse,svr_rmse),
  MAE = c(lm_mae, rf_mae,svr_mae),
  R2 = c(lm_r2, rf_r2,svr_r2)
)

results

#diffrence between actual and predicted values for random forest model
#Inversing features scaling to make visualization correct
rf_pred <- rf_pred * sd(df$price) + mean(df$price)
# Calculate residuals
residuals_rf <- test_data$price - rf_pred
summary(residuals_rf)

# Plot the residuals
plot(rf_pred, residuals_rf,
     xlab = "Predicted Price",
     ylab = "Residuals",
     main = "Random Forest Residual Plot",
     ylim = range(residuals_rf, na.rm = TRUE))

# Adding horizontal zero line
abline(h = 0, col = "red", lwd = 2)
  
#Error distribution  
hist(residuals_rf,
     col="skyblue",
     main="Error Distribution of Random Forest Model",
     xlab="Prediction Error")

#diffrence between actual and predicted values for SVR
residuals_svr <- test_scaled$price - svr_pred
summary(residuals_svr)

#plotting svr residuals
plot(svr_pred, residuals_svr,
     main = "Residuals vs Predicted (SVR)",
     xlab = "Predicted Price",
     ylab = "Residuals",
     pch = 19,
     col = "steelblue")
abline(h = 0, col = "red", lwd = 2, lty = 2)

#Error distribution SVR
hist(residuals_svr,
     breaks = 30,
     main = "Residuals Distribution (SVR)",
     xlab = "Residuals",
     col = "powderblue",
     border = "black")

#diffrence between actual and predicted values for Linear Regression model
residuals_lm <- test_data$price - lm_pred
summary(residuals_lm)

#plotting the residuals
plot(lm_pred, residuals_lm,
     xlab="Predicted Price",
     ylab="Residuals",
     main="Residual Plot of Linear Regression",
     )  # explicitly set y-axis limits
abline(h=0, col="red", lwd=2)

#plotting error distribution of Linear Regressin
hist(residuals_lm,
     col="skyblue",
     main="Error Distribution of Linear Regression",
     xlab="Prediction Error")


