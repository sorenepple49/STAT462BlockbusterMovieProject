setwd("C:/Users/Emily Haak/OneDrive/OneDrive - The Pennsylvania State University/STAT 462")

movie <- read.csv("movie_blockbusters.csv")
head(movie)
attach(movie)

nrow(movie)
#Dataset includes 5000 movies 

summary(movie)

cor(movie[,c(6,7,8,9,11,13)])

#scatterplot matrix
plot(movie[,c(6,7,8,9,11,13)])

# revenue and profit have the highest correlation of 0.9843939494

table(movie$blockbuster)
#673 blockbusters and 4327 non-blockbusters


#Counting the zeros in each column to see if there are unmeaningful zeros
colSums(movie == 0, na.rm = TRUE)
#with the variables we are looking at there are no unmeaningful zeros

colSums(is.na(movie))
#checking if missing values in dataset - none 

#logistic regression without log AIC - 3774.4
movie_log <- glm(blockbuster ~ rating + budget_usd + runtime_min + popularity, family = binomial(link = "logit"))
summary(movie_log)

#logistic regression with log, AIC = 3226.9
movie_log2 <- glm(blockbuster ~ rating + log(budget_usd) + runtime_min + log(popularity), family = binomial(link = "logit"))
summary(movie_log2)


movie_back <- step(movie_log2, direction = "backward", trace = 0)
movie_back$anova
summary(movie_back)

movie_null <- glm(blockbuster ~ 1, data = movie, family = binomial(link = "logit"))

movie_forward <- step(movie_null, scope = list(lower = movie_null, upper = movie_log2), direction = "forward")

summary(movie_forward)


AIC(movie_log2)
AIC(movie_back)
AIC(movie_forward)

BIC(movie_log2)
BIC(movie_back)
BIC(movie_forward)


#######################################
movie$genre <- as.factor(movie$genre)
#3026.422 - AIC
movie_log_genre <- glm(blockbuster ~ rating + log(budget_usd) + runtime_min + log(popularity) + genre, data = movie, family = binomial(link = "logit"))

summary(movie_log_genre)

anova(movie_log2, movie_log_genre, test = "Chisq")
#since low p-value, genre improves the model 

movie_back2 <- step(movie_log_genre, direction = "backward", trace = 0)
movie_back$anova
summary(movie_back2)

movie_null2 <- glm(blockbuster ~ 1, data = movie, family = binomial(link = "logit"))

movie_forward2 <- step(movie_null2, scope = list(lower = movie_null, upper = movie_log_genre), direction = "forward")

summary(movie_forward2)


AIC(movie_log_genre)
AIC(movie_back2)
AIC(movie_forward2)

BIC(movie_log_genre)
BIC(movie_back2)
BIC(movie_forward2)

library(car)
vif(movie_log_genre)

#################################################################

#AIC 3026.4
movie_reduced <- glm(blockbuster ~ log(budget_usd) + genre, data = movie, family = binomial(link = "logit"))
summary(movie_reduced)

vif(movie_reduced)



##########################################################
#test errors 
set.seed(123)

index <- sample(1:nrow(movie), 0.8*nrow(movie))

train <- movie[index, ]
test <- movie[-index, ]

# Original full model
movie_log <- glm(blockbuster ~ rating + budget_usd +
                   runtime_min + popularity,
                 data = train, family = binomial)

# Log transformation model
movie_log2 <- glm(blockbuster ~ rating + log(budget_usd) +
                    runtime_min + log(popularity),
                  data = train, family = binomial)


# Model including genre
movie_log_genre <- glm(blockbuster ~ rating + log(budget_usd) +
                         runtime_min + log(popularity) + genre,
                       data = train, family = binomial)

# Reduced model
movie_reduced <- glm(blockbuster ~ log(budget_usd) + genre,
                     data = train, family = binomial)

test_error <- function(model) {
  
  # Predict probabilities on test data
  prob <- predict(model, newdata = test, type = "response")
  
  # Convert probabilities to 0 or 1
  pred <- ifelse(prob > 0.5, 1, 0)
  
  # Calculate accuracy
  accuracy <- mean(pred == test$blockbuster)
  
  # Calculate test error
  error <- 1 - accuracy
  
  return(c(Accuracy = accuracy, Test_Error = error))
}

test_error(movie_log)
test_error(movie_log2)
test_error(movie_log_genre)
test_error(movie_reduced)

results <- rbind(
  Full_Model = test_error(movie_log),
  Log_Model = test_error(movie_log2),
  Genre_Model = test_error(movie_log_genre),
  Reduced_Model = test_error(movie_reduced)
)

results


#############################################################
#VIF's for all models 
vif(movie_log)
vif(movie_log2)
vif(movie_log_genre)
vif(movie_reduced)

#########################################################
#Confusion matrices 
#only on movie_log_genre and movie_reduced since they are the best models
# Genre model
pred_genre <- ifelse(predict(movie_log_genre, newdata = test, type = "response") > 0.5, 1, 0)
table(Actual = test$blockbuster, Predicted = pred_genre)

# Reduced model
pred_reduced <- ifelse(predict(movie_reduced, newdata = test, type = "response") > 0.5, 1, 0)
table(Actual = test$blockbuster, Predicted = pred_reduced)


############################################################
#odds ratios
#same for here, only movie_log_genre and movie_reduced since they are the best models
# Genre model odds ratios and 95% confidence intervals
exp(cbind(OR = coef(movie_log_genre), confint(movie_log_genre)))

# Reduced model odds ratios and 95% confidence intervals
exp(cbind(OR = coef(movie_reduced), confint(movie_reduced)))
