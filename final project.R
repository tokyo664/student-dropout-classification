


#Implementing 5 data files into Rstudio
student_data <- read.csv2("C:\\Users\\mensa\\Downloads\\predict+students+dropout+and+academic+success\\data.csv")



# Checking the number of for Student data rows and columns.Data should show 1985 rows and 85 coloumns.Rows : Coloumns
print(" Rows : Columns")
dim(student_data)
summary(student_data)
#checking if any columns are missing.Execution showed no missing values for each of the columns.
colSums(is.na(student_data))
#data type check
str(student_data)

mean(rowSums(is.na(student_data)) >0) * 100

#Counting how many individuals are in each category as a whole
all_groups<-table(student_data$Target)
#Percentage Distribution of total individuals
all_proportionate_groups<-table(student_data$Target)/nrow(student_data) * 100
#Note distribution is uneven
ages <- student_data[["Age at enrollment"]]
summary(ages)


#A need to minimise margins for plot to be seen.
par(mar= c (4,4,2,1))
hist(ages,
     main = "Age Distribution",
    xlab = "Age at Enrollment")

#Grouped box plot between dropped out , graduated individuals  or enrolled.

boxplot(ages~ Target,data = student_data,main ="Age Distrubution Given the Categories(Dropped out,Graduate,Enrolled)",
xlab = "Categories","Enrolled","Dropout","Graduate",
ylab = "Range of Ages")

#Examining a second predictors :Tuition fees
binary_tuition_fees<-binary_model[["Tuition fees up to date"]]
#Quantity of students who paid and did not have their tuition fees up to date in Dropouts against Graduates
tuitionf_binary_sum <- table(binary_model$"Tuition fees up to date",binary_model$Target)

#Implementing margin = 1 which tailors data to specified classification than comparing againt the whole dataset.
round(prop.table(tuitionf_binary_sum,1)*100,2)

#Examining a third predictor :Debtor
#Quantity of students who are in debt in Dropouts against Graduates
debt_binary_sum <- table(binary_model$"Debtor",binary_model$Target)

#Implementing margin = 1 which tailors data to specified classification than comparing againt the whole dataset.
round(prop.table(debt_binary_sum,1)*100,2)

#Examining a fourth predictor :Displaced
#Quantity of students who were displaced in Dropouts against Graduates
displaced_binary_sum <- table(binary_model$"Displaced",binary_model$Target)

#Implementing margin = 1 which tailors data to specified classification than comparing against the whole dataset.
round(prop.table(displaced_binary_sum,1)*100,2)

#Examining a fifth predictor :Course
#Quantity of students in distinct courses in Dropouts against Graduates
binary_model$"Course"<-as.factor(binary_model$"Course")
course_binary_sum <- table(binary_model$"Course",binary_model$Target)
# course codes
str(levels(binary_model$"Course"))
#Found course key codes to course names in UCI underneath student-dropout-data file in the variables section.
#converting course codes to readable names
binary_model$"Course"<- factor(binary_model$"Course",
levels = c(33,171,8014,9003,9070,9085,9119,9130,9147,9238,9254,9500,9556,9670,9773,9853,9991) ,
 labels = c("Biofuel Production Technologies","Animation and Multimedia Design","Social Service (evening attendance)",
            "Agronomy","Communication Design","Veterinary Nursing", "Informatics Engineering","Equinculture","Management","Social Service",
            "Tourism","Nursing","Oral Hygiene","Advertising and Marketing Management","Journalism and Communication","Basic Education",
            "Management (evening attendance)"))
#Ran to check if course codes became their course names
levels(binary_model$"Course")

#Courses by academic outcomd

#Introducing a binary model (Dropout vs Graduate) Needed to directly distinguish students who dropped out against students who graduated
target <- student_data[["Target"]]
binary_model <-subset(student_data,Target %in% c("Dropout","Graduate"))
table(binary_model$Target)
#Check the binary distribution as well as if there are any missing values 
dim(binary_model)
sum(is.na(binary_model))


#Medal wining and losing probabilities based on data imported
prop.table(table(athletes[["medal"]]))

#Probability distribution shown thrown plot of medal wins or losses
barplot((table(athletes[["medal"]])) ,
    main = "Probability Distribution Of Getting a Medal(Binary Outcomes)" ,
    xlab = "Medal Outcomes" ,
    ylab = "Athletes" ,
    col = c("purple","blue"))

#Age-Training hours Distribution for clientele
plot(athletes[["age"]],
     athletes[["hours_training"]],
    main = "Distribution of Athlete Age given Training hours"  ,
    xlab = "Age",
    ylab ="Training Hours Per Week",
    col = ifelse(athletes[["medal"]] == 1, "green", "red"))

    legend("topright",
       legend = c("Medal Winner", "No Medal"),
       col = c("green", "red"),
       pch = 16)
    
    #  medal proportions within top 10 
    prop.table(table(athletes[["top10"]],
                     athletes[["medal"]]), 1)
    
    # medal outcomes by athletes medal history(if an athlete has won a medal before )
    barplot(table(athletes[["previous_medal"]],
            athletes[["medal"]]),
            beside = TRUE,
            main = "Athletes Previous Medal History and Medal Outcomes",
            xlab = "Current Medal Outcome",
            ylab = "Number of Athletes",
            col = c("lightblue", "steelblue"))
    
    #For client use.# Display the installed R version
    R.version.string
    
    # Display session and package version information
    sessionInfo()
    
    # Changing categorical predictors into categories R code can recognise,R code is currently seeing these as continous numerical measure.The code below changes that fact.
    athletes[["previous_medal"]] <- as.factor(athletes[["previous_medal"]])
    athletes[["top10"]] <- as.factor(athletes[["top10"]])
    athletes[["country"]] <- as.factor(athletes[["country"]])
    athletes[["main_sponsor"]] <- as.factor(athletes[["main_sponsor"]])
    
    # Checkingnew data types
    str(athletes)
    
    #random seed
    set.seed(116)
    
    #train our models using 80 % ,the other 20 % is classified as unseen data therefore predictions
    #training/test split:training set phase which is 80%.After is training data and -train_index" gives us test data so its everything else except the 80 % meaning it accounts for the test phase split which is indeed 20%
    train_index <- sample(1:nrow(athletes),
                          size = floor(0.8 * nrow(athletes)))
    train_data <- athletes[train_index, ]
    test_data <- athletes[-train_index, ]
    
    dim(train_data) #2349 * 0.8 =1879 observations -training split
    
    dim(test_data) #2349 * 0.2 = 470 observations - test split
    dim(test_data)
    
    reg_model <- glm(
      medal ~ previous_medal + top10 + country +
        main_sponsor + age + hours_training,
      data = train_data,
      family = binomial
    )
    
    medal_probabilities <- predict(
      reg_model,
      newdata = test_data,
      type = "response")
    head(medal_probabilities)
    
    #create probability threshold of 0.5
    medal_predictions <- ifelse(medal_probabilities >= 0.5, 1, 0)
    
 # Predictions vs  Real Outcomes
    table(Predicted = medal_predictions,
          Actual = test_data[["medal"]])
    #  ratio of right predictions
    reg_accuracy <- mean(
      medal_predictions == test_data[["medal"]]
    )
    
    #  How many times the model is right in a percentage
    reg_accuracy * 100
    
    #Knn
    knn_train <- model.matrix(
      ~ previous_medal + top10 + country +
        main_sponsor + age + hours_training,
      data = train_data
    )[, -1, drop = FALSE]
    
    knn_test <- model.matrix(
      ~ previous_medal + top10 + country +
        main_sponsor + age + hours_training,
      data = test_data
    )[, -1, drop = FALSE]
    #knn means and s.d(standard deviation)
    train_means <- colMeans(knn_train)
    train_sd <- apply(knn_train, 2, sd)
    # Prevent division 
    train_sd[train_sd == 0] <- 1
    
    #standardise training data
    knn_train <- scale(knn_train,
                       center = train_means,
                       scale = train_sd)
    knn_test <- scale(knn_test,
                      center = train_means,
                      scale = train_sd)
    #clientele should load this class package
    library(class)
    # GLM Model
    
    #  glm model to predict the probability
    # of an athlete winning a medal using the selected predictors
    
    reg_model <- glm(
      medal ~ previous_medal + top10 + country +
        main_sponsor + age + hours_training,
      data = train_data,
      family = binomial
    )
    
    # model results
    summary(reg_model)
    
    # KNN model to predict whether an athlete wins a medal
    # using the selected predictors
    
    # Converting categorical predictors into numerical values
    knn_train <- model.matrix(
      ~ previous_medal + top10 + country +
        main_sponsor + age + hours_training,
      data = train_data
    )[, -1, drop = FALSE]
    
    knn_test <- model.matrix(
      ~ previous_medal + top10 + country +
        main_sponsor + age + hours_training,
      data = test_data
    )[, -1, drop = FALSE]
    
    # Mean and standard deviation of training predictors
    train_means <- colMeans(knn_train)
    train_sd <- apply(knn_train, 2, sd)
    
    # Preventing division by zero
    train_sd[train_sd == 0] <- 1
    
    # Standardising training data
    knn_train <- scale(
      knn_train,
      center = train_means,
      scale = train_sd
    )
    
    # Standardising testing data using training values
    knn_test <- scale(
      knn_test,
      center = train_means,
      scale = train_sd
    )
    
    # Loading the KNN package
    library(class)
    
    # KNN classification using 5 nearest neighbours
    knn_predictions <- knn(
      train = knn_train,
      test = knn_test,
      cl = as.factor(train_data[["medal"]]),
      k = 5
    )
    
    # Comparing predicted medal outcomes with actual outcomes
    knn_matrix <- table(
      Actual = factor(test_data[["medal"]], levels = c(0, 1)),
      Predicted = factor(knn_predictions, levels = c(0, 1))
    )
    
    print(knn_matrix)
    
    # correct and incorrect predictions
    knn_TN <- knn_matrix[1, 1]
    knn_FP <- knn_matrix[1, 2]
    knn_FN <- knn_matrix[2, 1]
    knn_TP <- knn_matrix[2, 2]
    
    # accuracy of the KNN model
    knn_accuracy <- (knn_TP + knn_TN) / sum(knn_matrix)
    
    # Calculating precision
    knn_precision <- ifelse(
      knn_TP + knn_FP == 0, 0,
      knn_TP / (knn_TP + knn_FP)
    )
    
    # recall
    knn_recall <- ifelse(
      knn_TP + knn_FN == 0, 0,
      knn_TP / (knn_TP + knn_FN)
    )
    
    # F1 score
    knn_f1 <- ifelse(
      knn_precision + knn_recall == 0, 0,
      2 * knn_precision * knn_recall /
        (knn_precision + knn_recall)
    )
    
    # model performance results
    knn_accuracy
    knn_precision
    knn_recall
    knn_f1
    
    # Predicting medal probabilities using the testing dataset
    reg_probabilities <- predict(
      reg_model,
      newdata = test_data,
      type = "response"
    )
    
    # Converting probabilities into medal outcomes
    # A probability of 0.5 or higher is classified as 1
    
    reg_predictions <- ifelse(reg_probabilities >= 0.5, 1, 0)
    
    # Comparing predicted medal outcomes with actual outcomes
    reg_matrix <- table(
      Actual = factor(test_data[["medal"]], levels = c(0, 1)),
      Predicted = factor(reg_predictions, levels = c(0, 1))
    )
    
    print(reg_matrix)
    
    # correct and incorrect predictions
    reg_TN <- reg_matrix[1, 1]
    
    # Model  Accuracy Precision Recall        F1
    #1 Regression 0.6574468 0.4923077 0.2000 0.2844444
    #2        KNN 0.6234043 0.4320000 0.3375 0.3789474
    #The glm model 
    reg_FP <- reg_matrix[1, 2]
    reg_FN <- reg_matrix[2, 1]
    reg_TP <- reg_matrix[2, 2]
    
    #  accuracy of the regression model
    reg_accuracy <- (reg_TP + reg_TN) / sum(reg_matrix)
    
    # Calculating precision
    reg_precision <- ifelse(
      reg_TP + reg_FP == 0, 0,
      reg_TP / (reg_TP + reg_FP)
    )
    
    #  recall
    reg_recall <- ifelse(
      reg_TP + reg_FN == 0, 0,
      reg_TP / (reg_TP + reg_FN)
    )
    
    # F1 score
    reg_f1 <- ifelse(
      reg_precision + reg_recall == 0, 0,
      2 * reg_precision * reg_recall /
        (reg_precision + reg_recall)
    )
    
    #  model performance results
    reg_accuracy
    reg_precision
    reg_recall
    reg_f1
    
    #  coefficients of the regression model
    summary(reg_model)
    
    # Converting regression coefficients into odds ratios
    exp(coef(reg_model))
    
    # Calculating confidence intervals for the odds ratios
    exp(confint.default(reg_model))
    
    # Comparing regression and KNN model performance
    
    model_results <- data.frame(
      Model = c("Regression", "KNN"),
      Accuracy = c(reg_accuracy, knn_accuracy),
      Precision = c(reg_precision, knn_precision),
      Recall = c(reg_recall, knn_recall),
      F1 = c(reg_f1, knn_f1)
    )
    
    # model results
    print(round(model_results[, 2:5], 3))
    
    # Displaying model names and results
    print(model_results)
    
    # Comparing model accuracy
    barplot(
      model_results[["Accuracy"]],
      names.arg = model_results[["Model"]],
      main = "Model Accuracy Comparison",
      xlab = "Classification Model",
      ylab = "Accuracy",
      col = c("blue", "green"),
      ylim = c(0, 1)
    )