
#Packages
library(readr)
library(class)
install.packages("keras3")
library(keras3)

keras3::install_keras(backend ="tensorflow")
install.packages("reticulate")
library(reticulate)
reticulate::install_python("3.11")

student_data <- read_delim("data/data.csv", 
                           delim = ";", escape_double = FALSE, trim_ws = TRUE)
View(student_data)
getwd()


# Checking the number of for Student data rows and columns.Data should show 1985 rows and 85 columns.Rows : ColumnsS
dim(student_data)
summary(student_data)
#checking if any columns are missing.Execution showed no missing values for each of the columns.
sum(is.na(student_data))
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
    xlab = "Age at enrollment")

#Grouped box plot between dropped out , graduated individuals  or enrolled.

boxplot(ages~ Target,data = student_data,main ="Age Distrubution Given the Categories(Dropped out,Graduate,Enrolled)",
xlab = "Categories",
ylab = "Range of Ages")

#Introducing a binary model (Dropout vs Graduate) Needed to directly distinguish students who dropped out against students who graduated
target <- student_data[["Target"]]
binary_model <-subset(student_data,Target %in% c("Dropout","Graduate"))
table(binary_model$Target)
#Check the binary distribution as well as if there are any missing values 
dim(binary_model)
sum(is.na(binary_model))
str(binary_model)

#Mean ages at enrollment
aggregate(binary_model$"Age at enrollment",
          by = list(binary_model$"Target"),
          FUN = mean)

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


# course codes
str( levels(binary_model$"Course"))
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
course_binary_sum <- table(binary_model$"Course",binary_model$Target)

round(prop.table(course_binary_sum,1)* 100 , 2)
#Analyse sample size to evaluate dropouts and graduates in each course better
rowSums(course_binary_sum)
sum(is.na(binary_model$"Course"))
#examine course -  graph here
#Examining a sixth predictor :Educational special needs 

esneeds_binary_sum <- table(binary_model$"Educational special needs",binary_model$Target)

#Implementing margin = 1 which tailors data to specified classification than comparing against the whole dataset.
round(prop.table(esneeds_binary_sum,1)*100,2)

#Comparing a seventh predictor :Admission Grade

admission_grades<- binary_model$"Admission grade"


aggregate(admission_grades,
          by = list(binary_model$"Target"),
          FUN = mean)

boxplot(admission_grades~binary_model$"Target",
main ="Admission Grade per Student Classification",
xlab = "Student Classification",
ylab = "Admission Grade" )
summary(admission_grades)

#Comparing an eigth predictor :Previous Qualification Grade


prevq_grades<- binary_model$"Previous qualification (grade)"


aggregate(prevq_grades,
          by = list(binary_model$"Target"),
          FUN = mean)

boxplot(prevq_grades~binary_model$"Target",
main ="Previous Qualification per Student Classification",
xlab = "Student Classification",
ylab = "Previous qualification (grade)" )
summary(prevq_grades)

colSums(is.na(binary_model))

#Training split/test split-80%/20%

train_index <- sample(1:nrow(binary_model),
size = floor(0.8 *nrow(binary_model)))
train_data<- binary_model[train_index, ]
test_data<- binary_model[-train_index, ]

dim(train_data) #There should be 2904 observations in the training split to make up 80 percent of the binary dataset
dim(test_data) #There should be 726 observations in the test split to make up 20 percent of the binary dataset
#An Introductory case study drew attention to the imbalances they experienced with this dataset so I have decided to check how the proportions in each class are distributed.
round(prop.table(table(train_data$"Target")) * 100, 2)
round(prop.table(table(test_data$"Target")) * 100, 2)
#Proportions are fine
#converting the rest of the categorical predictors below
train_data$"Target"<- factor(train_data$"Target",
                            levels = c("Graduate","Dropout") )
test_data$"Target"<- factor(test_data$"Target",
                               levels = c("Graduate","Dropout") )
str(test_data$"Target")
train_data$"Displaced"<- factor(train_data$"Displaced",
                               levels = c(0,1) ,
                               labels = c("No","Yes") )
str(train_data$"Displaced")
round(prop.table(table(train_data$"Displaced")) * 100, 2)

round(prop.table(table(train_data$"Displaced",train_data$"Target")) * 100, 2)

train_data$"Tuition fees up to date"<- factor(train_data$"Tuition fees up to date",
                                levels = c(0,1) ,
                                labels = c("No","Yes") )
str(train_data$"Tuition fees up to date")
table(train_data$"Tuition fees up to date",train_data$"Target")
round(prop.table(table(train_data$"Tuition fees up to date",train_data$"Target")) * 100, 2)

train_data$"Educational special needs"<- factor(train_data$"Educational special needs",
                                              levels = c(0,1) ,
                                              labels = c("No","Yes") )
str(train_data$"Educational special needs")

round(prop.table(table(train_data$"Educational special needs",train_data$"Target")) * 100, 2)

train_data$"Debtor"<- factor(train_data$"Debtor",
                                                levels = c(0,1) ,
                                                labels = c("No","Yes") )
str(test_data$"Course")
sum(is.na(test_data$"Course")) #Attempt to restore course values
course_names<- c("Biofuel Production Technologies","Animation and Multimedia Design","Social Service (evening attendance)",
                 "Agronomy","Communication Design","Veterinary Nursing", "Informatics Engineering","Equinculture","Management","Social Service",
                 "Tourism","Nursing","Oral Hygiene","Advertising and Marketing Management","Journalism and Communication","Basic Education",
                 "Management (evening attendance)")
levels(train_data$Course) <- course_names
levels(test_data$Course)<-course_names
table(train_data$"Debtor",train_data$"Target")
round(prop.table(table(train_data$"Debtor",train_data$"Target")) * 100 , 2)

#Attempt to restore values for these four predictors
train_data$"Debtor"<-binary_model$"Debtor"[train_index]
train_data$"Displaced" <-binary_model$"Displaced"[train_index]
train_data$"Tuition fees up to date"<-binary_model$"Tuition fees up to date"[train_index]
train_data$"Educational special needs"<-binary_model$"Educational special needs"[train_index]

test_data$"Debtor"<-binary_model$"Debtor"[-train_index]
test_data$"Displaced"<-binary_model$"Displaced"[-train_index]
test_data$"Tuition fees up to date"<-binary_model$"Tuition fees up to date"[-train_index]
test_data$"Educational special needs"<-binary_model$"Educational special needs"[-train_index]
 
str(train_data$"Course")
#Attempt for restoration of course and 4 other predictors worked

table(train_data$`Tuition fees up to date`, useNA = "always")

columns<- c("Educational special needs","Tuition fees up to date","Displaced","Debtor")
for (col in columns) {
  train_data[[col]]<-factor(
    train_data[[col]],
    levels = c(0,1),
    labels = c("No","Yes")
  )


test_data[[col]] <-factor(
  test_data[[col]],
  levels = c(0,1),
  labels = c("No","Yes")
)
}
train_data$Course <- factor(train_data$Course)
test_data$Course <- factor(test_data$Course,
levels = levels(train_data$Course))
#setting random seed for reproducibility
set.seed(200)       
names(train_data)
reg_model <- glm(`Target`~ `Age at enrollment` + `Debtor`+`Course`
                 +`Tuition fees up to date` + `Educational special needs`
                 + `Admission grade` + `Displaced` + `Previous qualification (grade)` ,
                 data = train_data, family = binomial)

table(train_data$`Debtor`, useNA = "always")
  
#creating a probability threshold of 0.5 
student_probabilities <- predict(reg_model,
                      newdata = test_data ,
                      type = "response")
head(student_probabilities)
#I put Graduate first as i initialised it as my first factor level and binary holds the position of 0 whilst Dropouts holds 1 as I am focus on how likely a Student could Dropout given the conditioning of my predictors
student_predictions <-ifelse(student_probabilities>=0.5,"Dropout","Graduate")
#Predictions against Real Results
student_matrix<-table(Predicted = student_predictions,
      Actual = test_data[["Target"]])
#ratio of right predictions
reg_accuracy <- mean(student_predictions==test_data[["Target"]])

levels(reg_model$model$Target)
str(test_data$Target)                 
reg_model$family
reg_model$xlevels
head(student_probabilities)
head(student_predictions)
print("GLM Results")
reg_accuracy

#Knn model

knn_equation <-~`Age at enrollment` + `Debtor` + `Tuition fees up to date` + `Educational special needs` + `Admission grade` + `Displaced` +
 `Previous qualification (grade)` + `Course`
knn_train <- model.matrix(knn_equation,data = train_data)[, -1 ,drop = FALSE]

knn_test<- model.matrix(knn_equation,data = test_data)[, -1 ,drop = FALSE]
dim(knn_train)
dim(knn_test)


#To calculate the mean and s.d(Standard deviation) from training data
train_means <- colMeans(knn_train)
train_sds <- apply(knn_train,2,sd)
train_sds[train_sds == 0] <- 1
knn_train <- scale(knn_train,center=train_means,scale = train_sds)
knn_test <- scale(knn_test,center=train_means,scale = train_sds)

# KNN classification using the 5 nearest 
knn_predictions <- knn(
  train = knn_train,
  test = knn_test,
  cl = as.factor(train_data[["Target"]]),
  k = 5
)

knn_matrix <- table(
  Actual = factor(test_data[["Target"]], levels = c("Graduate", "Dropout")),
  Predicted = factor(knn_predictions, levels = c("Graduate", "Dropout"))
)

print(knn_matrix)

# correct and incorrect predictions
knn_tn <- knn_matrix["Graduate", "Graduate"]
knn_fp <- knn_matrix["Dropout", "Graduate"]
knn_fn <- knn_matrix["Graduate", "Dropout"]
knn_tp <- knn_matrix["Dropout", "Dropout"]

# accuracy of the KNN model
knn_accuracy <- mean(knn_predictions == test_data[["Target"]])

# Calculating precision
knn_precision <- 
  knn_tp / (knn_tp + knn_fp)

# recall
knn_recall <- 
  knn_tp / (knn_tp + knn_fn)


# F1 score
knn_f1 <- 2 * knn_precision * knn_recall /
    (knn_precision + knn_recall)

# model performance results
print("KNN Results")
knn_accuracy
knn_precision
knn_recall
knn_f1

#Dropout probabilities-neural networks
modelnn<- keras_model_sequential()
x_train <- as.matrix(knn_train)
x_test <- as.matrix(knn_test)
y_train <- as.numeric(train_data$Target == "Dropout")
y_test <- as.numeric(test_data$Target == "Dropout")

dim(x_train)
dim(x_test)

modelnn |> layer_dense(units = 256, activation = "relu",
                  input_shape = c(ncol(x_train)))|>
  layer_dropout(rate = 0.4) |>
  layer_dense(units = 128, activation = "relu")|>
  layer_dropout(rate = 0.3) |>
  layer_dense(units = 1, activation = "sigmoid")
  summary(modelnn)
  
  modelnn |> compile(loss = "binary_crossentropy",
                      optimizer = optimizer_rmsprop(),
                      metrics = c("accuracy"))
  
system.time( history <- modelnn|> fit(x_train,y_train,epochs = 30,batch_size = 128,validation_split = 0.2)
 )                                plot(history,smooth = FALSE) 

nn_probabilities <- predict(modelnn,x_test)

nn_predictions <- ifelse(nn_probabilities >=0.5,"Dropout","Graduate")

nn_matrix <- table(Predicted = factor(nn_predictions,levels = c("Graduate","Dropout")),
                   Actual = factor(test_data$Target,levels = c("Graduate","Dropout")))
nn_matrix
nn_accuracy<- mean(nn_predictions == test_data$Target)
nn_tp <- nn_matrix["Dropout","Dropout"]
nn_fp<-nn_matrix["Dropout","Graduate"]
nn_fn <- nn_matrix["Graduate", "Dropout"]

# Calculating Neural Networks precision
nn_precision <- 
  nn_tp / (nn_tp + nn_fp)

# recall
nn_recall <- 
  nn_tp / (nn_tp + nn_fn)


# F1 score
nn_f1 <- 2 * nn_precision * nn_recall /
  (nn_precision + nn_recall)

# model performance results
print("For Neural Network")
nn_accuracy
nn_precision
nn_recall
nn_f1

#models comparison
print("GLM Matrix")
student_matrix
print("KNN Matrix")
knn_matrix
print("Neural Network")
nn_matrix

#Tuition against dropout
tuition_percentage <- prop.table(table(train_data$"Tuition fees up to date", train_data$"Target"), 1)* 100
barplot(tuition_percentage[,"Dropout"],
        main = "Dropout Rate Given Tuition Fees Status",
        xlab ="Tuition Fees Paid",
        ylab = "Dropout Rate Percentage Wise",
        col = "blue",
        ylim = c(0,100))
