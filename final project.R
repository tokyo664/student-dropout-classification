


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




      xlab = "Classification Model",
      ylab = "Accuracy",
      col = c("blue", "green"),
      ylim = c(0, 1)
    )
