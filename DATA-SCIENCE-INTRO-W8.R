library(dplyr)
library(readr)
student_data <- read.csv("C:/Users/aqila/Desktop/UTP/DATA SCIENCE/student_data.csv")

Student_fail<- student_data %>% filter(final_exam_mark< 40)

View(Student_fail)

View(student_data)
summary(student_data)
head(student_data,15) # without number 15, it will show first 6 rows
tail(student_data) #last 6 rows


# ---- DATAFRAME MANIPULATION ----


# ARRANGE
# increasing
mydata<- student_data%>% filter(final_exam_mark > 40) %>% arrange(final_exam_mark)
View(mydata)

#descending
mydata1<- student_data %>% filter(final_exam_mark > 40) %>%
  arrange(desc(final_exam_mark))


# SELECT
student_data<- read.csv("C:/Users/aqila/Desktop/UTP/DATA SCIENCE/student_data.csv")
mydata2 <- student_data%>% select(student_id,coursework_mark, final_exam_mark)
View(mydata2)

# without using select function
mydata3<- student_data[ , c("student_id", "coursework_mark", "final_exam_mark" )]
View(mydata3)

glimpse(mydata2)



# MUTATE
student_data<- read.csv("C:/Users/aqila/Desktop/UTP/DATA SCIENCE/student_data.csv")
mydata4 = student_data %>% mutate(Total_Mark=(coursework_mark + final_exam_mark/200*100))
View(mydata4)

# without using select function
mydata5 <- cbind(student_data , Total_Mark = (student_data $coursework_mark + student_data$final_exam_mark/200*100))
View(mydata5)



# ---- DESCRIPTIVE ANALYTICS ----

data <- iris
head(data)
tail(data)
str(data)

min(data$Sepal.Length) #this produces 4.3
max(data$Sepal.Length) #this produces 7.9

range(data$Sepal.Length)

range(data$Sepal.Length)[1] #this produces 4.3
range(data$Sepal.Length) [2] #this produces 7.9

range_val <- range(data$Sepal.Length)
range_val[1]
range_val[2]

sd(data$Sepal.Length) #this produces 0.8280661
var(data$Sepal.Length) #this produces 0.6856935

mean(data$Sepal.Length) #this produces 5.843333
median(data$Sepal.Length) #this produces 5.8

summary(data) #// summary(iris)


A<-c(170.2, 181.5, 188.9, 163.9, 166.4, 163.7, 160.4, 175.8, 181.5)
quantile(A)
sort(A)

quantile(A,0.25)
quantile(A,0.75)

IQR(A) #inter-quantile Q3-Q1 = 17.6

# histogram
hist(iris$Sepal.Length,
     main = "Histogram of Sepal Length",
     xlab = "Sepal Length (cm)",
     ylab = "Frequency",
     col = "lightblue",
     border = "black")


# boxplot
boxplot(Sepal.Length ~ Species,
        data = iris,
        min = "Sepal length by species",
        xlab = "Species",
        ylab = "Sepal length (cm)",
        col = c("lightgreen", "lightpink", "lightyellow")
        )

# scatter plot
plot(iris$Sepal.Length, iris$Petal.Length,
     main = "Sepal Length vs Petal Length",
     xlab = "Sepal Length (cm)",
     ylab = "Sepal Length (cm)",
     col = as.numeric(iris$Species),
     pch = 19)

legend("topleft",
       legend = levels(iris$Species),
       col = 1:3,
       pch = 19)
     


# ---- OUTLIER ----

library(readr)
dfplayers<-read.csv("C:/Users/aqila/Desktop/UTP/DATA SCIENCE/players.csv")
median_age <- median(dfplayers$Age, na.rm =TRUE)
dfplayers$Age[dfplayers$Age<18 | dfplayers$Age>38]<-median_age
View(dfplayers)
is.na(dfplayers) # NO MISSING VALUE



# using boxplot
data<-c(30,24,26,28,29,28,27,26,32,34,13,15,14,31,29,28,24,25,30,34,35,27,30,34,44,48)
boxplot(data, main = "Boxplot")
summary(data)

# Calculate quantile values at 25% and 75% (1st and 3rd quartiles)
first_q<-quantile(data,0.25) #this is 26
third_q<-quantile(data,0.75) #this is 31.75
iqr <- IQR(data)
le<-first_q - 1.5 * iqr
ue<-third_q + 1.5 * iqr

print(first_q)
print(third_q)
print(iqr)
le
ue

data_new<-data
data_new <- data_new[!data_new<le]
data_new <- data_new[!data_new>ue]
data_new

data_new <- data
avg <- round(mean(data_new)) #for the purpose of example we round up value
data_new[data_new<le] <- avg
data_new[data_new>ue] <- avg
data_new

data_new <- data
data_new[data_new<le] <- le
data_new[data_new>ue] <- ue
data_new

boxplot(data_new, main = "Boxplot")
