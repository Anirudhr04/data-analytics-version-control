#Lab 2 
#Q1
vec1<-c(1,2,3,4,5)
s <- numeric(length(vec1))
for (i in 1:length(vec1)){
  s[i]<-sum(vec1[i:length(vec1)])
  i<-i+1
}
print(s)

#Q2
custom_shift <- function(v, k) {
  n <- length(v)
  shifted_v <- rep(NA, n)
  for (i in 1:n) {
    element <- v[i]
    if (element %% 2 == 0) {
      new_index <- i + (2 * k)
    } else {
      new_index <- i + k
    }
    if (new_index <= n) {
      shifted_v[new_index] <- element
    }
  }
  return(shifted_v)
}
v <- c(10, 3, 8, 5, 12)
k <- 2
output <- custom_shift(v, k)
print(output)

#Q3
mat<-matrix(c(20,24,27,22,28,26,24,27,29,23,22,22,27,24,23),nrow=3,ncol=5)
disk<-c(0.1,0.05,0.2,0,0.15)
matans<-mat
matans
for (j in 1:ncol(mat)) {
  matans[, j] <- mat[, j] * (1 - disk[j])
}
matans
total_cost_per_shop <- rowSums(matans)
total_cost_per_shop
cheapest_total_cost <- min(total_cost_per_shop)
cheapest_total_cost
cheapest_shop_index <- which.min(total_cost_per_shop)
cheapest_shop_index

#Q4
#a)
df <- data.frame(
  Name = c("Ani", "Ini", "Moni", "Yuv", "Nam"),
  Math = c(85, 56, 90, 45, 75),
  Science = c(78, 67, 95, 50, 85),
  English = c(92, 72, 88, 60, 80)
)
df
#b)
df$Total <- rowSums(df[, c("Math", "Science", "English")])
#c)
df$Average <- rowMeans(df[, c("Math", "Science", "English")])
#d)
df$Grade <- ifelse(df$Average >= 85, "A", # [cite: 41]
                   ifelse(df$Average >= 70, "B", # [cite: 42]
                          ifelse(df$Average >= 50, "C", "F")))
df
#e)
sorted_df <- df[order(df$Total, decreasing = TRUE), ]
sorted_df
#f)
grade_a_students <- sorted_df[sorted_df$Grade == "A", ]
grade_a_students

#Q5
employees <- data.frame(
  EmpID = c(1, 2, 3, 4, 5, 6),
  Department = c("IT", "HR", "Finance", "IT", "HR", "Finance"),
  Salary = c(60000, 52000, 58000, 62000, 50000, 59000), 
  Experience = c(2, 5, 4, 3, 6, 2),
  Rating = c(3, 4, 5, 2, 5, 4)
)
employees
#a)
experienced_employees <- employees[employees$Experience > 3, ]
avg_salary_by_dept <- aggregate(Salary ~ Department, data = experienced_employees, FUN = mean)
highest_avg_salary_dept <- avg_salary_by_dept[which.max(avg_salary_by_dept$Salary), "Department"]
highest_avg_salary_dept
#b)
sorted_salaries <- sort(unique(employees$Salary), decreasing = TRUE)
second_highest_salary <- sorted_salaries[2]
emp_ids_second_highest_salary <- employees$EmpID[employees$Salary == second_highest_salary]
emp_ids_second_highest_salary
#c)
employees$PromotionEligible <- ifelse(employees$Experience > 3 & employees$Rating >= 4, "Yes", "No")
employees
