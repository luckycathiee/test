#Extra-marital affairs

library(wooldridge)
data("affairs") 
#data(affairs, package = "wooldridge") is also worked for the situation
str(affairs) 
head(affairs) #check and have a look of the data

affairs$kids_label <- factor(affairs$kids, 
                             levels = c(0, 1), 
                             labels = c("No", "Yes"))

affairs$ratemarr_label <- factor(affairs$ratemarr,
                                 levels = c(1, 2, 3, 4, 5),
                                 labels = c("Very unhappy", "Unhappy", 
                                            "Average", "Happy", "Very happy"))
kids_table <- table(affairs$kids_label)
print("frequencies for having kids")
print(kids_table)

marriage_table <- table(affairs$ratemarr_label)
print("frequencies for marriage ratings")
print(marriage_table)

cross_table <- table(affairs$ratemarr_label, affairs$kids_label)
print("marriage rating vs. whether having kids:")
print(cross_table)

print("Within marriage rating - %: ")
round(prop.table(cross_table, margin = 1) * 100, 1)

print("Within kids - %: ")
round(prop.table(cross_table, margin = 2) * 100, 1)




#CEO’s salary

library(ggplot2)    
data("ceosal1")
str(ceosal1)
head(ceosal1)  #check and have a look of the data

hist(ceosal1$roe,
     main = "Distribution of Return on Equity (ROE)",
     xlab = "ROE (%)")
plot(density(ceosal1$roe),
     main = "Kernel Density Estimate of ROE",
     xlab = "ROE (%)")
plot(ecdf(ceosal1$roe),
     main = "Empirical Cumulative Distribution Function of ROE",
     xlab = "ROE (%)",
     ylab = "Cumulative Probability")

#based on the graph, the median of ROE is between 10% and 20%
roe_median <- median(ceosal1$roe)
cat("the median of ROE is", roe_median, "%", "\n")
summary(ceosal1$roe)
boxplot(ceosal1$roe,
        main = "Boxplot of ROE",
        ylab = "ROE (%)")
salary_roe_cor <- cor(ceosal1$salary, ceosal1$roe)
cat("the correlation of CEO’s salary with ROE is ", salary_roe_cor, "\n")
