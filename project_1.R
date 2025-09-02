
well_being$`health condition`[well_being$`health condition` == "Excellent"] <- 5.0
well_being$`health condition`[well_being$`health condition` == "Good"] <- 4.0
well_being$`health condition`[well_being$`health condition` == "Fair"] <- 3.0
well_being$`health condition`[well_being$`health condition` == "Poor"] <- 2.0
well_being$`health condition`[well_being$`health condition` == "Very poor"] <- 1.0

well_being_1$`Homesickness scale`<-consultancy_project$`Homesickness score`

library(ggplot2)
#age
boxplot(consultancy_project$Age,main="Boxplot of Age", ylab="Age")
consultancy_project<-consultancy_project[-22,]
hist(well_being_2$Age,main='Histogtram of Age', xlab='Age')
#Distance from home
boxplot(consultancy_project$`Distance from home`,main="Boxplot of Distance from home", ylab="Distance from home in km  ")

out<-boxplot.stats(consultancy_project$`Distance from home`)$out
out_ind<-which(consultancy_project$`Distance from home` %in% c(out))
consultancy_project<-consultancy_project[-c(out_ind),]
hist(well_being_1$`Distance from home`,main='Histogtram of Distance from home', xlab='Distance from home')
 #gender
counts_gender<-table(well_being$Gender)

df_gender <- data.frame(Category = names(counts_gender), Count = as.numeric(counts_gender))

library(ggplot2)
ggplot(df_gender, aes(x = Category, y = Count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = Count), vjust = -0.5, size = 3) +
  ggtitle("Bar Chart of Gender") +
  xlab("Gender") +
  ylab("Counts") +
  theme_minimal()

#nationality
counts_nationality<-table(well_being$Nationality)

df_nationality <- data.frame(Category = names(counts_nationality), Count = as.numeric(counts_nationality))


ggplot(df_nationality, aes(x = Category, y = Count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = Count), vjust = -0.5, size = 3) +
  ggtitle("Bar Chart of Nationality") +
  xlab("Nationality") +
  ylab("Counts") +
  theme_minimal()
# Religion
counts_religion<-table(well_being$Religion)

df_religion <- data.frame(Category = names(counts_religion), Count = as.numeric(counts_religion))


ggplot(df_religion, aes(x = Category, y = Count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = Count), vjust = -0.5, size = 3) +
  ggtitle("Bar Chart of Religion") +
  xlab("Religion") +
  ylab("Counts") +
  theme_minimal()

#Academic year
counts_year<-table(consultancy_project$`Academic year`)

df_year<- data.frame(Category = names(counts_year), Count = as.numeric(counts_year))


ggplot(df_year, aes(x = Category, y = Count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = Count), vjust = -0.5, size = 3) +
  ggtitle("Bar Chart of Year") +
  xlab("Year") +
  ylab("Counts") +
  theme_minimal()

  consultancy_project$`Academic year`[consultancy_project$`Academic year` == "First"] <- "First year"
  consultancy_project$`Academic year`[consultancy_project$`Academic year` == "Second"] <- "Second year"
  consultancy_project$`Academic year`[consultancy_project$`Academic year` == "Third"] <- "Third year"  
  consultancy_project$`Academic year`[consultancy_project$`Academic year` == "Fourth year"] <- "Fourth Year"
  consultancy_project$`Academic year`[consultancy_project$`Academic year` == "Fourth"] <- "Fourth Year"
#degree_program
  counts_degree<-table(well_being$`Degree program`)
  
  df_degree<- data.frame(Category = names(counts_degree), Count = as.numeric(counts_degree))
  
  
  ggplot(df_degree, aes(x = Category, y = Count)) +
    geom_bar(stat = "identity", fill = "steelblue") +
    geom_text(aes(label = Count), vjust = -0.5, size = 3) +
    ggtitle("Bar Chart of Degree Program") +
    xlab("Degree program") +
    ylab("Counts") +
    theme_minimal()  
  consultancy_project$`Degree program`[consultancy_project$`Degree program` == "Bachelor of Bachelor of Pharmacy (Hons) (Hons)"] <- "Pharmacy"
  consultancy_project$`Degree program`[consultancy_project$`Degree program` == "Bachelor of Pharmacy (Hons)"] <- "Pharmacy"
  consultancy_project$`Degree program`[consultancy_project$`Degree program` == "BSc (Hons) BSc (Hons) Optometry"] <- "Optometry"  
  consultancy_project$`Degree program`[consultancy_project$`Degree program` == "BSc (Hons) in Nursing"] <- "Nursing"
  consultancy_project$`Degree program`[consultancy_project$`Degree program` == "BSc (Hons) Medical Laboratory Sciences"] <- "Laboratory Science"
  consultancy_project$`Degree program`[consultancy_project$`Degree program` == "Optomery"] <- "Optometry"
  consultancy_project$`Degree program`[consultancy_project$`Degree program` == "BSc. (Hons) in BSc (Hons) in Nursing"] <- "Nursing"
  
  #Mental health Condition
  counts_mental<-table(well_being$`mental health condition`)
  
  df_mental<- data.frame(Category = names(counts_mental), Count = as.numeric(counts_mental))
  
  
  ggplot(df_mental, aes(x = Category, y = Count)) +
    geom_bar(stat = "identity", fill = "steelblue") +
    geom_text(aes(label = Count), vjust = -0.5, size = 3) +
    ggtitle("Bar Chart of Mental Health Condition") +
    xlab("Mental Health Condition") +
    ylab("Counts") +
    theme_minimal()   
  
  
  #First_time_in_hostel
  counts_firsttime<-table(well_being$`First time in hostel`)
  
  df_firsttime<- data.frame(Category = names(counts_firsttime), Count = as.numeric(counts_firsttime))
  
  
  ggplot(df_firsttime, aes(x = Category, y = Count)) +
    geom_bar(stat = "identity", fill = "steelblue") +
    geom_text(aes(label = Count), vjust = -0.5, size = 3) +
    ggtitle("Bar Chart of First Time in Hostel") +
    xlab("First Time in Hostel") +
    ylab("Counts") +
    theme_minimal()   
  
  
  hist(consultancy_project$`Homesickness score`,main='Histogram of Homesickness Scale', xlab='Homesickness scale') 
  hist(consultancy_project$`Well-Being Scale`,main='Histogtram of Well_being scale', xlab='Well-Being scale') 
  
  
  median(well_being$`Homesickness score`)
  median(well_being$`Well-Being Scale`)
  
  Homesickness1<-vector(mode="numeric", length= 236)
  consultancy_project<-cbind(consultancy_project,Homesickness1)
  head(consultancy_project)
  colnames(consultancy_project)
  for(i in 1:236){
  if((consultancy_project[i,"Homesickness score"])<60){
    consultancy_project[i,"Homesickness1"]=0
  }else{
    consultancy_project[i,"Homesickness1"]=1
  }
  }
  library(tidyverse)
  count(consultancy_project,Homesickness1)
  p_homesickness<-140/236
  
  well_being2<-vector(mode="numeric", length= 236)
  consultancy_project<-cbind(consultancy_project,well_being2)
 
  for(i in 1:236){
    if((consultancy_project[i,"Well-Being Scale"])<45){
      consultancy_project[i,"well_being2"]=0
    }else{
      consultancy_project[i,"well_being2"]=1
    }
  }
  consultancy_project <-consultancy_project[ , !duplicated(names(consultancy_project))]
  count(consultancy_project,well_being2)
  p_well_being<-137/236
  
  library(VGAM)
   model1H<-glm(Homesickness1~Age,data=consultancy_project,family="binomial")
  model2H<-glm(Homesickness1~Gender,data=consultancy_project,family="binomial")
  model3H<-glm(Homesickness1~Nationality,data=consultancy_project,family="binomial")
  model4H<-glm(Homesickness1~Religion,data=consultancy_project,family="binomial")
  model5H<-glm(Homesickness1~`Academic year`,data=consultancy_project,family="binomial")
  model6H<-glm(Homesickness1~`Degree program`,data=consultancy_project,family="binomial")
  model7H<-glm(Homesickness1~`First time in hostel`,data=consultancy_project,family="binomial")
  model8H<-glm(Homesickness1~`Distance from home`,data=consultancy_project,family="binomial")
  model9H<-glm(Homesickness1~`Visiting home`,data=consultancy_project,family="binomial")
  model10H<-glm(Homesickness1~`mental health condition`,data=consultancy_project,family="binomial")
  
  pchisq(2.7,1,lower.tail = FALSE)
  
  model1w<-glm(well_being2~Age,data=consultancy_project,family="binomial")
  model2w<-glm(well_being2~Gender,data=consultancy_project,family="binomial")
  model3w<-glm(well_being2~Nationality,data=consultancy_project,family="binomial")
  model4w<-glm(well_being2~Religion,data=consultancy_project,family="binomial")
  model5w<-glm(well_being2~`Academic year`,data=consultancy_project,family="binomial")
  model6w<-glm(well_being2~`Degree program`,data=consultancy_project,family="binomial")
  model7w<-glm(well_being2~`First time in hostel`,data=consultancy_project,family="binomial")
  model8w<-glm(well_being2~`Distance from home`,data=consultancy_project,family="binomial")
  model9w<-glm(well_being2~`Visiting home`,data=consultancy_project,family="binomial")
  model10w<-glm(well_being2~`mental health condition`,data=consultancy_project,family="binomial")
  
  pchisq(12.9,3,lower.tail = FALSE)
  pchisq(6.3,2,lower.tail = FALSE)
  
  model11w<-glm(well_being2~`Academic year`+Age,data=consultancy_project,family="binomial")
  model12w<-glm(well_being2~`Academic year`+Gender,data=consultancy_project,family="binomial")
  model13w<-glm(well_being2~`Academic year`+Nationality,data=consultancy_project,family="binomial")
  model14w<-glm(well_being2~`Academic year`+Religion,data=consultancy_project,family="binomial")
  model15w<-glm(well_being2~`Academic year`+`Degree program`,data=consultancy_project,family="binomial")
  model16w<-glm(well_being2~`Academic year`+`First time in hostel`,data=consultancy_project,family="binomial")
  model17w<-glm(well_being2~`Academic year`+`Distance from home`,data=consultancy_project,family="binomial")
  model18w<-glm(well_being2~`Academic year`+`Visiting home`,data=consultancy_project,family="binomial")
  model19w<-glm(well_being2~`Academic year`+`mental health condition`,data=consultancy_project,family="binomial")
  
  pchisq(3.6,4,lower.tail = FALSE)
  unique(predictions)
  
  #randomforest
  set.seed(123)
  ind<-sample(2, nrow(consultancy_project), replace=TRUE, prob=c(0.7, 0.3))
  trainData<- consultancy_project[ind==1,]    
  testData <-consultancy_project[ind==2,]
  library(randomForest)
  
  names(trainData) <- make.names(names(trainData))
  trainData$Homesickness1<-as.factor(trainData$Homesickness1)
  testData$Homesickness1<-as.factor(testData$Homesickness1)
  rf<-randomForest(Homesickness1~Age+Gender+Nationality+Religion+Degree.program+First.time.in.hostel+Distance.from.home+Academic.year+Visiting.home+mental.health.condition, data=trainData, ntree=100)
  print(rf)
  summary(rf)
   names(testData) <- make.names(names(testData))
  
  Pred <-predict(rf, newdata=testData)
  table(Pred, testData$Homesickness1)  
  library(caret)    
  library(e1071) 
  
  confusionMatrix(Pred,reference = testData$Homesickness1) 
  varImp(rf)
  varImpPlot(rf)
  trainData$Homesickness1<-as.factor(trainData$Homesickness1)
  testData$Homesickness1<-as.factor(testData$Homesickness1)
  rf<-randomForest(Homesickness1~Age+Gender+Nationality+Religion+Degree.program+First.time.in.hostel+Distance.from.home+Academic.year+Visiting.home+mental.health.condition, data=trainData, ntree=100)
  print(rf)
  
  
  Pred <-predict(rf, newdata=testData)
  table(Pred, testData$Homesickness1)  
   library(caret)    
  library(e1071) 
  
  confusionMatrix(Pred,reference = testData$Homesickness1) 
  trainData$well_being2<-as.factor(trainData$well_being2)
  testData$well_being2<-as.factor(testData$well_being2)
  rf1<-randomForest(well_being2~Age+Gender+Nationality+Religion+Degree.program+First.time.in.hostel+Distance.from.home+Academic.year+Visiting.home+mental.health.condition, data=trainData, ntree=100)
  confusionMatrix(Pred1,reference = testData$well_being2) 
  Pred1 <-predict(rf1, newdata=testData)
  table(Pred1, testData$well_being2)
  
  varImp(rf1)
  varImpPlot(rf1)
  
  
  ##binary logistic models
  full_model <- glm(Homesickness1 ~ Age+Gender+Nationality+Religion+`Degree program`+`First time in hostel`+`Distance from home`+`Academic year`+`Visiting home`+`mental health condition`, data = consultancy_project, family = binomial)
  null_model <- glm(Homesickness1 ~ 1, data = consultancy_project, family = binomial)
  
  # Forward selection using step
  forward_model <- step(null_model, 
                        scope = list(lower = null_model, upper = full_model),
                        direction = "forward")
  
  # Summary of the selected model
  summary(forward_model)
  pred_probs <- predict(forward_model, newdata = testData, type = "response")
 Pred3<- ifelse(pred_probs > 0.5,1,0)
  table(Pred3, testData$Homesickness1) 
  Pred3<-as.factor(Pred3)
  
  confusionMatrix(Pred3,reference = testData$Homesickness1)
  
  
  
  
  full_model1 <- glm(well_being2 ~ Age+Gender+Nationality+Religion+`Degree.program`+`First.time.in.hostel`+`Distance.from.home`+`Academic.year`+`Visiting.home`+`mental.health.condition`, data = trainData, family = binomial)
  null_model1 <- glm(well_being2 ~ 1, data = trainData, family = binomial)
  
  # Forward selection using step
  forward_model1 <- step(null_model1, 
                        scope = list(lower = null_model1, upper = full_model1),
                        direction = "forward")
  
  # Summary of the selected model
  summary(forward_model1)
  pred_probs2 <- predict(forward_model1, newdata = testData, type = "response")
  Pred2<- ifelse(pred_probs > 0.5, 1, 0)
  table(Pred2, testData$well_being2) 
  Pred2<-as.factor(Pred2)
  
  confusionMatrix(Pred2,reference = testData$well_being2)
  
  #classification trees
  library(rpart)
  attach(trainData)
 Tree<-rpart(Homesickness1~Age+Gender+Nationality+Religion+Degree.program+First.time.in.hostel+Distance.from.home+Academic.year+Visiting.home+mental.health.condition,data=trainData,minsplit=1,cp=0)
 
 Pred4 <-predict(Tree, newdata=testData,type="class")
 Pred4<-as.factor(Pred4)
 table(Pred4, testData_new$Homesickness1)
 testData_new$Homesickness1<-as.factor(testData$Homesickness1)
 Pred4<- ifelse(Pred4 ==1, 2, 1)
 confusionMatrix(Pred4,reference = testData$Homesickness1)
 testData_new<-testData[-1,]
 length(Pred4)
 Tree1<-rpart(well_being2~Age+Gender+Nationality+Religion+Degree.program+First.time.in.hostel+Distance.from.home+Academic.year+Visiting.home+mental.health.condition,data=trainData,minsplit=1,cp=0)
 
 Pred5 <-predict(Tree1, newdata=testData,type="class")
 Pred5<-as.factor(Pred4)

 testData_new$well_being2<-as.factor(testData_new$well_being2)
 
 confusionMatrix(Pred5,reference = testData$well_being2)
varImp(Tree1)
varImpPlot(Tree1)
   