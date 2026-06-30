if(!require(tidyverse)) install.packages("tidyverse", repos = "http://cran.us.r-project.org")
if(!require(caret)) install.packages("caret", repos = "http://cran.us.r-project.org")
install.packages("Rtools")
install.packages(c("tidyverse","caret","knitr","readxl","ggplot2"))
install.packages("lubridate")
install.packages(pkgs = "caret", 
                 dependencies = c("Depends", "Imports"))
install.packages(" tidyr")
install.packages("e1071")
install.packages(c("corrplot","car","randomForest","themis"))
install.packages("smotefamily")
install.packages(c("pROC","party"))
install.packages1("caTools")
install.packages(c("gbm","earth","mda"))


# Introduction
### My task is to analyse the motor claims dataset and build a machine 
### learning algorithm to accurately predict whether a claim will 
### occur. This dataset has a prevalence of around 93.6%, with most 
### policies not having a claim occurring. This leaves only 6.4% of 
### the data where policies have claims. Claims occurring are denoted 
### as “1” and claims not occurring are denoted as “0”

### For context, the overall accuracy of a model is the percentage 
### of times it predicts the correct outcome. The sensitivity of a 
### model is the percentage of accurately predicting a claim 
### occurring. The specificity of a model is the percentage of 
### accurately predicting when a claim does not occur. For example, 
### the model can predict that no claims occur for each policy. 
### The model will have 94% overall accuracy and therefore will have
### 94% specificity. However, it will have 0% sensitivity. Therefore,
### it is important not only to assess the overall accuracy of the 
### models used but also their sensitivity and specificity.

# Method
### Due to the low claim prevalence and the dataset size of 
### 58,592 rows,, I split 80% for training and 20% for testing, 
### acknowledging data limitations that affect the model's 
### effectiveness.

### A machine learning algorithm is evaluated on how it performs in 
### the real world with completely new datasets. However, when 
### developing an algorithm, we usually have a dataset for which we 
### know the outcomes. Therefore, to mimic the ultimate evaluation 
### process, we typically split the data into two parts and treat one
### as if we don't know the outcome. We stop pretending we don't know
### the outcome to evaluate the algorithm, but only after we are 
### finished constructing it. We refer to the group for which we 
### know the outcome, and use it to develop the algorithm, as the 
### training set. We refer to the group for which we pretend we 
### don't know the outcome as the test set.

### I reviewed each of the forty-three (43) features. I used minimum 
### and maximum values, the mean and standard deviation, and other 
### analyses and plots to examine the variables for each feature, 
### using both plots and numeric data to examine the numbers for 
### each category and the outcome. Moreover, I examined the 
### correlation between each feature and the outcome. The 
### correlation values were low for this dataset, so I focused on 
### the five most correlated features.  The correlation values for
### these features vary from ±7% to ±1.3%. Below are these features.

### Policy tenure: 0.07922256
### Age of car: -0.03380184
### Age of policyholder: 0.02358568
### Population density: -0.01789058
### Max torque: -0.01299697

### There were four other features with correlation values ranging 
### from ±1 % to ±1.29%. The other features had correlation values 
### below ±1%. 

### Given the low correlation values of the top features, it was 
### challenging to expect high model performance. Yet, I proceeded 
### to evaluate the models to understand their limitations. 

### For each machine learning algorithm, I used the top 5, top 4, 
### top 3, top 2 and the most correlated feature to the outcome 
### variable to obtain a beneficial overall accuracy, sensitivity 
### and specificity. Below are the machine learning algorithms used. I preferred these models because they yield useful results when the outcome variable is categorical.

### Conditional Inference Tree (ctree)
### Boosted Logistic Regression (LogitBoost)
### Random Forest (rf)
### Stochastic Gradient Boosting (gbm)
### Flexible Discriminant Analysis (fda)
### CART (rpart)
### Bagged CART (treebag)

### Loading libraries

library(smotefamily)
library(corrplot)
library(car)
library(randomForest)
library(tidyr)
library(tidyverse)
library(caret)
library(stringr)
library(lubridate)
library(knitr)
library(readxl)
library(e1071)
library(ggplot2)
library(pROC)
library(themis)
library(earth)
library (mda)

### Load dataset
motor_claims<-read_excel("motor_claims.xlsx")

### Proportion of Data for the outcome variable

prop.table(table(motor_claims$is_claim))


### Number of rows in dataset
nrow(motor_claims)

### Split data into training and testing set
test_index<- createDataPartition(y=motor_claims$is_claim, 
                                 times = 1, p = 0.2,list = FALSE)

train<- motor_claims[-test_index,]
test<-motor_claims[test_index,]



# Analysing training set
# Proportion of claims
prop.table(table(train$is_claim))

# Policy ID (policy_id)
### There were no duplicates found in this feature.As such, 
### I will not analyse this feature.

anyDuplicated(train$policy_id)
class(train$policy_id)

# Policy Tenure (policy_tenure)

### Class of feature
class(train$policy_tenure)

### Histogram of feature

hist(train$policy_tenure)

### Minimum value of feature
min(train$policy_tenure)

### Maximum value of feature
max(train$policy_tenure)

### Mean of feature
mean(train$policy_tenure)

### Standard deviation of feature
sd(train$policy_tenure)

### Correlation of feature to outcome, is_claim
cor.test(train$policy_tenure,train$is_claim)

### Plot of feature to outcome, is_claim
train%>%ggplot()+
  geom_point(aes(x=policy_tenure,y=is_claim, col=is_claim))

### Top 10 values of feature when is_claim is 1
train%>%group_by(policy_tenure)%>%
  filter(is_claim=="1")%>%arrange(desc(policy_tenure))%>%
  pull(policy_tenure)%>%head(n=10)

### Top 10 values of feature when is_claim is 0
train%>%group_by(policy_tenure)%>%
  filter(is_claim=="0")%>%arrange(desc(policy_tenure))%>%
  pull(policy_tenure)%>%head(n=10)

# Age of Car (age_of_car)
### This feature was normalised by the owner of this dataset.

### Class of this feature
class(train$age_of_car)

### Histogram of this feature
hist(train$age_of_car)

### Minimum and maximum value of this feature
min(train$age_of_car)
max(train$age_of_car)

### Mean of feature
mean(train$age_of_car)

### Standard deviation of feature
sd(train$age_of_car)

### Plot of age_of_car and with is_claim
train%>%ggplot()+
  geom_point(aes(x=age_of_car,y=is_claim, col=is_claim))

### Top 10 values of feature when is_claim is 1.
train%>%group_by(age_of_car)%>%
  filter(is_claim=="1")%>%arrange(desc(age_of_car))%>%
  pull(age_of_car)%>%head(n=10)

### Top 10 values of feature when is_claim is 0.
train%>%group_by(age_of_car)%>%
  filter(is_claim=="0")%>%arrange(desc(age_of_car))%>%
  pull(age_of_car)%>%head(n=10)

### Correlation of feature to outcome, is_claim.
cor.test(train$age_of_car,train$is_claim)

# Age of Policyholder (age_of_policyholder)
### This feature was normalised by the owner 

### Claim of feature.
class(train$age_of_policyholder)

### Histogram of feature
hist(train$age_of_policyholder)

### Minimum and Maximum value of feature
min(train$age_of_policyholder)
max(train$age_of_policyholder)

### Mean of feature
mean(train$age_of_policyholder)

### Standard deviation of feature
sd(train$age_of_policyholder)

### Plot of feature and outcome, is_claim.
train%>%ggplot()+
  geom_point(aes(x=age_of_policyholder,y=is_claim, col=is_claim))

### Top 10 values of feature when is_claim is 1.
train%>%group_by(age_of_policyholder)%>%
  filter(is_claim=="1")%>%arrange(desc(age_of_policyholder))%>%
  pull(age_of_policyholder)%>%max()

### Top 10 values of feature when is_claim is 1.
train%>%group_by(age_of_policyholder)%>%
  filter(is_claim=="1")%>%arrange(desc(age_of_policyholder))%>%
  pull(age_of_policyholder)%>%head(n=10)

### Least 10 values of feature when is_claim is 1.
train%>%group_by(age_of_policyholder)%>%
  filter(is_claim=="1")%>%arrange(desc(age_of_policyholder))%>%
  pull(age_of_policyholder)%>%tail(n=10)

### Top 10 values of feature when is_claim is 0.
train%>%group_by(age_of_policyholder)%>%
  filter(is_claim=="0")%>%arrange(desc(age_of_policyholder))%>%
  pull(age_of_policyholder)%>%head(n=10)

### Least 10 values of feature when is_claim is 0.
train%>%group_by(age_of_policyholder)%>%
  filter(is_claim=="0")%>%arrange(desc(age_of_policyholder))%>%
  pull(age_of_policyholder)%>%tail(n=10)

### Correlation of this feature to outcome, is_claim.
cor.test(train$age_of_policyholder,train$is_claim)

# Area Cluster (area_cluster)
### Class of feature
class(train$area_cluster)

### Plot of this feature and outcome, is_claim
train%>%ggplot(aes(area_cluster))+
  geom_bar()+
  facet_grid(is_claim~.)

### To show the minority groups where is_claim is 1
train%>%group_by(area_cluster)%>%
  filter(area_cluster%in%c("C15","C16","C17","C18",
                           "C20","C21","C22","C4","C6") & is_claim=="1")%>%
  summarise(n=n())

train%>%group_by(area_cluster)%>%filter(is_claim==1)%>%
  summarise(n=n())

### Numbers grouped by this feature and is_claim
train%>%group_by(area_cluster, is_claim)%>% summarise(n=n())

### Correlation between this feature and population_density
cor.test(rank(train$area_cluster), train$population_density)

### Correlation between this feature and outcome, is_claim.
cor.test(rank(train$area_cluster), train$is_claim)

# Population Density (population_density)
### Class of feature
class(train$population_density)

### Histogram of feature
hist(train$population_density)
min(train$population_density)
max(train$population_density)
mean(train$population_density)
sd(train$population_density)

### Plot of population density and is_claim
train%>%ggplot(aes(population_density))+
  geom_bar()+
  facet_grid(is_claim~.)+
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

### Total numbers group by population_density and is_claim.
train%>%group_by(population_density, is_claim)%>%
  summarise(n=n())%>%view()

### Mean, standard deviation, maximum and minimum values of feature when is_claim is 1.
train%>%filter(is_claim==1) %>%
  summarise(mean=mean(population_density), sd=sd(population_density),
            max=max(population_density),min=min(population_density))

### Mean, standard deviation, maximum and minimum values of feature when is_claim is 0.
train%>%filter(is_claim==0) %>%
  summarise(mean=mean(population_density), sd=sd(population_density),
            max=max(population_density),min=min(population_density))

### Correlation of population_density and is_claim.
cor.test(train$population_density, train$is_claim)

# Make of Vehicle (make)
### Class of feature
class(train$make)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(make))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number by each make by outcome, is_claim.
train%>%group_by(make, is_claim)%>%
  summarise(n=n())%>%arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(train$make,train$is_claim)

# Vehicle Segment (segment)
### Class of feature
class(train$segment)

### Plot of this feature and the outcome, is_claim.
train%>%ggplot(aes(segment))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of each segment by the outcome, is_claim.
train%>%group_by(segment,is_claim)%>%summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature and the outcome, is_claim.
cor.test(rank(train$segment),train$is_claim)

# Vehicle Model (model)
### Class of feature
class(train$model)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(model))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of each model by the outcome, is_claim.
train%>%group_by(model,is_claim)%>%summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$model),train$is_claim)

# Fuel Type (fuel_type)
### Class of this feature
class(train$fuel_type)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(fuel_type))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of each fuel type by the outcome, is_claim.
train%>%group_by(fuel_type, is_claim)%>%summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$fuel_type),train$is_claim)

# Vehicle Max torque (max_torque)
### Class of this feature
class(train$max_torque)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(max_torque))+
  geom_bar()+
  facet_grid(is_claim~.)+
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

### Number of each max torque by the outcome, is_claim.
train%>%group_by(max_torque,is_claim)%>%summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$max_torque),train$is_claim)

# Vehicle maximum power (max_power)
### Class of this feature.
class(train$max_power)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(max_power))+
  geom_bar()+
  facet_grid(is_claim~.)+
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

### Number of each max power by the outcome, is_claim.
train%>%group_by(max_power,is_claim)%>%summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$max_power),train$is_claim)

# Engine Type (engine_type)
### Class of this feature.
class(train$engine_type)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(engine_type))+
  geom_bar()+
  facet_grid(is_claim~.)+
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

### Number of each engine type by the outcome, is_claim.
train%>%group_by(engine_type,is_claim)%>%summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$engine_type),train$is_claim)

# No. of Airbags per Vehicle (Airbags)
### Class of this feature.
class(train$airbags)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(airbags))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of airbags per vehicle by the outcome, is_claim.
train%>%group_by(airbags,is_claim)%>%summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$airbags),train$is_claim)

# Electric Stability Control (ESC) present (is_esc)
### Class of this feature.
class(train$is_esc)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_esc))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of airbags per vehicle by the outcome, is_claim.
train%>%group_by(airbags, is_claim)%>%summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_esc),train$is_claim)

# Is adjustable steering present (is_adjustable_steering)
### Class of this feature.
class(train$is_adjustable_steering)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_adjustable_steering))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with adjustable steering by the outcome, is_claim.
train%>%group_by(is_adjustable_steering,is_claim)%>%
  summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_adjustable_steering),train$is_claim)

# Tire Pressure Monitoring System Present (is_tpms)
### Class of this feature.
class(train$is_tpms)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_tpms))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with tire pressure monitoring systems by the outcome, is_claim.
train%>%group_by(is_tpms, is_claim)%>%summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_tpms),train$is_claim)

# Vehicles with parking sensors (is_parking_sensors)
### Class of this feature.
class(train$is_parking_sensors)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_parking_sensors))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with parking sensors by the outcome, is_claim.
train%>%group_by(is_parking_sensors, is_claim)%>%
  summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_parking_sensors),train$is_claim)

# Vehicles with parking cameras (is_parking_camera)
### Class of this feature.
class(train$is_parking_camera)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_parking_camera))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with parking cameras by the outcome, is_claim.
train%>%group_by(is_parking_camera)%>%summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_parking_camera),train$is_claim)

# Vehicle rear brakes type (rear_brakes_type)
### Class of this feature.
class(train$rear_brakes_type)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(rear_brakes_type))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of each rear brake type by the outcome, is_claim.
train%>%group_by(rear_brakes_type,is_claim)%>%summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$rear_brakes_type),train$is_claim)

# Displacement
### Class of this feature.
class(train$displacement)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(displacement))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles per displacement by the outcome, is_claim.
train%>%group_by(displacement,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$displacement),train$is_claim)

# No. of engine cylinders per vehicle (cylinder)
### Class of this feature.
class(train$cylinder)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(cylinder))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of engine cylinders per vehicle by the outcome, is_claim.
train%>%group_by(cylinder,is_claim)%>%summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(train$cylinder,train$is_claim)

# Transmission type per vehicle (transmission_type)
### Class of this feature.
class(train$transmission_type)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(transmission_type))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles per transmission type by the outcome, is_claim.
train%>%group_by(transmission_type,is_claim)%>%summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$transmission_type),train$is_claim)

# No. of gears per vehicle (gear_box)
### Class of this feature.
class(train$gear_box)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(gear_box))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of gears per vehicle by the outcome, is_claim.
train%>%group_by(gear_box,is_claim)%>%summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$gear_box),train$is_claim)

# Steering Type per Vehicle (steering_type)
### Class of this feature
class(train$steering_type)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(steering_type))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles per steering type by the outcome, is_claim.
train%>%group_by(steering_type,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$steering_type),train$is_claim)

# Turning radius per vehicle (turning_radius)
### Class of this feature.
class(train$turning_radius)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(turning_radius))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles per turning radius by the outcome, is_claim.
train%>%group_by(turning_radius,is_claim)%>% summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$turning_radius),train$is_claim)

# Length of vehicle in millimetres (length)
### Class of this feature
class(train$length)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(length))+
  geom_bar()+
  facet_grid(is_claim~.)

### Length of vehicle by the outcome, is_claim.
train%>%group_by(length,is_claim)%>% summarise(n=n())%>%
  arrange(desc(n))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$length),train$is_claim)

# Width of vehicle in millimetres (width)
### Class of this feature.
class(train$width)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(width))+
  geom_bar()+
  facet_grid(is_claim~.)

### Width of vehicle by the outcome, is_claim.
train%>%group_by(width,is_claim)%>% summarise(n=n())%>%
  arrange(desc(n=n()))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$width),train$is_claim)

# Height of vehicle (height)
### Class of this feature.
class(train$height)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(height))+
  geom_bar()+
  facet_grid(is_claim~.)

### Height of vehicle by the outcome, is_claim.
train%>%group_by(height,is_claim)%>% summarise(n=n())%>%
  arrange(desc(n=n()))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$height),train$is_claim)

# Gross weight by vehicle (gross_weight)
### Class of this feature
class(train$gross_weight)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(gross_weight))+
  geom_bar()+
  facet_grid(is_claim~.)

### Vehicle gross Weight by the outcome, is_claim.
train%>%group_by(gross_weight,is_claim)%>% summarise(n=n())%>%
  arrange(desc(n=n()))

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$gross_weight),train$is_claim)

# Vehicles with front fog lights (is_front_fog_lights)
### Class of this feature.
class(train$is_front_fog_lights)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_front_fog_lights))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with front fog lights by the outcome, is_claim.
train%>%group_by(is_front_fog_lights,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_front_fog_lights),train$is_claim)

# Vehicles with rear window wiper (is_rear_window_wiper)
### Class of this feature.
class(train$is_rear_window_wiper)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_rear_window_wiper))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with rear window wiper by the outcome, is_claim.
train%>%group_by(is_rear_window_wiper,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_rear_window_wiper), train$is_claim)

# Vehicles with rear window washers (is_rear_window_washer)
### Class of this feature.
class(train$is_rear_window_washer)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_rear_window_washer))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with rear window washers by the outcome, is_claim.
train%>%group_by(is_rear_window_washer,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_rear_window_wiper),train$is_claim)

# Vehicles with rear window defoggers (is_rear_window_defogger)
### Class of this feature.
class(train$is_rear_window_defogger)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_rear_window_defogger))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with rear window defoggers by the outcome, is_claim.
train%>%group_by(is_rear_window_defogger,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_rear_window_defogger),train$is_claim)

# Vehicles with brake assist (is_brake_assist)
### Class of this feature.
class(train$is_brake_assist)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_brake_assist))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with brake assist by the outcome, is_claim.
train%>%group_by(is_brake_assist,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_brake_assist),train$is_claim)

# Vehicles with power door locks (is_power_door_locks)
### Class of this feature.
class(train$is_power_door_locks)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_power_door_locks))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with power door locks by the outcome, is_claim.
train%>%group_by(is_power_door_locks,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_power_door_locks),train$is_claim)

# Vehicles with central locking (is_central_locking)
### Class of this feature
class(train$is_central_locking)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_central_locking))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with central locking by the outcome, is_claim.
train%>%group_by(is_central_locking,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_central_locking),train$is_claim)

# Vehicles with Power Steering (is_power_steering)
### Class of this feature
class(train$is_power_steering)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_power_steering))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with power steerin by the outcome, is_claim.
train%>%group_by(is_power_steering,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_power_steering),train$is_claim)

# Vehicles with adjustable driver seat height 
# (is_driver_seat_height_adjustable
### Class of this feature.
class(train$is_driver_seat_height_adjustable)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_driver_seat_height_adjustable))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with adjustable driver seat height by the outcome, is_claim.
train%>%group_by(is_driver_seat_height_adjustable,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_driver_seat_height_adjustable),train$is_claim)

# Vehicles with Day & Night Rear View Mirror (is_day_night_rear_view_mirror)
### Class of this feature.
class(train$is_day_night_rear_view_mirror)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_day_night_rear_view_mirror))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with day and night rear view mirror by the outcome, is_claim.
train%>%group_by(is_day_night_rear_view_mirror,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_day_night_rear_view_mirror),train$is_claim)

# Vehicles with Engine Check Warning (is_ecw)
### Class of this feature.
class(train$is_ecw)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_ecw))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with engine check light warning by the outcome, is_claim.
train%>%group_by(is_ecw, is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_ecw),train$is_claim)

# Vehicles with a Speed Alert System (is_speed_alert)
### Class of this feature.
class(train$is_speed_alert)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(is_speed_alert))+
  geom_bar()+
  facet_grid(is_claim~.)

### Number of vehicles with a speed alert system by the outcome, is_claim.
train%>%group_by(is_speed_alert,is_claim)%>% summarise(n=n())

### Correlation of this feature with the outcome, is_claim.
cor.test(rank(train$is_speed_alert),train$is_claim)

# New Car Assessment Program (NCAP) Safety Rating (ncap_rating)
### Class of this feature.
class(train$ncap_rating)

### Plot of this feature with the outcome, is_claim.
train%>%ggplot(aes(ncap_rating))+
  geom_bar()+
  facet_grid(is_claim~.)

### NCAP rating per vehicle by the outcome, is_claim.
train%>%group_by(ncap_rating,is_claim)%>% summarise(n=n())%>%
  arrange(desc(n=(n)))

### Correlation of this feature with the outcome, is_claim.
cor.test(train$ncap_rating,train$is_claim)

# Evaluating Data using Machine Learning Algorithms
###  Training and Test Set for the top five correlated features

new_train5<-train%>%select(policy_tenure, age_of_car, 
                           age_of_policyholder, population_density, max_torque, 
                           is_claim)
is_claimf5<-as.factor(new_train5$is_claim)
new_train5<-data.frame(new_train5,is_claimf5)
new_train5<-new_train5%>%select(-is_claim)
new_train5<-new_train5%>%rename(is_claim=is_claimf5)

new_train5 <- na.omit(new_train5)

new_train5$is_claim <- factor(
  new_train5$is_claim,
  levels = c(1,0),
  labels = c("Yes", "No"))

new_test5<-test%>%select(policy_tenure, age_of_car, 
                         age_of_policyholder, population_density, max_torque, 
                         is_claim)
is_claimf5<-as.factor(new_test5$is_claim)
new_test5<-data.frame(new_test5,is_claimf5)
new_test5<-new_test5%>%select(-is_claim)
new_test5<-new_test5%>%rename(is_claim=is_claimf5)

new_test5 <- na.omit(new_test5)

new_test5$is_claim <- factor(new_test5$is_claim,
                             levels = c(1, 0),labels = c("Yes", "No"))

### Training and Test Set for the top four correlated features
new_train4<-train%>%select(policy_tenure, age_of_car, 
                           age_of_policyholder, population_density, is_claim)
is_claimf4<-as.factor(new_train4$is_claim)
new_train4<-data.frame(new_train4,is_claimf4)
new_train4<-new_train4%>%select(-is_claim)
new_train4<-new_train4%>%rename(is_claim=is_claimf4)

new_train4 <- na.omit(new_train4)

new_train4$is_claim <- factor(
  new_train4$is_claim,
  levels = c(1,0),
  labels = c("Yes", "No"))

new_test4<-test%>%select(policy_tenure, age_of_car, 
                         age_of_policyholder, population_density, is_claim)
is_claimf4<-as.factor(new_test4$is_claim)
new_test4<-data.frame(new_test4,is_claimf4)
new_test4<-new_test4%>%select(-is_claim)
new_test4<-new_test4%>%rename(is_claim=is_claimf4)

new_test4 <- na.omit(new_test4)

new_test4$is_claim <- factor(new_test4$is_claim,
                             levels = c(1, 0),labels = c("Yes", "No"))

### Training and Test Set for the top three correlated features
new_train3<-train%>%select(policy_tenure, age_of_car, 
                           age_of_policyholder, is_claim)
is_claimf3<-as.factor(new_train3$is_claim)
new_train3<-data.frame(new_train3,is_claimf3)
new_train3<-new_train3%>%select(-is_claim)
new_train3<-new_train3%>%rename(is_claim=is_claimf3)

new_train3 <- na.omit(new_train3)

new_train3$is_claim <- factor(
  new_train3$is_claim,
  levels = c(1,0),
  labels = c("Yes", "No"))

new_test3<-test%>%select(policy_tenure, age_of_car, 
                         age_of_policyholder, is_claim)
is_claimf3<-as.factor(new_test3$is_claim)
new_test3<-data.frame(new_test3,is_claimf3)
new_test3<-new_test3%>%select(-is_claim)
new_test3<-new_test3%>%rename(is_claim=is_claimf3)

new_test3 <- na.omit(new_test3)

new_test3$is_claim <- factor(new_test3$is_claim,
                             levels = c(1, 0),labels = c("Yes", "No"))

### Training and Test Set for the top two correlated features
new_train2<-train%>%select(policy_tenure, age_of_car,is_claim)
is_claimf2<-as.factor(new_train2$is_claim)
new_train2<-data.frame(new_train2,is_claimf2)
new_train2<-new_train2%>%select(-is_claim)
new_train2<-new_train2%>%rename(is_claim=is_claimf2)

new_train2 <- na.omit(new_train2)

new_train2$is_claim <- factor(
  new_train2$is_claim,
  levels = c(1,0),
  labels = c("Yes", "No"))

new_test2<-test%>%select(policy_tenure, age_of_car,is_claim)
is_claimf2<-as.factor(new_test2$is_claim)
new_test2<-data.frame(new_test2,is_claimf2)
new_test2<-new_test2%>%select(-is_claim)
new_test2<-new_test2%>%rename(is_claim=is_claimf2)

new_test2 <- na.omit(new_test2)

new_test2$is_claim <- factor(new_test2$is_claim,
                             levels = c(1, 0),labels = c("Yes", "No"))

### Training and Test Set for the top correlated feature
new_train1<-train%>%select(policy_tenure, is_claim)
is_claimf1<-as.factor(new_train1$is_claim)
new_train1<-data.frame(new_train1,is_claimf1)
new_train1<-new_train1%>%select(-is_claim)
new_train1<-new_train1%>%rename(is_claim=is_claimf1)

new_train1 <- na.omit(new_train1)

new_train1$is_claim <- factor(
  new_train1$is_claim,
  levels = c(1,0),
  labels = c("Yes", "No"))

new_test1<-test%>%select(policy_tenure, is_claim)
is_claimf1<-as.factor(new_test1$is_claim)
new_test1<-data.frame(new_test1,is_claimf1)
new_test1<-new_test1%>%select(-is_claim)
new_test1<-new_test1%>%rename(is_claim=is_claimf1)

new_test1 <- na.omit(new_test1)

new_test1$is_claim <- factor(new_test1$is_claim,
                             levels = c(1, 0),labels = c("Yes", "No"))

## TrControl for all the algorithims
ctrl <- trainControl(
  method = "cv",
  number = 5,
  sampling = "smote",
  classProbs = TRUE,
  summaryFunction = twoClassSummary)

## CART (rpart)
### Top five correlated features
train_rpart5 <- train(
  is_claim ~ .,
  data = new_train5,
  method = "rpart",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rpart5<- predict(train_rpart5, new_test5, type = "raw")

cm_rpart5<-confusionMatrix(y_hat_rpart5, new_test5$is_claim)

y_hat_rpart5p<- predict(train_rpart5, new_test5, type = "prob")
auc_rpart5 <- roc(new_test5$is_claim, y_hat_rpart5p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rpart5, print.auc = TRUE)

### Top four correlated features
train_rpart4 <- train(
  is_claim ~ .,
  data = new_train4,
  method = "rpart",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rpart4<- predict(train_rpart4, new_test4, type = "raw")

cm_rpart4<-confusionMatrix(y_hat_rpart4, new_test4$is_claim)

y_hat_rpart4p<- predict(train_rpart4, new_test4, type = "prob")
auc_rpart4 <- roc(new_test4$is_claim, y_hat_rpart4p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rpart4, print.auc = TRUE)

### Top three correlated features
train_rpart3 <- train(
  is_claim ~ .,
  data = new_train3,
  method = "rpart",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rpart3<- predict(train_rpart3, new_test3, type = "raw")

cm_rpart3 <-confusionMatrix(y_hat_rpart3, new_test3$is_claim)

y_hat_rpart3p<- predict(train_rpart3, new_test3, type = "prob")
auc_rpart3 <- roc(new_test3$is_claim, y_hat_rpart3p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rpart3, print.auc = TRUE)

### Top two correlated features
train_rpart2 <- train(
  is_claim ~ .,
  data = new_train2,
  method = "rpart",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rpart2<- predict(train_rpart2, new_test2, type = "raw")

cm_rpart2<-confusionMatrix(y_hat_rpart2, new_test2$is_claim)

y_hat_rpart2p<- predict(train_rpart2, new_test2, type = "prob")
auc_rpart2 <- roc(new_test2$is_claim, y_hat_rpart2p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rpart2, print.auc = TRUE)

### Top correlated feature
train_rpart1 <- train(
  is_claim ~ .,
  data = new_train1,
  method = "rpart",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rpart1<- predict(train_rpart1, new_test1, type = "raw")

cm_rpart1<-confusionMatrix(y_hat_rpart1, new_test1$is_claim)

y_hat_rpart1p<- predict(train_rpart1, new_test1, type = "prob")
auc_rpart1 <- roc(new_test1$is_claim, y_hat_rpart1p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rpart1, print.auc = TRUE)

## Bagged CART (treebag)
### Top five correlated features
train_treebag5 <- train(
  is_claim ~ .,
  data = new_train5,
  method = "treebag",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_treebag5<- predict(train_treebag5, new_test5, type = "raw")

cm_treebag5<-confusionMatrix(y_hat_treebag5, new_test5$is_claim)

y_hat_treebag5p<- predict(train_treebag5, new_test5, type = "prob")
auc_treebag5 <- roc(new_test5$is_claim, y_hat_treebag5p[, "Yes"], levels = c("Yes", "No"))
plot(auc_treebag5, print.auc = TRUE)

### Top four correlated features
train_treebag4 <- train(
  is_claim ~ .,
  data = new_train4,
  method = "treebag",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_treebag4<- predict(train_treebag4, new_test4, type = "raw")

cm_treebag4<-confusionMatrix(y_hat_treebag4, new_test4$is_claim)

y_hat_treebag4p<- predict(train_treebag4, new_test4, type = "prob")
auc_treebag4 <- roc(new_test4$is_claim, y_hat_treebag4p[, "Yes"], levels = c("Yes", "No"))
plot(auc_treebag4, print.auc = TRUE)

### Top three correlated features
train_treebag3 <- train(
  is_claim ~ .,
  data = new_train3,
  method = "treebag",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_treebag3<- predict(train_treebag3, new_test3, type = "raw")

cm_treebag3<-confusionMatrix(y_hat_treebag3, new_test3$is_claim)

y_hat_treebag3p<- predict(train_treebag3, new_test3, type = "prob")
auc_treebag3 <- roc(new_test3$is_claim, y_hat_treebag3p[, "Yes"], levels = c("Yes", "No"))
plot(auc_treebag3, print.auc = TRUE)

### Top two correlated features
train_treebag2 <- train(
  is_claim ~ .,
  data = new_train2,
  method = "treebag",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_treebag2<- predict(train_treebag2, new_test2, type = "raw")

cm_treebag2<-confusionMatrix(y_hat_treebag2, new_test2$is_claim)

y_hat_treebag2p<- predict(train_treebag2, new_test2, type = "prob")
auc_treebag2 <- roc(new_test2$is_claim, y_hat_treebag2p[, "Yes"], levels = c("Yes", "No"))
plot(auc_treebag2, print.auc = TRUE)

### Top correlated feature
train_treebag1 <- train(
  is_claim ~ .,
  data = new_train1,
  method = "treebag",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_treebag1<- predict(train_treebag1, new_test1, type = "raw")

cm_treebag1<-confusionMatrix(y_hat_treebag1, new_test1$is_claim)

y_hat_treebag1p<- predict(train_treebag1, new_test1, type = "prob")
auc_treebag1 <- roc(new_test1$is_claim, y_hat_treebag1p[, "Yes"], levels = c("Yes", "No"))
plot(auc_treebag1, print.auc = TRUE)

## Conditional Inference Tree (ctree)
### Top five correlated features
train_ctree5 <- train(
  is_claim ~ .,
  data = new_train5,
  method = "ctree",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_ctree5<- predict(train_ctree5, new_test5, type = "raw")

cm_ctree5<-confusionMatrix(y_hat_ctree5, new_test5$is_claim)

y_hat_ctree5p<- predict(train_ctree5, new_test5, type = "prob")
auc_ctree5 <- roc(new_test5$is_claim, y_hat_ctree5p[, "Yes"], levels = c("Yes", "No"))
plot(auc_ctree5, print.auc = TRUE)

### Top four correlated features
train_ctree4 <- train(
  is_claim ~ .,
  data = new_train4,
  method = "ctree",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_ctree4<- predict(train_ctree4, new_test4, type = "raw")

cm_ctree4<-confusionMatrix(y_hat_ctree4, new_test4$is_claim)

y_hat_ctree4p<- predict(train_ctree4, new_test4, type = "prob")
auc_ctree4 <- roc(new_test4$is_claim, y_hat_ctree4p[, "Yes"], levels = c("Yes", "No"))
plot(auc_ctree4, print.auc = TRUE)

### Top three correlated features
train_ctree3 <- train(
  is_claim ~ .,
  data = new_train3,
  method = "ctree",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_ctree3<- predict(train_ctree3, new_test3, type = "raw")

cm_ctree3<-confusionMatrix(y_hat_ctree3, new_test3$is_claim)

y_hat_ctree3p<- predict(train_ctree3, new_test3, type = "prob")
auc_ctree3 <- roc(new_test3$is_claim, y_hat_ctree3p[, "Yes"], levels = c("Yes", "No"))
plot(auc_ctree3, print.auc = TRUE)

### Top two correlated features
train_ctree2 <- train(
  is_claim ~ .,
  data = new_train2,
  method = "ctree",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_ctree2<- predict(train_ctree2, new_test2, type = "raw")

cm_ctree2<-confusionMatrix(y_hat_ctree2, new_test2$is_claim)

y_hat_ctree2p<- predict(train_ctree2, new_test2, type = "prob")
auc_ctree2 <- roc(new_test2$is_claim, y_hat_ctree2p[, "Yes"], levels = c("Yes", "No"))
plot(auc_ctree2, print.auc = TRUE)

### Top correlated feature used
train_ctree1 <- train(
  is_claim ~ .,
  data = new_train1,
  method = "ctree",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_ctree1<- predict(train_ctree1, new_test1, type = "raw")

cm_ctree1<-confusionMatrix(y_hat_ctree1, new_test1$is_claim)

y_hat_ctree1p<- predict(train_ctree1, new_test1, type = "prob")
auc_ctree1 <- roc(new_test1$is_claim, y_hat_ctree1p[, "Yes"], levels = c("Yes", "No"))
plot(auc_ctree1, print.auc = TRUE)

# Boosted Logistic Regression (LogitBoost)
### Top 5 correlated features
train_logitboost5 <- train(
  is_claim ~ .,
  data = new_train5,
  method = "LogitBoost",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_logitboost5<- predict(train_logitboost5,
                            new_test5, type = "raw")

cm_logitboost5<-confusionMatrix(y_hat_logitboost5, new_test5$is_claim)

y_hat_logitboost5p<- predict(train_logitboost5, new_test5, type = "prob")
auc_logitboost5 <- roc(new_test5$is_claim, y_hat_logitboost5p[, "Yes"], levels = c("Yes", "No"))
plot(auc_logitboost5, print.auc = TRUE)

### Top 4 correlated features

train_logitboost4 <- train(
  is_claim ~ .,
  data = new_train4,
  method = "LogitBoost",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_logitboost4<- predict(train_logitboost4,
                            new_test4, type = "raw")

cm_logitboost4<-confusionMatrix(y_hat_logitboost4, new_test4$is_claim)

y_hat_logitboost4p<- predict(train_logitboost4, new_test4, type = "prob")
auc_logitboost4 <- roc(new_test4$is_claim, y_hat_logitboost4p[, "Yes"], levels = c("Yes", "No"))
plot(auc_logitboost4, print.auc = TRUE)

### Top three correlated features
train_logitboost3 <- train(
  is_claim ~ .,
  data = new_train3,
  method = "LogitBoost",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_logitboost3<- predict(train_logitboost3,
                            new_test3, type = "raw")

cm_logitboost3<-confusionMatrix(y_hat_logitboost3, new_test3$is_claim)

y_hat_logitboost3p<- predict(train_logitboost3, new_test3, type = "prob")
auc_logitboost3 <- roc(new_test3$is_claim, y_hat_logitboost3p[, "Yes"], levels = c("Yes", "No"))
plot(auc_logitboost3, print.auc = TRUE)

### Top two correlated features
train_logitboost2 <- train(
  is_claim ~ .,
  data = new_train2,
  method = "LogitBoost",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_logitboost2<- predict(train_logitboost2,
                            new_test2, type = "raw")

cm_logitboost2<-confusionMatrix(y_hat_logitboost2, new_test2$is_claim)

y_hat_logitboost2p<- predict(train_logitboost2, new_test2, type = "prob")
auc_logitboost2 <- roc(new_test2$is_claim, y_hat_logitboost2p[, "Yes"], levels = c("Yes", "No"))
plot(auc_logitboost2, print.auc = TRUE)

### Top correlated feature
train_logitboost1 <- train(
  is_claim ~ .,
  data = new_train1,
  method = "LogitBoost",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_logitboost1<- predict(train_logitboost1,
                            new_test1, type = "raw")

cm_logitboost1<-confusionMatrix(y_hat_logitboost1, new_test1$is_claim)

y_hat_logitboost1p<- predict(train_logitboost1, new_test1, type = "prob")
auc_logitboost1 <- roc(new_test1$is_claim, y_hat_logitboost1p[, "Yes"], levels = c("Yes", "No"))
plot(auc_logitboost1, print.auc = TRUE)

## Stochastic Gradient Boosting (gbm)
### Top five correlated features
train_gbm5 <- train(
  is_claim ~ .,
  data = new_train5,
  method = "gbm",
  trControl = ctrl,
  metric = "ROC")

y_hat_gbm5<- predict(train_gbm5, new_test5, type = "raw")

cm_gbm5<-confusionMatrix(y_hat_gbm5, new_test5$is_claim)

y_hat_gbm5p<- predict(train_gbm5, new_test5, type = "prob")
auc_gbm5 <- roc(new_test5$is_claim, y_hat_gbm5p[, "Yes"], levels = c("Yes", "No"))
plot(auc_gbm5, print.auc = TRUE)

### Top four correlated features
train_gbm4 <- train(
  is_claim ~ .,
  data = new_train4,
  method = "gbm",
  trControl = ctrl,
  metric = "ROC")

y_hat_gbm4<- predict(train_gbm4, new_test4, type = "raw")

cm_gbm4<-confusionMatrix(y_hat_gbm4, new_test4$is_claim)

y_hat_gbm4p<- predict(train_gbm4, new_test4, type = "prob")
auc_gbm4 <- roc(new_test4$is_claim, y_hat_gbm4p[, "Yes"], levels = c("Yes", "No"))
plot(auc_gbm4, print.auc = TRUE)

### Top three correlated features
train_gbm3 <- train(
  is_claim ~ .,
  data = new_train3,
  method = "gbm",
  trControl = ctrl,
  metric = "ROC")

y_hat_gbm3<- predict(train_gbm3, new_test3, type = "raw")

cm_gbm3<-confusionMatrix(y_hat_gbm3, new_test3$is_claim)

y_hat_gbm3p<- predict(train_gbm3, new_test3, type = "prob")
auc_gbm3 <- roc(new_test3$is_claim, y_hat_gbm3p[, "Yes"], levels = c("Yes", "No"))
plot(auc_gbm3, print.auc = TRUE)

### Top two correlated features
train_gbm2 <- train(
  is_claim ~ .,
  data = new_train2,
  method = "gbm",
  trControl = ctrl,
  metric = "ROC")

y_hat_gbm2<- predict(train_gbm2, new_test2, type = "raw")

cm_gbm2<-confusionMatrix(y_hat_gbm2, new_test2$is_claim)

y_hat_gbm2p<- predict(train_gbm2, new_test2, type = "prob")
auc_gbm2 <- roc(new_test2$is_claim, y_hat_gbm2p[, "Yes"], levels = c("Yes", "No"))
plot(auc_gbm2, print.auc = TRUE)

### Top correlated feature
train_gbm1 <- train(
  is_claim ~ .,
  data = new_train1,
  method = "gbm",
  trControl = ctrl,
  metric = "ROC")

y_hat_gbm1<- predict(train_gbm1, new_test1, type = "raw")

cm_gbm1<-confusionMatrix(y_hat_gbm1, new_test1$is_claim)

y_hat_gbm1p<- predict(train_gbm1, new_test1, type = "prob")
auc_gbm1 <- roc(new_test1$is_claim, y_hat_gbm1p[, "Yes"], levels = c("Yes", "No"))
plot(auc_gbm1, print.auc = TRUE)

## Random Forest (rf)
### Top five correlated features
train_rf5 <- train(
  is_claim ~ .,
  data = new_train5,
  method = "rf",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rf5<- predict(train_rf5, new_test5, type = "raw")

cm_rf5<-confusionMatrix(y_hat_rf5, new_test5$is_claim)

y_hat_rf5p<- predict(train_rf5, new_test5, type = "prob")
auc_rf5 <- roc(new_test5$is_claim, y_hat_rf5p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rf5, print.auc = TRUE)

### Top four correlated features
train_rf4 <- train(
  is_claim ~ .,
  data = new_train4,
  method = "rf",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rf4<- predict(train_rf4, new_test4, type = "raw")

cm_rf4<-confusionMatrix(y_hat_rf4, new_test4$is_claim)

y_hat_rf4p<- predict(train_rf4, new_test4, type = "prob")
auc_rf4 <- roc(new_test4$is_claim, y_hat_rf4p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rf4, print.auc = TRUE)

### Top three correlated features
train_rf3 <- train(
  is_claim ~ .,
  data = new_train3,
  method = "rf",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rf3<- predict(train_rf3, new_test3, type = "raw")

cm_rf3<-confusionMatrix(y_hat_rf3, new_test3$is_claim)

y_hat_rf3p<- predict(train_rf3, new_test3, type = "prob")
auc_rf3 <- roc(new_test3$is_claim, y_hat_rf3p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rf3, print.auc = TRUE)

### Top two correlated features
train_rf2 <- train(
  is_claim ~ .,
  data = new_train2,
  method = "rf",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rf2<- predict(train_rf2, new_test2, type = "raw")

cm_rf2<-confusionMatrix(y_hat_rf2, new_test2$is_claim)

y_hat_rf2p<- predict(train_rf2, new_test2, type = "prob")
auc_rf2 <- roc(new_test2$is_claim, y_hat_rf2p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rf2, print.auc = TRUE)

### Top correlated feature
train_rf1 <- train(
  is_claim ~ .,
  data = new_train1,
  method = "rf",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rf1<- predict(train_rf1, new_test1, type = "raw")

cm_rf1<-confusionMatrix(y_hat_rf1, new_test1$is_claim)

y_hat_rf1p<- predict(train_rf1, new_test1, type = "prob")
auc_rf1 <- roc(new_test1$is_claim, y_hat_rf1p[, "Yes"], levels = c("Yes", "No"))
plot(auc_rf1, print.auc = TRUE)

## Flexible Discriminant Analysis (fda)
### Top five correlated features
train_fda5 <- train(
  is_claim ~ .,
  data = new_train5,
  method = "fda",
  trControl = ctrl,
  metric = "ROC")

y_hat_fda5<- predict(train_fda5, new_test5, type = "raw")

cm_fda5<-confusionMatrix(y_hat_fda5, new_test5$is_claim)

y_hat_fda5p<- predict(train_fda5, new_test5, type = "prob")
auc_fda5 <- roc(new_test5$is_claim, y_hat_fda5p[, "Yes"], levels = c("Yes", "No"))
plot(auc_fda5, print.auc = TRUE)

### Top four correlated features
train_fda4 <- train(
  is_claim ~ .,
  data = new_train4,
  method = "fda",
  trControl = ctrl,
  metric = "ROC")

y_hat_fda4<- predict(train_fda4, new_test4, type = "raw")

cm_fda4<-confusionMatrix(y_hat_fda4, new_test4$is_claim)

y_hat_fda4p<- predict(train_fda4, new_test4, type = "prob")
auc_fda4 <- roc(new_test4$is_claim, y_hat_fda4p[, "Yes"], levels = c("Yes", "No"))
plot(auc_fda4, print.auc = TRUE)

### Top three correlated features
train_fda3 <- train(
  is_claim ~ .,
  data = new_train3,
  method = "fda",
  trControl = ctrl,
  metric = "ROC")

y_hat_fda3<- predict(train_fda3, new_test3, type = "raw")

cm_fda3<-confusionMatrix(y_hat_fda3, new_test3$is_claim)

y_hat_fda3p<- predict(train_fda3, new_test3, type = "prob")
auc_fda3 <- roc(new_test3$is_claim, y_hat_fda3p[, "Yes"], levels = c("Yes", "No"))
plot(auc_fda3, print.auc = TRUE)

### Top two correlated features
train_fda2 <- train(
  is_claim ~ .,
  data = new_train2,
  method = "fda",
  trControl = ctrl,
  metric = "ROC")

y_hat_fda2<- predict(train_fda2, new_test2, type = "raw")

cm_fda2<-confusionMatrix(y_hat_fda2, new_test2$is_claim)

y_hat_fda2p<- predict(train_fda2, new_test2, type = "prob")
auc_fda2 <- roc(new_test2$is_claim, y_hat_fda2p[, "Yes"], levels = c("Yes", "No"))
plot(auc_fda2, print.auc = TRUE)

### Top correlated feature
train_fda1 <- train(
  is_claim ~ .,
  data = new_train1,
  method = "fda",
  trControl = ctrl,
  metric = "ROC")

y_hat_fda1<- predict(train_fda1, new_test1, type = "raw")

cm_fda1<-confusionMatrix(y_hat_fda1, new_test1$is_claim)

y_hat_fda1p<- predict(train_fda1, new_test1, type = "prob")
auc_fda1 <- roc(new_test1$is_claim, y_hat_fda1p[, "Yes"], levels = c("Yes", "No"))
plot(auc_fda1, print.auc = TRUE)

# Results of Machine Learning Algorithms
### The results of the models were underwhelming.
## Below are the results of each model.

### Function to extract metrics
extract_metrics <- function(cm) {
  data.frame(
    Accuracy    = cm$overall["Accuracy"],
    Sensitivity = cm$byClass["Sensitivity"],
    Specificity = cm$byClass["Specificity"]
  )
}

### Put all confusion matrices into a named list
cms <- list(
  rpart5 = cm_rpart5, rpart4 = cm_rpart4, rpart3 = cm_rpart3, rpart2 = cm_rpart2, rpart1 = cm_rpart1,
  treebag5 = cm_treebag5, treebag4 = cm_treebag4, treebag3 = cm_treebag3, treebag2 = cm_treebag2, treebag1 = cm_treebag1,
  logitboost5 = cm_logitboost5, logitboost4 = cm_logitboost4, logitboost3 = cm_logitboost3, logitboost2 = cm_logitboost2, logitboost1 = cm_logitboost1,
  rf5 = cm_rf5, rf4 = cm_rf4, rf3 = cm_rf3, rf2 = cm_rf2, rf1 = cm_rf1,
  gbm5 = cm_gbm5, gbm4 = cm_gbm4, gbm3 = cm_gbm3, gbm2 = cm_gbm2, gbm1 = cm_gbm1,
  fda5 = cm_fda5, fda4 = cm_fda4, fda3 = cm_fda3, fda2 = cm_fda2, fda1 = cm_fda1
)

### Apply extraction function to each confusion matrix
results <- do.call(rbind, lapply(cms, extract_metrics))

### View the table
print(results)

### The results of the machine learning algorithms are no better
### than guessing. I will seek to combine the features.I will look 
### at the correlation of each numeric feature
num_train<-train[sapply(train, is.numeric)]
cor_matrix<-cor(num_train, use="complete.obs")

### View correlation matrix
corrplot(cor_matrix, method="pie")

# Combining Features To Improve the Results of the Machine Learning Algorithm

### Create train and test sets
ntrain<-train%>%select(-policy_id)

ntest<-test%>%select(-policy_id)

## Combine Features

### Vehicle dimensions in cubic metres
ntrain<-ntrain%>%mutate(veh_dimen=(height*width*length)/1000000000)
ntest<-ntest%>%mutate(veh_dimen=(height*width*length)/1000000000)

cor.test(ntrain$veh_dimen,ntrain$is_claim)

### Vehicle dimensions by age of policyholder
ntrain<-ntrain%>%mutate(dim_pol=veh_dimen*age_of_policyholder)
ntest<-ntest%>%mutate(dim_pol=veh_dimen*age_of_policyholder)
cor.test(ntrain$dim_pol,ntrain$is_claim)

### Vehicle power
ntrain<-ntrain%>%mutate(power=displacement*cylinder)
ntest<-ntest%>%mutate(power=displacement*cylinder)
cor.test(ntrain$power, ntrain$is_claim)

### Vehicle power and age of policyholder
ntrain<-ntrain%>%mutate(pow_age=power*age_of_policyholder)
ntest<-ntest%>%mutate(pow_age=power*age_of_policyholder)
cor.test(ntrain$pow_age,ntrain$is_claim)

### Dimensions, power and age
ntrain<-ntrain%>%mutate(dim_pow_age=veh_dimen*power*age_of_policyholder)
ntest<-ntest%>%mutate(dim_pow_age=veh_dimen*power*age_of_policyholder)
cor.test(ntrain$dim_pow_age,ntrain$is_claim)

### ncap, age of policyholder and car
ntrain<-ntrain%>%mutate(ncap_ages=ncap_rating*age_of_car)
ntest<-ntest%>%mutate(ncap_ages=ncap_rating*age_of_car)
cor.test(ntrain$ncap_ages,ntrain$is_claim)

### power, weight and age of driver
ntrain<-ntrain%>%mutate(pow_weight=power*gross_weight*
                          age_of_policyholder)
ntest<-ntest%>%mutate(pow_weight=power*gross_weight*
                        age_of_policyholder)
cor.test(ntrain$pow_weight,ntrain$is_claim)

### flip_over
ntrain<-ntrain%>%mutate(flip_over=turning_radius*veh_dimen*
                          ncap_rating*age_of_car)
ntest<-ntest%>%mutate(flip_over=turning_radius*veh_dimen*
                        ncap_rating*age_of_car)
cor.test(ntrain$flip_over, ntrain$is_claim)

### Population density and power 
ntrain<-ntrain%>%mutate(pop_power=population_density*
                          power)
ntest<-ntest%>%mutate(pop_power=population_density*
                        power)
cor.test(ntrain$pop_power, ntrain$is_claim)

### Revising new training and test set
ntrain<-ntrain%>%select(1:3,5,10,43:52)

ntest<-ntest%>%select(1:3,5,10,43:52)

is_claimn<-as.factor(ntrain$is_claim)
ntrain<-data.frame(ntrain,is_claimn)
ntrain<-ntrain%>%select(-is_claim)
ntrain<-ntrain%>%rename(is_claim=is_claimn)
ntrain <- na.omit(ntrain)

ntrain$is_claim <- factor(
  ntrain$is_claim,
  levels = c(1,0),
  labels = c("Yes", "No"))

is_claimn<-as.factor(ntest$is_claim)
ntest<-data.frame(ntest,is_claimn)
ntest<-ntest%>%select(-is_claim)
ntest<-ntest%>%rename(is_claim=is_claimn)

ntest <- na.omit(ntest)

ntest$is_claim <- factor(test$is_claim,
                         levels = c(1, 0),labels = c("Yes", "No"))

## Revised Correlation Matrix on New Train Set
num_train2<-ntrain[sapply(ntrain, is.numeric)]
cor_matrix2<-cor(num_train2, use="complete.obs")
corrplot(cor_matrix2, method="pie")

## Test combined feaures using Random Forest Model
trainrf <- train(
  is_claim ~ .,
  data = ntrain,
  method = "rf",
  trControl = ctrl,
  metric = "ROC"
)

y_hat_rfn<- predict(trainrf, ntest, type = "raw")
y_hat_rfnp<- predict(trainrf, ntest, type = "prob")
confusionMatrix(y_hat_rfn, ntest$is_claim)

auc_rfn <- roc(ntest$is_claim, y_hat_rfnp[, "Yes"], levels = c("Yes", "No"))
plot(auc_rfn, print.auc = TRUE)

