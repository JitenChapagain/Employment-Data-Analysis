#JITEN CHAPAGAIN
#NPI000150
getwd()

#----------------------------------------------Installing Packages-------------------------JITEN CHAPAGAIN-NPI000150---#
install.packages("ggplot2")
install.packages("readr")
install.packages("dplyr")
install.packages("na.tools")
install.packages("crayon")
install.packages("plotly")
install.packages("treemap")

#----------------------------------------------Opening Packages---------------------------JITEN CHAPAGAIN-NPI000150----#
library(ggplot2)
library(readr)
library(dplyr)
library(na.tools)
library(crayon)
library(plotly)
library(treemap)


#--------------------------------------------------DATA IMPORTING----------------------------JITEN CHAPAGAIN-NPI000150-----------------------#
employee_attrition<-read.csv("C:/Users/dell/OneDrive - INFOMAX COLLEGE OF IT AND MANAGEMENT/Desktop/R/employee_attrition.csv", header = TRUE)

# The above code is use for importing csv file in R-studio



#----------------------------------------Removing Unnecessary data-------------------JITEN CHAPAGAIN-NPI000150----#
#removing the columns that has unnecessary data
employee_attrition$gender_short <- NULL

employee_attrition







#-----------------------------------------Correcting Names------------------JITEN CHAPAGAIN-NPI000150----#
employee_attrition=employee_attrition%>%
  mutate(city_name=ifelse(city_name=="New Westminister", "New Westminster", city_name))
employee_attrition=employee_attrition%>%
  mutate(termreason_desc=ifelse(termreason_desc=="Resignaton", "Resignation", termreason_desc))
employee_attrition=employee_attrition%>%
  mutate (job_title=ifelse(job_title=="CHief Information officer","Chief Information officer", job_title))





#--------------------VIEW DATA----JITEN CHAPAGAIN-NPI000150----#
View(employee_attrition)
head(employee_attrition)
summary(employee_attrition)


#-------------------CLEAN DATA---------JITEN CHAPAGAIN-NPI000150----#
cleandata = employee_attrition%>%
  group_by(EmployeeID)%>%
  dplyr::arrange (desc (recorddate_key),.by_group = TRUE)%>%
                    distinct (EmployeeID,.keep_all = TRUE)
   View(cleandata)
                
#the code above is used to take the last entry of based on employee ID

             
   
   
   
                                  # DATA TRANSFORMATION
#---------------------------------Changing Column Names----------------JITEN CHAPAGAIN-NPI000150----#
    
fcdata=cleandata
names (fcdata) = c("Employee.ID", "Record.Date", "Birth.Date", "Hire.Date", "Termination.Date", "AGE",
                   "Length.of.Service", "city.Name", "Department.Name", "Job.Title", "store.ID",
                   "GENDER", "Term.Reason", "Term.Type", "STATUS.YEAR", "STATUS", "Business.Unit")

#The code above able helps rename columns   



#--------Factoring data-----JITEN CHAPAGAIN-NPI000150----#


fcdata$city.Name = as.factor(fcdata$city.Name) 
fcdata$Department.Name <- as.factor(fcdata$Department.Name)
fcdata$Job.Title <- as.factor(fcdata$Job.Title)
fcdata$GENDER <- as.factor(fcdata$GENDER)
fcdata$Term.Reason <- as.factor(fcdata$Term.Reason)
fcdata$Term.Type <- as.factor(fcdata$Term.Type)
fcdata$STATUS <- as.factor(fcdata$STATUS)
fcdata$Business.Unit <- as.factor(fcdata$Business.Unit)
View(fcdata)
str(fcdata)




#--------Data Exploration-----JITEN CHAPAGAIN-NPI000150----#
str(fcdata)
names(fcdata)
nrow(fcdata)
ncol(fcdata)
summary(fcdata)




#-----------QUESTION ANALYSIS------------------JITEN CHAPAGAIN-NPI000150----#

#-----QUESTION 1: What are the main reason for staff to leave the company?---

#Analysis 1.1:- Find the relationship between termination reason and department name

# Group by termination reason and department name
reason_dept <- employee_attrition %>%
  group_by(termreason_desc, department_name) %>%
  summarise(count = n())
reason_dept

# Plot a stacked bar chart
ggplot(reason_dept, aes(x = count, y = termreason_desc, fill = department_name)) +
  geom_bar(stat = "identity") +
  labs(title = "Termination Reason by Department Name",
       x = "Count",
       y = "Termination Reason", caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect(fill ="#FBEAEB"))+
  theme (panel.background = element_rect(fill =  "#2F3C7E"))


#-------------------------------------------------------
#Analysis 1.2:- Find the relationship between termination type and length of service.

# Group by termination type and length of service
type_service <- employee_attrition %>%
  group_by(termtype_desc, length_of_service) %>%
  summarise(count = n())

# Plot a line chart
ggplot(type_service, aes(x = length_of_service, y = count, color = termtype_desc)) +
  geom_line() +
  labs(title = "Termination Type by Length of Service",
       x = "Length of Service (years)",
       y = "Count", caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect(fill ="#FBEAEB"))+
  theme (panel.background = element_rect(fill =  "#2F3C7E"))





#--------------------------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------
#Analysis 1.3:- Find the relationship between termination date and status year.

# Extract the year from termination date
employee_attrition$termination_year <- as.numeric(format(as.Date(employee_attrition$terminationdate_key, "%m/%d/%Y"), "%Y"))

# Group by termination year and status year
year_year <- employee_attrition %>%
  group_by(termination_year, STATUS_YEAR) %>%
  summarise(count = n())

# Plot a heat map
ggplot(year_year, aes(x = termination_year, y = STATUS_YEAR, fill = count)) +
  geom_tile() +
  labs(title = "Termination Year by Status Year",
       x = "Termination Year",
       y = "Status Year", caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect(fill ="#FBEAEB"))+
  theme (panel.background = element_rect(fill =  "#8AAAE5"))





#--------------------------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------

# Question 2:-Is there is any gender-based discrimination in the company?
# Analysis 2.1:- Check the Overall active male to female ratio in the company

a=cleandata %>%
  filter(STATUS != "TERMINATED")%>%
  select(gender_full,STATUS) %>%
  ggplot (aes(x = gender_full,fill=STATUS)) +
  geom_bar () +
  labs(y ="Number of Employees", title = "Male vs Female ",
       caption = "JITEN CHAPAGAIN - NPI000150") +
  theme (plot.background = element_rect(fill ="#FBEAEB"))+
  theme (panel.background = element_rect(fill =  "#2F3C7E"))+
  scale_fill_manual(values = c("#990011", "Green"))
                                            
                                 
ggplotly(a)

#--------------------------------JITEN CHAPAGAIN-NPI000150-----------------------

#Analysis 2.2:-  checks is there is any systematic gender-based discrimination in stores

b=cleandata %>%
  filter(STATUS != "TERMINATED")%>%
  select(store_name, gender_full)%>%
  ggplot (aes(x=factor(store_name), fill=gender_full))+ 
  geom_bar() +
  labs (title = "Male/ Female vs Stores",x="Store ID",y = "Number of Employees", 
        caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly (b)



#--------------------------------JITEN CHAPAGAIN-NPI000150-----------------------
# Analysis 2.3:- Checks if the company encourage gender equality in different departments


c=cleandata %>%
  filter (STATUS != "TERMINATED", BUSINESS_UNIT=="STORES") %>%
  ggplot (aes (y=factor(department_name), fill=gender_full))+
  geom_bar() +
  labs(x="Number of Employees", y = "Department", title = "Male/Female vs Department Name", 
       caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly(c)


#--------------------------------JITEN CHAPAGAIN-NPI000150-----------------------
# Analysis 2.4:- check if woman face any gender discrimination in the head office


d=cleandata %>%
  filter (STATUS != "TERMINATED", BUSINESS_UNIT!="STORES")%>%
  ggplot (aes(x=department_name, fill=gender_full))+
  geom_bar() +
  labs(y = "Number of Employees",x="Department_name ",title = "Head office department name vs Gender", 
       caption = "JITEN CHAPAGAIN - NPI000150") +
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly (d)



#-----------------------------------JITEN CHAPAGAIN-NPI000150---------------------------------------------
#Question 3:- How does gender affect employee performance and satisfaction?
# Analysis 3.1:-Find the relationship between gender and job title.

# Group by gender and job title
# Create a bar plot for Job Title by Gender
ggplot(gender_job, aes(x = gender_full, y = count, fill = job_title)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(x = "Gender", y = "Count", title = "Job Title by Gender", 
       caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E")) +
  theme_minimal()



#--------------------------------JITEN CHAPAGAIN-NPI000150-----------------------
# Analysis 3.2:- Find the relationship between gender and business unit


# Group by gender and business unit
gender_unit <- cleandata %>%
  group_by(gender_full, BUSINESS_UNIT) %>%
  summarise(count = n())

# Plot a pie chart
ggplot(gender_unit, aes(x = "", y = count, fill = gender_full)) +
  geom_bar(width = 1, stat = "identity") +
  facet_wrap(~ BUSINESS_UNIT) +
  coord_polar("y", start = 0) +
  labs(title = "Gender by Business Unit",
       x = NULL,
       y = NULL, 
       caption = "JITEN CHAPAGAIN - NPI000150")


#--------------------------------JITEN CHAPAGAIN-NPI000150-----------------------
# Analysis 3.3:- Find the relationship between gender and termination reason.

  
# Group by gender and termination reason
gender_reason <- employee_attrition %>%
  group_by(gender_full, termreason_desc) %>%
  summarise(count = n())

# Plot a grouped bar chart
ggplot(gender_reason, aes(x = termreason_desc, y = count, fill = gender_full)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Gender by Termination Reason",
       x = "Termination Reason",
       y = "Count", 
       caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))





#--------------------JITEN CHAPAGAIN-NPI000150------------------------------------------------
#Question 4:- Are there any factors causing the employees to leave the company?

#Analysis 4.1:- This Analysis look into the relation between age and the reason for leaving the company.


e=cleandata %>%
  filter(termreason_desc!="Not Applicable")%>%
  ggplot (aes(x=age, fill=termreason_desc))+
  geom_histogram (binwidth = 5) +
  labs (x="age",y= "Number of Employees", title = "Age vs Termination reason", 
        caption = "JITEN CHAPAGAIN - NPI000150") +
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly(e)


#--------------------JITEN CHAPAGAIN-NPI000150-------------------------------------------
# Analysis 4.2 Relation between gender and the reason for leaving the company


f=cleandata %>%
  filter (termreason_desc!="Not Applicable") %>%
  ggplot (aes(x=gender_full, fill=termreason_desc))+
  geom_bar() +
  labs (x="Gender",y= "Number of Employees", title = "Gender VS Termination Reason", 
        caption = "JITEN CHAPAGAIN - NPI000150") +
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E")) 
                                        
ggplotly(f)                                                                                


#--------------------JITEN CHAPAGAIN-NPI000150-------------------------------------------
#Analysis 4.3 relation of length of service and the reason for leaving the company



g=employee_attrition %>%
  filter(STATUS!="ACTIVE")%>%
  ggplot (aes(x=length_of_service, fill=termreason_desc))+
  geom_bar () +
  labs (y = "Number of Employees",x="Length of Service", title = "Length of Service vs Termination Reason", 
        caption = "JITEN CHAPAGAIN - NPI000150") +
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))
                                          
ggplotly (g)                                                                                                                                                                                                           



#--------------------JITEN CHAPAGAIN-NPI000150-------------------------------------------
#Analysis 4.4 reasons why employees quit with respect to cities


h=cleandata %>%
  filter (termreason_desc!="Not Applicable") %>%
  ggplot (aes (y = city_name, fill = termreason_desc)) +
  geom_bar() +
  labs (y = "City Name",x="Number of Employees", title = "Cities vs Termination Reason", 
        caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly (h)



#----------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------------
#Question 5:  what is the growth of the company based on business units?

#Analysis 5.1  this analysis has two parts, one which looks at the status of employee in the head office and another for stores


#For Head office
h1=cleandata%>%
  filter (BUSINESS_UNIT=="HEADOFFICE")%>%
  ggplot (aes (x=BUSINESS_UNIT), fill= STATUS)+
  geom_bar(aes (fill=STATUS), position="dodge") +
  labs (y = "Number of Employees",x="HEAD OFFICE", title = "HEAD OFFICE vs Termination Reason", 
        caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))
                                                                                                                                                                            
ggplotly (h1)




#For Stores
i=cleandata%>%
  filter (BUSINESS_UNIT=="STORES") %>%
  ggplot (aes (x=BUSINESS_UNIT), fill= STATUS)+
  geom_bar (aes (fill=STATUS), position = "dodge") +
  labs (y="Number of Employees",x="stores", title = "stores vs Termination Reason", 
        caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly(i)



#----------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------------

# Analysis 5.2  CHECK GROWTH BASED ON JOB TITLES IN BUSINESS UNITS.


#For Head office
j=employee_attrition%>%
  filter (BUSINESS_UNIT=="HEADOFFICE") %>%
  ggplot(aes(x=BUSINESS_UNIT), fill= job_title)+
  geom_bar(aes (fill=job_title), position = "dodge")+
  facet_wrap (~STATUS_YEAR) +
  labs (y="Number of Employees",x="HEAD OFFICE", title = "Cheaking Growth of Head office Jobs", 
        caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly(j)



#For Stores
k=employee_attrition%>%
  filter (BUSINESS_UNIT=="STORES")%>%
  ggplot (aes (x=BUSINESS_UNIT), fill= job_title)+
  geom_bar (aes (fill=job_title), position = "dodge")+
  facet_wrap(~STATUS_YEAR) +
  labs(y="Number of Employees",x="STORE", title = "Cheaking Growth of Store Jobs", 
       caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly(k)

#----------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------------

# Analysis 5.3:  check growth of business units in different cities over 10 years and this analysis is split into two parts

#For stores 2006
m=employee_attrition%>%
  filter (BUSINESS_UNIT=="STORES", STATUS_YEAR=="2006", STATUS=="ACTIVE")%>%
  ggplot (aes(x=BUSINESS_UNIT),fill=city_name)+
  geom_bar (aes (fill=city_name), position = "dodge") +
  labs(y="Number of Employees", title = "store employees per city 2006", 
       caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))
                                                                                     
ggplotly(m)  


#For Stores 2015
n=employee_attrition%>%
  filter (BUSINESS_UNIT=="STORES", STATUS_YEAR=="2015", STATUS=="ACTIVE")%>%
  ggplot (aes (x=BUSINESS_UNIT),fill=city_name)+
  geom_bar (aes (fill=city_name), position = "dodge") +
  labs (y = "Number of Employees", title="store employees per city 2015", 
        caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))
                                                                                   
ggplotly(n) 






#For Head office 2006
l=employee_attrition%>%
  filter (BUSINESS_UNIT=="HEADOFFICE", STATUS_YEAR=="2006", STATUS=="ACTIVE")%>%
  ggplot (aes(x=BUSINESS_UNIT), fill=city_name)+
  geom_bar (aes (fill=city_name), position = "dodge") +
  labs (y="Number of Employees", title = "Head office Employees in 2006", 
        caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly (l)



#For Head office 2015
m2=employee_attrition%>%
  filter (BUSINESS_UNIT=="HEADOFFICE", STATUS_YEAR=="2015", STATUS=="ACTIVE") %>%
  ggplot (aes(x=BUSINESS_UNIT), fill=city_name)+
  geom_bar (aes (fill=city_name), position = "dodge") +
  labs (y = "Number of Employees", title = "Head office Employees in 2015", 
        caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))

ggplotly(m2)
 

#-----------------------------JITEN CHAPAGAIN-NPI000150--------------------------------------------------------------------------------------------------
#Question 6 : Find how age affect employee productivity and satisfaction.
#Analysis 6.1 : Between age and Job title

# Group by age and job title
age_job <- employee_attrition %>%
  group_by(age, job_title) %>%
  summarise(count = n())

# Plot a heatmap
ggplot(age_job, aes(x = age, y = job_title, fill = count)) +
  geom_tile() +
  labs(title = "Age by Job Title",
       x = "Age",
       y = "Job Title", 
       caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))


#----------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------------
# Analysis 6.2 : Between age and termination reason

# Group by age and termination reason
age_reason <- employee_attrition %>%
  group_by(age, termreason_desc) %>%
  summarise(count = n())

# Plot a violin plot
ggplot(age_reason, aes(x = termreason_desc, y = age, fill = termreason_desc)) +
  geom_violin() +
  labs(title = "Age by Termination Reason",
       x = "Termination Reason",
       y = "Age", 
       caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))


#----------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------------
# Analysis 6.3 : Between Age and Business Unit

# Group by age and business unit
age_unit <- employee_attrition %>%
  group_by(age, BUSINESS_UNIT) %>%
  summarise(count = n())

# Plot a histogram
ggplot(age_unit, aes(x = age, y = count, fill = BUSINESS_UNIT)) +
  geom_histogram(stat = "identity", position = "stack") +
  labs(title = "Age by Business Unit",
       x = "Age",
       y = "Count", 
       caption = "JITEN CHAPAGAIN - NPI000150")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))


#----------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------------
#Question 7:- find the relationship between gender and job title in the HR Technology Department


# Filter the data for the HR Technology department
hr_technology_data <- cleandata %>% filter(department_name == "HR Technology")

# Calculate the number of employees by gender and job title
employee_count <- hr_technology_data %>% group_by(gender_full, job_title) %>% summarize(count = n())

# Plot the employee count for each job title by gender
ggplot(employee_count, aes(x = job_title, y = count, fill = gender_full)) + 
  geom_bar(stat = "identity", position = "dodge") + 
  ggtitle("Employee Count by Job Title and Gender in the HR Technology Department")+
  theme (plot.background = element_rect (fill = "#FBEAEB"))+
  theme (panel.background = element_rect (fill ="#2F3C7E"))


#----------------------------JITEN CHAPAGAIN-NPI000150------------------------------------------------
# Question 8:- Find the relationship between length of service and age for employees in the HR department


hrtechnology_data <- cleandata %>% filter(department_name == "HR Technology")
hrtechnology_data
# Plot the relationship between length of service and age
ggplot(hrtechnology_data, aes(x = length_of_service, y = age)) +
  geom_point() + 
  ggtitle("Relationship between Length of Service and Age in the HR Technology Department")

#Box Plot
ggplot(hrtechnology_data, aes(x = length_of_service, y = age)) +
  geom_boxplot() + 
  ggtitle("Length of Service and Age in the HR Technology Department") +
  xlab("Length of Service") +
  ylab("Age")

oooo=hrtechnology_data$age
mean(oooo)
median(oooo)
quantile(oooo, type=1)
quantile(oooo, type=3)

ggplot(hrtechnology_data, aes(x = length_of_service, y = age)) +
  geom_boxplot() + 
  geom_jitter(aes(color = "red"), width = 0.2, alpha = 0.5) +  # Add data points with jitter
  ggtitle("Length of Service and Age in the HR Technology Department") +
  xlab("Length of Service") +
  ylab("Age") +
  theme_minimal() 
