#Cleaning and Manipulating Data for Employees
# Reading the Employee data file
Employee_data <- read.csv("Employee_distances_90miles_no_ address.csv", header = TRUE)

#Clean data and create new columns for daily two-way mileage
# for each period
Employee_data <- Employee_data %>% 
  mutate(across(8:14, ~replace_na(., 0))) %>%
  mutate(daily_miles_two_way = daily_miles_one_way*2) %>% 
  mutate(drive_gas= ifelse(commute_gaspowered_100pct_of_time == "Yes", 100, drive_gas)) %>%
  mutate(EF_wkly_miles = daily_miles_two_way * commute_days_fall_spring, 
         ESp_wkly_miles = daily_miles_two_way * commute_days_fall_spring, 
         ESm_wkly_miles = daily_miles_two_way * commute_days_summer_jterm,
         EJ_wkly_miles = daily_miles_two_way * commute_days_summer_jterm) %>% 
  mutate(fil = rowSums(across(7:14))) %>% 
  filter(!is.na(fil))

Red_Employee <- Employee_data %>% 
  select(-c(3,5,8:12, 14, 21)) %>%  
  #Compute weekly mileage for each observation
  rowwise() %>% 
  mutate(EWkly_Mileage = {
    total_mileage <- sum(c_across(all_of(c(9:12))), na.rm = TRUE)
    non_zero_count <- sum(c_across(all_of(c(9:12))) != 0, na.rm = TRUE)
    if (non_zero_count > 0) {
      total_mileage / non_zero_count
    } else {
      0  # or NA, depending on what you want for this case
    }
  }) %>% 
  ungroup() %>% 
  # Compute Weekly car and motor mileage
  mutate(EWkly_CMlg = (drive_gas/100)* EWkly_Mileage,
         EWkly_MMlg = (drive_motorcycle/100)*EWkly_Mileage)%>%
  #Compute Weekly gas consumption 
  mutate(EWkly_GasCons = (EWkly_CMlg/25)+(EWkly_MMlg/55))

# compute Annual Distance and Gas Consumption 
Red_Employee <- Red_Employee %>% 
  mutate(EAnnual_Mileage = EWkly_Mileage*(30+11+3)) %>% 
  mutate(EAnnual_Gas = EWkly_GasCons*(30+11+3))%>%   select(1,8, 13:18) %>% 
  filter(DESIGNATION != "")


# Create a boxplot for Employees daily commuting miles by DESIGNATION
Plot_Edata <- Red_Employee %>% 
  rename(Daily = "daily_miles_two_way",
         Weekly = "EWkly_Mileage",
         Yearly = "EAnnual_Mileage")
# Select only the columns you want to melt
selected_vars <- c("Daily", "Weekly", "Yearly")

# Melt the data: variable name and value columns will be created
melted_Edata <- melt(Plot_Edata, measure.vars = selected_vars)

# Create the density plot faceted by variable name
ggplot(melted_Edata, aes(x = value, fill = variable)) +  # Map 'fill' to 'variable' for density plots
  geom_density(alpha = 0.5) +  # Use alpha for transparency to handle overlapping densities
  facet_wrap(~variable, scales = "free") +  # Create a facet for each variable
  theme_minimal(base_size = 5) +
  ggtitle("Fig.4: Density Plots of Employees Commuting Mileage by period") +
  xlab("Mileage") +
  ylab("Density") +
  theme(strip.text.x = element_text(size = 12),
        plot.title = element_text(hjust = 0.5, size = 16))  # Adjust facet label size


# Cleaning and manipulating data for students
# Reading the student data file
Student_data <- read.csv("student_distances_90miles_no_ address.csv", header = TRUE)

#Clean data and create new columns for daily two-way mileage
# for each period
Student_data <- Student_data %>% 
  mutate(daily_miles_two_way = daily_miles_one_way*2) %>% 
  #Compute Weekly mileage for each Term
  mutate(SFall_wkly_miles = daily_miles_two_way * commute_days_fall_spring, 
         SSpring_wkly_miles = daily_miles_two_way * commute_days_fall_spring, 
         SJterm_wkly_miles = daily_miles_two_way * commute_days_jterm,
         SSummer_wkly_miles = daily_miles_two_way * commute_days_summer) %>% 
  mutate(fil = rowSums(across(6:13))) %>% 
  filter(!is.na(fil))

# select required columns 
Red_Student <- Student_data %>% 
  select(-c(6, 8:11, 13, 20)) %>%  
  #Compute weekly mileage for each observation
  rowwise() %>% 
  mutate(SWkly_Mileage = {
    total_mileage <- sum(c_across(all_of(c(9:12))), na.rm = TRUE)
    non_zero_count <- sum(c_across(all_of(c(9:12))) != 0, na.rm = TRUE)
    if (non_zero_count > 0) {
      total_mileage / non_zero_count
    } else {
      0  # or NA, depending on what you want for this case
    }
  }) %>%  
  ungroup() %>% 
  # Compute Weekly car and motor mileage
  mutate(SWkly_CMlg = (drive_gas/100)* SWkly_Mileage,
         SWkly_MMlg = (drive_motorcycle/100)*SWkly_Mileage)%>%
  #Compute Weekly gas consumption 
  mutate(SWkly_GasCons = (SWkly_CMlg/25)+(SWkly_MMlg/55))

# compute Annual Distance and Gas Consumption 
Red_Student <- Red_Student %>% 
  mutate(SAnnual_Mileage = SWkly_Mileage*(15+15+12+3)) %>% 
  mutate(SAnnual_Gas = SWkly_GasCons*(15+15+12+3)) %>% 
  select(1:2, 9, 14:19)

# Plot distribution of Students' Weekly Mileage by semester
Plot_data <- Red_Student %>% 
  rename(Daily = "daily_miles_two_way",
         Weekly = "SWkly_Mileage",
         Yearly = "SAnnual_Mileage")
# Select only the columns you want to melt
selected_vars <- c("Daily", "Weekly", "Yearly")

# Melt the data: variable name and value columns will be created
melted_data <- melt(Plot_data, measure.vars = selected_vars)

# Create the histogram faceted by variable name
ggplot(melted_data, aes(x = value)) +
  geom_histogram(bins = 20, fill = "blue", color = "white") +
  facet_wrap(~variable, scales = "free") +  # Create a facet for each variable
  theme_minimal(base_size = 5) +
  ggtitle("Fig.4: Distributions of Student communting milaege") +
  xlab("Mileage") +
  ylab("Number of students") +
  theme(strip.text.x = element_text(size = 12),
        plot.title = element_text(hjust = 0.5, size = 16))  # Adjust facet label size


save(Red_Employee, Red_Student,
     file="Commuting_data.RData")


### Bootstrapping employee data for mileage communted
#### Weekly

load("Commuting_data.RData")
#Replicate employee data to correct for finite population size
replicated_Edata <- do.call("rbind", replicate(2, Red_Employee, simplify = FALSE))

#Bootstrap to obtain the mean weekly mileage
EWbootsample <- sample(replicated_Edata$EWkly_Mileage, size=length(Red_Employee$EWkly_Mileage), replace = FALSE)


#Estimate the total weekly mileage commuted by employees with SE

N <- 3937 # employee population size

## obtain the estimated total weekly mileage
EWTM <- round(mean(EWbootsample)*N, 2) # pop. size multiplied by estimated mean


## obtain the standard error for the estimated total weekly mileage
### obtain a bootstrap sample of total weekly mileage commuted by employees

EWbootmean <- vector()
for (i in 1:20000) {
  EWbootsample <- sample(replicated_Edata$EWkly_Mileage, size=length(Red_Employee$EWkly_Mileage), replace = FALSE)
  EWbootmean[i] <- mean(EWbootsample)
}

Total.EWbootsample <- EWbootmean*N# obtain sample of total mileage from sample of mean mileage

Total.sd <- sd(Total.EWbootsample) # obtain standard deviation for total weekly mileage

### Ensuring precision by reporting estimate with standard error 
Wkly_S.E = round(Total.sd*3, 2) # std. error of estimated total weekly mileage for employees
EWMInterval <- paste(EWTM, "\u00B1", Wkly_S.E)



#### Annual

##Bootstrap to obtain the mean annual mileage
EAbootsample <- sample(replicated_Edata$EAnnual_Mileage, size=length(Red_Employee$EAnnual_Mileage), replace = FALSE)


#Estimate the total annual mileage commuted by employees with SE

#obtain the estimated total annual mileage
EATM <- round(mean(EAbootsample)*N, 2) # estimated bootstrap mean times pop.size



## obtain the standard error for the estimated total annual mileage
# obtain a bootstrap sample of total annual mileage commuted by employees

EAbootmean <- vector()
for (i in 1:20000) {
  EAbootsample <- sample(replicated_Edata$EAnnual_Mileage, size=length(Red_Employee$EAnnual_Mileage), replace = FALSE)
  EAbootmean[i] <- mean(EAbootsample)
}

Total.EAbootsample <- EAbootmean*N #obtain sample of total mileage from sample of mean mileage

#find the standard deviation of the bootstrap sample
Total.Asd <- sd(Total.EAbootsample) # obtain standard deviation
Total.Asd

# Ensuring precision by reporting estimate with standard error
annual_S.E = round(Total.Asd*3, 2) # Standard error is 3 times std. deviations to capture 99% of the possible values of Total annual estimate.
EAMInterval <- paste(EATM, "\u00B1", annual_S.E)




### Bootstrapping employee data for Gas consumption
#### Weekly Gas Consumption

##Bootstrap to obtain the mean weekly gas consumption
EWGas_sample <- sample(replicated_Edata$EWkly_GasCons, size=length(Red_Employee$EWkly_GasCons), replace = FALSE)


#Estimate the total weekly gas consumption for employees with SE

###obtain the estimated total weekly gas consumption
EWTG <- round(mean(EWGas_sample)*N, 2)

## Obtain standard error for estimated total weekly gas consumption for employees
### obtain a bootstrap sample of total weekly gas consumption for employees

EWGasmean <- vector()
for (i in 1:20000) {
  EWGas_sample <- sample(replicated_Edata$EWkly_GasCons, size=length(Red_Employee$EWkly_GasCons), replace = FALSE)
  EWGasmean[i] <- mean(EWGas_sample)
}

Total.EWGassample <- EWGasmean*N #obtain sample of total gas consumption from bootstrap sample of mean gas consumption

TotalWGas.sd <- sd(Total.EWGassample) # obtain standard deviation

# Ensuring precision 
WGas_S.E = round(TotalWGas.sd*3, 2) # std. error of estimated total
EWGInterval <- paste(EWTG, "\u00B1", WGas_S.E)



#### Annual Gas Consumption

#Obtain a bootstrap sample of mean annual gas consumption for employees
EAGas_sample <- sample(replicated_Edata$EAnnual_Gas, size=length(Red_Employee$EAnnual_Gas), replace = FALSE)

#Estimate the total weekly mileage commuted by employees with SE

#compute mean of bootstrap mean sample and multiply by population size
EATG <- round(mean(EAGas_sample)*N, 2)


# obtain a bootstrap sample of total weekly gas consumption for employees

EAGasmean <- vector()
for (i in 1:20000) {
  EAGas_sample <- sample(replicated_Edata$EAnnual_Gas, size=length(Red_Employee$EAnnual_Gas), replace = FALSE)
  EAGasmean[i] <- mean(EAGas_sample)
}

Total.EAGassample <- EAGasmean*N# obtain sample of total gas consumption from sample of mean gas consumption

TotalAGas.sd <- sd(Total.EAGassample) # obtain standard deviation

# Ensuring precision by reporting estimate with standard error
AGas_S.E = round(TotalAGas.sd*3, 2) # std. error of estimated total
EAGInterval <- paste(EATG, "\u00B1", AGas_S.E)


# Create a data frame of the point estimates and the intervals obtained
table_PE <- data.frame(
  Weekly = c(EWTM, EWTG),    # Weekly values
  Annual = c(EATM, EATG)     # Annual values
)

# Set the main column names (for display purposes)
colnames(table_PE) <- c("Weekly", "Annual")

# Assign row names if needed
rownames(table_PE) <- c("Total mileage commuted", "Total Gas Used")

# Use kable to format the table
kable(table_PE, col.names = c("Weekly", "Annual"), 
      caption = "Table 1: Point estimates for total miles commuted and gallons of Gas used by employees")


table_Int <- data.frame(
  Weekly = c(EWMInterval,EWGInterval),
  Annual = c(EAMInterval,EAGInterval)
)

# Set the main column names (for display purposes)
colnames(table_Int) <- c("Weekly", "Annual")

# Assign row names if needed
rownames(table_Int) <- c("Total mileage Commuted", "Total Gas Used")

# Use kable to format the table
kable(table_Int, col.names = c("Weekly", "Annual"), 
      caption = "Table 2: Interval estimates for total miles commuted and gallons of gas used by employees")



## Total weekly and annual mileage commuted and Gasoline used by Students

## STUDENTS #################################################

### Bootstrapping student data for mileage commuted
#### Weekly

#Replicate students data to correct for finite population size
replicated_Sdata <- do.call("rbind", replicate(2, Red_Student, simplify = FALSE))

##Bootstrap to obtain the mean weekly mileage
SWMIL <- sample(replicated_Sdata$SWkly_Mileage, size=length(Red_Student$SWkly_Mileage), replace = FALSE)

#Estimate the total weekly mileage commuted by students with SE

N_S <- 537 # Student population size

## obtain the estimated total weekly mileage

SWTM <- round(mean(SWMIL)*N_S, 2) # pop. size multiplied by estimated mean


## obtain the standard error for the estimated total weekly mileage
### obtain a bootstrap sample of total weekly mileage commuted by students

SWMILmean <- vector()
for (i in 1:20000) {
  SWMIL <- sample(replicated_Sdata$SWkly_Mileage, size=length(Red_Student$SWkly_Mileage), replace = FALSE)
  SWMILmean[i] <- mean(SWMIL)
}

Total.SWMIL <- SWMILmean*N_S # obtain sample of total mileage from sample of mean mileage

###find mean of bootstrap sample of total weekly mileage sample
STotal.sd <- sd(Total.SWMIL) # obtain standard deviation for total weekly mileage

### Ensuring precision by reporting estimate with standard error 
SWkly_S.E = round(STotal.sd*3, 2) # std. error of estimated total weekly mileage for students
SWMInterval <- paste(SWTM, "\u00B1", SWkly_S.E)


#### Annual

##Bootstrap to obtain the mean annual mileage
SAMIL <- sample(replicated_Sdata$SAnnual_Mileage, size=length(Red_Student$SAnnual_Mileage), replace = FALSE)

#Estimate the total annual mileage commuted by students with SE

#obtain the estimated total annual mileage
SATM <- round(mean(SAMIL)*N_S, 2) # estimated bootstrap mean times student pop.size


## obtain the standard error for the estimated total annual mileage
# obtain a bootstrap sample of total annual mileage commuted by students

SAMILmean <- vector()
for (i in 1:20000) {
  SAMIL <- sample(replicated_Sdata$SAnnual_Mileage, size=length(Red_Student$SAnnual_Mileage), replace = FALSE)
  SAMILmean[i] <- mean(SAMIL)
}

Total.SAMIL <- SAMILmean*N_S #obtain sample of total mileage from sample of mean mileage

STotal.Asd <- sd(Total.SAMIL) # obtain standard deviation

# Ensuring precision by reporting estimate with standard error
Sannual_S.E = round(STotal.Asd*3, 2) # Standard error is 3 times std. deviations to capture 99% of the possible values of Total annual estimate.
SAMInterval <- paste(SATM, "\u00B1", Sannual_S.E)


### Bootstrapping students data for Gas consumption
#### Weekly Gas Consumption

##Bootstrap to obtain the mean weekly gas consumption
SWGas <- sample(replicated_Sdata$SWkly_GasCons, size=length(Red_Student$SWkly_GasCons), replace = FALSE)


#Estimate the total weekly gas consumption for students with SE

###obtain the estimated total weekly gas consumption
SWTG <- round(mean(SWGas)*N_S, 2)

## Obtain standard error for estimated total weekly gas consumption for students
### obtain a bootstrap sample of total weekly gas consumption for students

SWGasmean <- vector()
for (i in 1:20000) {
  SWGas <- sample(replicated_Sdata$SWkly_GasCons, size=length(Red_Student$SWkly_GasCons), replace = FALSE)
  SWGasmean[i] <- mean(SWGas)
}

STotal.SWGas <- SWGasmean*N_S #obtain sample of total gas consumption from bootstrap sample of mean gas consumption

STotalWGas.sd <- round(sd(STotal.SWGas),2) # obtain standard deviation

# Ensuring precision 
SWGas_S.E = round(STotalWGas.sd*3, 2) # std. error of estimated total
SWGInterval <- paste(SWTG, "\u00B1", SWGas_S.E)



#Obtain a bootstrap sample of mean annual gas consumption for students
SAGas <- sample(replicated_Sdata$SAnnual_Gas, size=length(Red_Student$SAnnual_Gas), replace = FALSE)

#Estimate the total weekly mileage commuted by students with SE

#compute mean of bootstrap mean sample and multiply by student population 
SATG <- round(mean(SAGas)*N_S,2)

# obtain a bootstrap sample of total weekly gas consumption for students

SAGasmean <- vector()
for (i in 1:20000) {
  SAGas <- sample(replicated_Sdata$SAnnual_Gas, size=length(Red_Student$SAnnual_Gas), replace = FALSE)
  SAGasmean[i] <- mean(SAGas)
}

Total.SAGas <- SAGasmean*N_S # obtain sample of total gas consumption from sample of mean gas consumption

STotalAGas.sd <- sd(Total.SAGas) # obtain standard deviation

# Ensuring precision by reporting estimate with standard error 
SAGas_S.E = round(STotalAGas.sd*3,2) # std. error of estimated total
SAGInterval <- paste(SATG, "\u00B1", SAGas_S.E)


# Create a data frame of the point estimates and the intervals obtained
table_PE <- data.frame(
  Weekly = c(SWTM, SWTG),    # Weekly values
  Annual = c(SATM, SATG)     # Annual values
)

# Set the main column names (for display purposes)
colnames(table_PE) <- c("Weekly", "Annual")

# Assign row names if needed
rownames(table_PE) <- c("Total mileage commuted", "Total Gas Used")

# Use kable to format the table
kable(table_PE, col.names = c("Weekly", "Annual"), 
      caption = "Table 1: Point estimates for total miles commuted and Gas used by students")


table_Int <- data.frame(
  Weekly = c(SWMInterval,SWGInterval),
  Annual = c(SAMInterval,SAGInterval)
)

# Set the main column names (for display purposes)
colnames(table_Int) <- c("Weekly", "Annual")

# Assign row names if needed
rownames(table_Int) <- c("Total mileage Commuted", "Total Gas Used")

# Use kable to format the table
kable(table_Int, col.names = c("Weekly", "Annual"), 
      caption = "Table 2: Interval estimates for total miles commuted and gallons of gas used by students")


### Combined Total mileage and gas usage for FY23

###Combined Totals
Weekly_TotalMileage <- (EWTM + SWTM)
Annual_TotalMileage <- (EATM + SATM)
Weekly_TGasCons <- (EWTG + SWTG)
Annual_TGasCons <- (EATG + SATG)

## sd for Weekly total mileage   
TWMBootsample <-Total.EWbootsample + Total.SWMIL 
TWM.sd <- round(sd(TWMBootsample),2)
TWM.SE <- 3*TWM.sd

## sd for Annual total mileage
TAMBootsample <- Total.EAbootsample + Total.SAMIL 
TAM.sd <- sd(TAMBootsample)
TAM.SE <- round(3*TAM.sd, 2)

## sd for Weekly total gas usage
TWGBootsample <-Total.EWGassample + STotal.SWGas
TWGas.sd <- sd(TWGBootsample)
TWG.SE <- round(3*TWGas.sd, 2)

## sd for annual total gas usage
TAGBootsample <- Total.EAGassample +Total.SAGas 
TAGas.sd <- sd(TAGBootsample)
TAG.SE <- round(3*TAGas.sd, 2)

## Confidence intervals

TWMIntervals <- paste(Weekly_TotalMileage, "\u00B1", TWM.SE)
TAMIntervals <- paste(Annual_TotalMileage, "\u00B1", TAM.SE)
TWGIntervals <- paste(Weekly_TGasCons, "\u00B1", TWG.SE)
TAGIntervals <- paste(Annual_TGasCons, "\u00B1", TAG.SE)


# Create a data frame of the estimates and the intervals obtained
table_PE <- data.frame(
  Weekly = c(Weekly_TotalMileage, Weekly_TGasCons),    # Weekly values
  Annual = c(Annual_TotalMileage, Annual_TGasCons)     # Annual values
)

# Set the main column names (for display purposes)
colnames(table_PE) <- c("Weekly", "Annual")

# Assign row names if needed
rownames(table_PE) <- c("Total mileage commuted", "Total Gas Used")

# Use kable to format the table
kable(table_PE, col.names = c("Weekly", "Annual"), 
      caption = "Table 1: Point estimates for  Combined Total Mileage and Gas usage")


table_Int <- data.frame(
  Weekly = c(TWMIntervals,TWGIntervals),
  Annual = c(TAMIntervals,TAGIntervals)
)

# Set the main column names (for display purposes)
colnames(table_Int) <- c("Weekly", "Annual")

# Assign row names if needed
rownames(table_Int) <- c("Total mileage Commuted", "Total Gas Used")

# Use kable to format the table
kable(table_Int, col.names = c("Weekly", "Annual"), 
      caption = "Table 2: Interval estimates for total mileage and gas used")

