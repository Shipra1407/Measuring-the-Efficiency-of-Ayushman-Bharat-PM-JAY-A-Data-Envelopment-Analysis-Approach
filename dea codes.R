install.packages("readxl")
install.packages("deaR")
install.packages("dplyr")
install.packages("writexl")

R.version.string
install.packages("Rglpk")
install.packages("lpSolveAPI")
install.packages("ROI")
install.packages("ROI.plugin.glpk")
install.packages("ROI.plugin.lpsolve")


install.packages("devtools")
library(devtools)

library(deaR)
library(readxl)
library(writexl)
library(dplyr)

# Import your dataset
data <- read_excel("C:/Users/91706/Downloads/data tentative for dissertation.xlsx")
summary(data)

# Preview data structure
head(data)

#RESCALING
data$Value_of_Authorized_Admissions <- data$Value_of_Authorized_Admissions / 1e4
data$`Ayushman_card_ issued` <- data$`Ayushman_card_ issued` / 10
data$Authorized_Hospital_Admissions <- data$Authorized_Hospital_Admissions / 10
# Number_of_Hospitals can remain as-is or divide by 1

#RESCALING
data$Value_of_Authorized_Admissions <- data$Value_of_Authorized_Admissions / 1e6
data$`Ayushman_card_ issued` <- data$`Ayushman_card_ issued` / 1e3
data$Authorized_Hospital_Admissions <- data$Authorized_Hospital_Admissions / 1

# Define DEA data (adjust column numbers if different)
# Assume columns:
# 1 = State
# 2 = Value_of_Authorized_Admissions
# 3 = Total_Hospitals
# 4 = Ayushman_Cards_Issued
# 5 = Authorized_Hospital_Admissions

# Create deaR data object
dea_data <- make_deadata(datadea = data,
                      dmu = 1,          # DMU column (State)
                      ni = 2,           # number of inputs
                      no = 2,           # number of outputs
                      inputs = 2:3,     # input columns
                      outputs = 4:5)    # output columns


colnames(data)
data$`Ayushman_card_ issued`


# Run Input-Oriented CRS DEA
dea_crs <- model_basic(dea_data,
                       orientation = "io",   # input-oriented
                       rts = "crs")          # constant returns to scale
                       
                       
# Extract efficiency scores
eff_crs <- efficiencies(dea_crs)
results_crs <- data.frame(State = data$STATE,
                          CRS_Efficiency = round(eff_crs, 4))
results_crs


# Run Input-Oriented VRS DEA
dea_vrs <- model_basic(dea_data,
                       orientation = "io",   # input-oriented
                       rts = "vrs")          # variable returns to scale

# Extract efficiency scores
eff_vrs <- efficiencies(dea_vrs)

# Combine with state names
results_vrs <- data.frame(State = data$STATE,
                          VRS_Efficiency = round(eff_vrs, 4))

# View results
results_vrs







# Run Slack-Based Measure (SBM) DEA – Input Oriented
dea_sbm <- model_sbmeff(dea_data,
                        orientation = "io")   # input-oriented SBM

# Extract SBM efficiency scores
eff_sbm <- efficiencies(dea_sbm)

# Create results table
results_sbm <- data.frame(
  State = data$STATE,
  SBM_Efficiency = round(eff_sbm, 4)
)

# View results
results_sbm




# slacks generated for both input and output
slacks(dea_sbm)
