###############################################################################
#REPLICATION OF PINOTTI 2015
#JORGE ALFONSO CEBALLOS NUÑEZ
#222228884
###############################################################################

#LOADING NECESSARY PACKAGES
library(haven) #open dta files
library(MSCMT) #For making the replication on MSCMT package
library(Synth) #For the replication of Pinotti (2015) Table 1
library(readstata13) #Important library to run correctly the dataset for Synth package
library(dplyr)
library(ggplot2) #to replicate Figures
library(tidyr) #reshape Figure 4
library(knitr) #For descriptive statistics A0
library(xtable) #For Table2 combining the years
library(kableExtra) #For descriptive statistics A0

# Set working directory (adjust the path as needed)
setwd("C:/Users/Celra/OneDrive/Escritorio/HALLE DATA SCIENCE/4. Fourth Semester/Seminar of Econometrics/Original/PAPER_AC")

#SET UP DATA
MafiaSynth <- read.dta13("dataset.dta")

#ADDING IN DATASET THE CUSTOM LABELS FOR FIGURES
MafiaSynth <- MafiaSynth %>%
  mutate(region_label = case_when(
    reg == 1 ~ "Piedmont",
    reg == 2 ~ "Aosta",
    reg == 3 ~ "Lombardy",
    reg == 4 ~ "Trentino",
    reg == 5 ~ "Veneto",
    reg == 6 ~ "Frioli Venezia",
    reg == 7 ~ "Liguria",
    reg == 8 ~ "Emilia Romagna",
    reg == 9 ~ "Tuscany",
    reg == 10 ~ "Umbria",
    reg == 11 ~ "Marche",
    reg == 12 ~ "Lazio",
    reg == 13 ~ "Abruzzo",
    reg == 14 ~ "Molise",
    reg == 15 ~ "Campania",
    reg == 16 ~ "Apulia",
    reg == 17 ~ "Basilicata",
    reg == 18 ~ "Calabria",
    reg == 19 ~ "Sicily",
    reg == 20 ~ "Sardinia",
    TRUE ~ as.character(region)  # Use the original region name for other cases
  ))

# FIGURE 1_#######################################################################
# Calculating the means of the variables for each region
Figure1_data <- MafiaSynth %>%
  group_by(region, reg, region_label) %>%
  summarize(
    gdppercap = mean(gdppercap, na.rm = TRUE),
    mafia = mean(mafia, na.rm = TRUE),
    murd = mean(murd, na.rm = TRUE),
    ext = mean(ext, na.rm = TRUE),
    fire = mean(fire, na.rm = TRUE),
    kidnap = mean(kidnap, na.rm = TRUE),
    rob = mean(rob, na.rm = TRUE),
    smug = mean(smug, na.rm = TRUE),
    drug = mean(drug, na.rm = TRUE),
    theft = mean(theft, na.rm = TRUE),
    orgcrime = mean(orgcrime, na.rm = TRUE)
  )

# Creating the scatter plot for Figure 1
Figure1_plot <- ggplot(data = Figure1_data) +
  # First group: reg == 15 | reg == 18 | reg == 19
  geom_point(data = subset(Figure1_data, reg %in% c(15, 18, 19)),
             aes(x = mafia, y = gdppercap), shape = 17, color = "black") +
  geom_text(data = subset(Figure1_data, reg == 15), # Campania
            aes(x = mafia, y = gdppercap, label = region_label), vjust = -1.5, hjust = 0.1, color = "black") + 
  geom_text(data = subset(Figure1_data, reg == 18), # Calabria
            aes(x = mafia, y = gdppercap, label = region_label), vjust = -1, hjust = 0.5, color = "black") + 
  geom_text(data = subset(Figure1_data, reg == 19), # Sicily
            aes(x = mafia, y = gdppercap, label = region_label), vjust = 0.4, hjust = -0.3, color = "black") + 
  
  # Second group: reg == 16 | reg == 17
  geom_point(data = subset(Figure1_data, reg %in% c(16, 17)),
             aes(x = mafia, y = gdppercap), shape = 2, color = "black") +
  geom_text(data = subset(Figure1_data, reg == 16), # Apulia
            aes(x = mafia, y = gdppercap, label = region_label), vjust = 0.2, hjust = -0.2, color = "black") + 
  geom_text(data = subset(Figure1_data, reg == 17), # Basilicata
            aes(x = mafia, y = gdppercap, label = region_label), vjust = 0.2, hjust = -0.2, color = "black") + 
  
  # Third group: reg <= 12 | reg == 20
  geom_point(data = subset(Figure1_data, reg <= 12 | reg == 20),
             aes(x = mafia, y = gdppercap), shape = 1, color = "black") +
  
  # Customizing labels and removing legend
  labs(x = "Presence of Criminal Organisations", 
       y = "GDP Per Capita",
       caption = "Self Replication of Figure 1: Mafia-type Criminal Organisations and GDP Per Capita Across Italian Regions,\nAverage Over the Period 1983–2007, from Pinotti (2015)") +
  theme_minimal() +
  theme(
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10)),
    legend.position = "none",
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    plot.caption = element_text(hjust = 0.5, face = "italic", size = 8)
  ) +
  scale_y_continuous(limits = c(5000, 16000)) +
  scale_x_continuous(limits = c(0, 2))

# Print Figure 1
print(Figure1_plot)

# FIGURE 3###########################################################

custom_regions <- c("Sicily", "Campania", "Calabria", "Apulia", "Basilicata")

# Ensure correct filtering of custom regions
Figure3_custom_data <- MafiaSynth %>%
  filter(year > 1983 & year <= 2007) %>%
  group_by(region, region_label, reg) %>%
  summarise(murders = mean(murd, na.rm = TRUE),
            mafia_allegations = mean(mafia, na.rm = TRUE))

# Omit regions with reg > 20 (or any other criteria)
Figure3_custom_data <- Figure3_custom_data %>%
  filter(reg > 0 & reg < 21)

# Creating the scatter plot with custom markers and labels for Figure 3
Figure3_plot <- ggplot(data = Figure3_custom_data, aes(x = mafia_allegations, y = murders)) +
  geom_point(aes(shape = ifelse(region_label %in% custom_regions, region_label, "default"),
                 fill = ifelse(region_label %in% custom_regions, region_label, "default")),
             size = 3, color = "black") +
  
  # Define custom shapes for specific regions
  scale_shape_manual(values = c("Sicily" = 23, "Campania" = 23, "Calabria" = 23, 
                                "Apulia" = 24, "Basilicata" = 24, "default" = 21)) +
  
  # Define custom fill colors for specific regions
  scale_fill_manual(values = c("Sicily" = "black", "Campania" = "black", 
                               "Calabria" = "black", "Apulia" = "white", 
                               "Basilicata" = "gray", "default" = "gray")) +
  
  # Add text labels only for the custom regions
  geom_text(data = subset(Figure3_custom_data, region_label %in% custom_regions),
            aes(label = region_label), hjust = 0, nudge_x = 0.02, color = "black") +
  
  # Customizing labels and removing legend
  labs(x = "Mafia Allegations (art. 416 bis) per 100,000 Inhabitants", 
       y = "Homicides per 100,000 Inhabitants",
       caption = "Self Replication of Figure 3: Mafia-type Criminal Organisations and Murders Across Italian Regions,\nAverage Over the Period 1983–2007, from Pinotti (2015)") +
  theme_minimal() +
  theme(
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10)),
    legend.position = "none",
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    plot.caption = element_text(hjust = 0.5, face = "italic", size = 8)
  ) +
  # Set axis limits as the paper
  scale_y_continuous(limits = c(0, 7)) +
  scale_x_continuous(limits = c(0, 2))

# Print Figure 3
print(Figure3_plot)


# FIGURE 4_############################################

# Filtering for the summary of regions 
# 21 NEW Regions where Mafia entered (treatment group)
# 22 HIS Regions where Mafia previously dominated (Excluded regions)
# 23 STH South Regions with no Mafia
# 24 NTH Center North with no Mafia
# 25 OTH All Regions of Italy

Figure4_data <- MafiaSynth %>% 
  filter(reg > 20, year>1955) %>%
  select(murd, year, region)

# Split for each region with the murder stat
Figure4_wide <- Figure4_data %>%
  pivot_wider(names_from = region, values_from = murd)

# Custom labels for the legend
custom_labels <- c("NEW" = "Apulia and Basilicata", 
                   "HIS" = "Historical Mafia Regions (Sicily, Campania and Calabria)",
                   "STH" = "Rest of South", 
                   "NTH" = "Centre-North")

# Graph of Figure 4
Figure4_plot <- ggplot(Figure4_wide, aes(x = year)) +
  # Historical Mafia Regions (HIS)
  geom_line(aes(y = `HIS`, color = "HIS", linetype = "HIS"), size = 1) +
  geom_point(aes(y = `HIS`, color = "HIS", shape = "HIS"), size = 2) +
  
  # Apulia and Basilicata (NEW)
  geom_line(aes(y = `NEW`, color = "NEW", linetype = "NEW"), size = 1) +
  geom_point(aes(y = `NEW`, color = "NEW", shape = "NEW"), size = 2) +
  
  # Rest of South (STH)
  geom_line(aes(y = `STH`, color = "STH", linetype = "STH"), size = 1) +
  geom_point(aes(y = `STH`, color = "STH", shape = "STH"), size = 2) +
  
  # Centre-North (NTH) with dotted line
  geom_line(aes(y = `NTH`, color = "NTH", linetype = "NTH"), size = 1) +
  geom_point(aes(y = `NTH`, color = "NTH", shape = "NTH"), size = 2) +
  
  # Labels without the title
  labs(x = "Years", y = "Homicides Every 100,000 Inhabitants", 
       caption = "Self Replication of Fig. 4. Murder Rate Over Time Across Different Areas in Italy, Years 1955–2007") +
  
  # Customizing colors, shapes, and linetypes with descriptive labels
  scale_color_manual(name = "Region", 
                     values = c("NEW" = "black", "HIS" = "gray10", 
                                "STH" = "gray50", "NTH" = "gray70"),
                     labels = custom_labels) +
  scale_shape_manual(name = "Region", 
                     values = c("NEW" = 24, "HIS" = 17, 
                                "STH" = 15, "NTH" = 16),
                     labels = custom_labels) +
  scale_linetype_manual(name = "Region", 
                        values = c("NEW" = "solid", "HIS" = "solid", 
                                   "STH" = "solid", "NTH" = "dotted"),
                        labels = custom_labels) +
  
  # Formating the labels and axis to coincide with Pinotti (2015)
  scale_x_continuous(limits = c(1956, 2007), breaks = seq(1956, 2007, by = 2)) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),  # Rotate x-axis labels
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10)),
    legend.position = "bottom",
    panel.grid = element_blank(),  # Remove gridlines
    panel.border = element_rect(colour = "black", fill = NA, size = 1),
    plot.caption = element_text(hjust = 0.5, face = "italic", size = 8)
  ) +
  scale_y_continuous(limits = c(0, 10))
  print(Figure4_plot)
  
  
# FIGURE 5_#######################################################################
  
  # Making the cluster of years
    Figure5_data <- MafiaSynth %>%
    mutate(decade = case_when(
      year >= 1960 & year <= 1965 ~ "1960-65",
      year > 1965 & year <= 1970 ~ "1965-70",
      year >= 1970 & year <= 1975 ~ "1970-75",
      year >= 1975 & year <= 1980 ~ "1975-80",
      year >= 1980 & year <= 1985 ~ "1980-85",
      year >= 1985 & year <= 1990 ~ "1985-90",
      year >= 1990 & year <= 1995 ~ "1990-95",
      TRUE ~ NA_character_  # Drop if decade is not in these ranges
    ))
  
  # Filter only for the summary of regions NEW,HIS and OTH
    Figure5_data  <- Figure5_data  %>%
    filter(reg %in% c(21, 22, 25))
  
  # GDP growth rate
    Figure5_data <- Figure5_data %>%
    arrange(reg, year) %>%
    group_by(reg) %>%
    mutate(gdpgwt = (100*(gdppercap - lag(gdppercap)) / lag(gdppercap))) %>%
    ungroup()
    
    Figure5_data <- Figure5_data %>%
    filter(!is.na(decade))
    
    Figure5_collapsed <- Figure5_data %>%
      group_by(region, decade) %>%
      summarize(gdpgwt = mean(gdpgwt, na.rm = TRUE)) %>%
      ungroup()
    
    #From long to wide format
    Figure5_wide <- Figure5_collapsed %>%
      pivot_wider(names_from = region, values_from = gdpgwt)
    Figure5_wide <- Figure5_wide %>%
      rename(
        "Sicily, Campania, and Calabria" = HIS,
        "Apulia and Basilicata" = NEW,
        "Rest of Italy" = OTH
      )
    
    Figure5_long <- Figure5_wide %>%
      pivot_longer(cols = c("Sicily, Campania, and Calabria", "Apulia and Basilicata", "Rest of Italy"),
                   names_to = "Region",
                   values_to = "GDP_Growth_Rate")
    
    #Order the summary to fit the paper for Pinotti (2015)
    Figure5_long$Region <- factor(Figure5_long$Region, 
                                  levels = c("Apulia and Basilicata", "Sicily, Campania, and Calabria", "Rest of Italy"))
    
    
    #Figure 5 Graph
    Figure5_plot <- ggplot(Figure5_long, aes(x = decade, y = GDP_Growth_Rate, fill = Region)) +
      geom_bar(stat = "identity", position = "dodge", color = "black") +
      scale_fill_manual(values = c("gray20", "gray50", "white")) +  # Gray scale colors
      labs(x = "", y = "", fill = "",caption= "Self Replication of Figure 5.Growth Rate of GDP Per Capita Across Different Areas in Italy, Different Sub-periods During the
      Post-war Years") +
      theme_minimal() +
      theme(
        axis.title.x = element_blank(),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.text.x = element_text(size = 10),
        axis.text.y = element_text(size = 10),
        legend.position = "bottom",
        legend.text = element_text(size = 10),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.caption = element_text(hjust = 0.5, face = "italic", size = 8)
      ) +
      scale_y_continuous(labels = scales::percent_format(scale = 1), limits = c(0, 8, by = 1))  # Adjust y-axis scale to percentage
    
    print(Figure5_plot)
    

#Descriptive Statistics for Replication paper_########################
    
   #checking Balanced panel data
    
        #Panel data required format for Syth package
        #i is reg and t year 
        MafiaSynth <- MafiaSynth %>%
        arrange(reg, year)
    
        #Checking the number of obs of each region
        obs_count <- MafiaSynth %>%
        group_by(reg) %>%
        summarise(num_years = n_distinct(year))
        print(obs_count,n=25)
        #The 25 regions has the same number of observations
    
        #Total number of periods
        total_years <- MafiaSynth %>%
        summarise(total_years = n_distinct(year)) %>%
        pull(total_years)
        total_years
        #All the observations has the same number of years
      
        #Balanced panel data
        balance_review <- obs_count %>%
        mutate(is_balanced = num_years == total_years)
        balance_review
        #The data is balanced
      
        
     #Statistical power___________________________________________________________________________________________   
       
        
        
        ##TABLE A0 COMPARATIVE STATISTICS BETWEEN TREATED, CONTROL AND EXCLUDED REGIONS######################################
        
              #Taking off from the dataset the summary of regions
                Mafia_Comparative <- MafiaSynth %>%
                filter(reg %in% c(1:20 ) & year < 1970)
        
              #Defining the groups of treated, control and excluded according to paper
                Mafia_Comparative <- Mafia_Comparative %>%
                mutate(
                group = case_when(
                reg %in% c(16, 17) ~ "Treated",
                reg %in% c(1:14, 20) ~ "Control",
                reg %in% c(15, 18, 19) ~ "Excluded",
                TRUE ~ NA_character_
                ),
                group = factor(group, levels = c("Treated", "Control", "Excluded"))  # Setting the order of the factor
                )
          
        
                #Means of each group
                comparative_stats <- Mafia_Comparative %>%
                group_by(group) %>%
                summarise(
                Mean_GDP_Per_Capita = round(mean(gdppercap, na.rm = TRUE), 1),
                Mean_InvRate = round(mean(invrate, na.rm = TRUE), 1),
                Mean_Pop_Density = round(mean(density, na.rm = TRUE), 1),
                Mean_Murder_Rate = round(mean(murd, na.rm = TRUE), 1),
                Mean_Theft_Rate = round(mean(theft, na.rm = TRUE), 1),
                Mean_Industry_Value_Added = round(mean(vain, na.rm = TRUE), 1),
                Mean_Gross_Fixed_Investment = round(mean(inv, na.rm = TRUE), 1),
                Mean_Secondary_School_Enrollment = round(mean(secsc, na.rm = TRUE), 1),
                Mean_Electricity_Consumption = round(mean(kwpop, na.rm = TRUE), 1),
                Total_Observations = n()  # No need to round, as this is a count
                )
        
                ## Create a polished table using kableExtra###########################
                comparative_stats %>%
                kable("html", caption = "Table A0: Comparative Means for Treated, Excluded, and Control Regions before treatment (<1970)",
                  col.names = c("Group", "GDP Per Capita", 
                                #"SD GDP Per Capita", 
                                "Inv. Rate", 
                                #"SD Inv. Rate",
                                "Pop. Density", 
                                #"SD Pop. Density", 
                                "Murder Rate", 
                                #"SD Murder Rate",
                                "Theft Rate", 
                                #"SD Theft Rate",
                                "Industry Value Added", 
                                #"SD Industry Value Added", 
                                "Gross Fixed Investment", 
                                #"SD Gross Fixed Investment", 
                                "Sec. School Enrollment", 
                                #"SD Sec. School Enrollment", 
                                "Electricity Consumption", 
                                #"SD Electricity Consumption", 
                                "# Observations")) %>%
                  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                          full_width = F, position = "left") %>%
                  column_spec(1, bold = TRUE, border_right = TRUE) %>%
                  column_spec(2:11, border_right = TRUE) %>%
                  row_spec(0, bold = TRUE, color = "white", background = "black") %>%
                  row_spec(1:3, background = "#F7F7F7")

                  # Standard Deviations##############################################################
                  ###################################################################################
                
                  comparative_sd <- Mafia_Comparative %>%
                  group_by(group) %>%
                  summarise(
                  SD_GDP_Per_Capita = sd(gdppercap, na.rm = TRUE),
                  SD_InvRate = sd(invrate, na.rm = TRUE),
                  SD_Pop_Density = sd(density, na.rm = TRUE),
                  SD_Murder_Rate = sd(murd, na.rm = TRUE),
                  SD_Theft_Rate = sd(theft, na.rm = TRUE),
                  SD_Industry_Value_Added = sd(vain, na.rm = TRUE),
                  SD_Gross_Fixed_Investment = sd(inv, na.rm = TRUE),
                  SD_Secondary_School_Enrollment = sd(secsc, na.rm = TRUE),
                  SD_Electricity_Consumption = sd(kwpop, na.rm = TRUE),
                  )
          
                  # Create a polished table using kableExtra of SD
                  comparative_sd %>%
                  kable("html", caption = "Table A0: Standard Dev",
                  col.names = c("Group", "SD GDP Per Capita","SD Inv. Rate",
                                "SD Pop. Density", "SD Murder Rate",
                                "SD Mafia Presence",
                                "SD Industry Value Added", 
                                "SD Gross Fixed Investment","SD Sec. School Enrollment", 
                                "SD Electricity Consumption")) %>%
                  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                          full_width = F, position = "left") %>%
                  column_spec(1, bold = TRUE, border_right = TRUE) %>%
                  column_spec(2:10, border_right = TRUE) %>%
                  row_spec(0, bold = TRUE, color = "white", background = "#D7261E") %>%
                  row_spec(1:3, background = "#F7F7F7")
          
          
        #Missing Values##################################################################################
                
                  # Filter the dataset to only include rows before 1970
                  pre_treatment_data <- MafiaSynth %>%
                    filter(year < 1970 & reg<21)
                  
                  # Identify missing values and group by region and year
                  missing_values_periods <- pre_treatment_data %>%
                    group_by(region_label) %>%
                    summarise(
                      Missing_GDP_Per_Capita = list(year[is.na(gdppercap)]),
                      Missing_InvRate = list(year[is.na(invrate)]),
                      Missing_Pop_Density = list(year[is.na(density)]),
                      Missing_Murder_Rate = list(year[is.na(murd)]),
                      Missing_Theft_Rate = list(year[is.na(theft)]),
                      Missing_Mafia_Presence = list(year[is.na(mafia)]),
                      Missing_Industry_Value_Added = list(year[is.na(vain)]),
                      Missing_Gross_Fixed_Investment = list(year[is.na(inv)]),
                      Missing_Secondary_School_Enrollment = list(year[is.na(secsc)]),
                      Missing_Electricity_Consumption = list(year[is.na(kwpop)]),
                      Total_Observations = n()
                    )
                  
                  # Convert list of years to a comma-separated string
                  missing_values_periods <- missing_values_periods %>%
                    mutate(
                      Missing_GDP_Per_Capita = sapply(Missing_GDP_Per_Capita, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_InvRate = sapply(Missing_InvRate, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_Pop_Density = sapply(Missing_Pop_Density, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_Murder_Rate = sapply(Missing_Murder_Rate, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_Theft_Rate = sapply(Missing_Theft_Rate, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_Mafia_Presence = sapply(Missing_Mafia_Presence, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_Industry_Value_Added = sapply(Missing_Industry_Value_Added, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_Gross_Fixed_Investment = sapply(Missing_Gross_Fixed_Investment, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_Secondary_School_Enrollment = sapply(Missing_Secondary_School_Enrollment, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None"),
                      Missing_Electricity_Consumption = sapply(Missing_Electricity_Consumption, function(x) if(length(x) > 0) paste(x, collapse = ", ") else "None")
                    )
                  
                  # Create a polished table using kableExtra
                  missing_values_periods %>%
                    kable("html", caption = "Table A1: Missing Values by Region and Periods Before Treatment (<1970)",
                          col.names = c("Region", 
                                        "GDP Per Capita", "Inv. Rate", "Pop. Density", 
                                        "Murder Rate", "Theft Rate", "Mafia Presence", 
                                        "Industry Value Added", "Gross Fixed Investment", 
                                        "Sec. School Enrollment", "Electricity Consumption", 
                                        "Total Observations")) %>%
                    kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                                  full_width = F, position = "left") %>%
                    column_spec(1, bold = TRUE, border_right = TRUE) %>%
                    column_spec(2:11, border_right = TRUE) %>%
                    row_spec(0, bold = TRUE, color = "white", background = "black") %>%
                    row_spec(1:nrow(missing_values_periods), background = "#F7F7F7")
                  
                  

#ECONOMIC MODEL SYNTHETHIC MODEL REPLICATION#########################################################
  
 #TABLE 1_______________________________________________________________________________________________
                  
                   # Prepare the data for the synthetic control method
                    dataprep.out <- dataprep(
                    foo=MafiaSynth,
                    predictors = c("gdppercap","invrate","shvain","shvaag","shvams",
                                   "shvanms","shskill","density"),
                    predictors.op = "mean",
                    special.predictors = NULL,
                    dependent = "gdppercap",
                    unit.variable = "reg",
                    time.variable = "year",
                    treatment.identifier = 21,
                    controls.identifier = c(1:14,20),
                    time.predictors.prior = 1951:1960,
                    time.optimize.ssr = 1951:1960,
                    unit.names.variable = "region_label",
                    time.plot = 1951:1960
                  )
                  
                  # Define the control units for using on Table 1
                  control_units <- c(1:14, 20)
                  
                  # Run the synthetic control method
                  set.seed(1) #Same seed as the replication paper Becker et al. (2017)
                  synth.out <- synth(dataprep.out)
                  
                  # Extract solution weights
                  w_synth_w <- as.numeric(synth.out$solution.w) #Weights for Control Units (Solution Weights)
                  w_synth_v <- as.numeric(synth.out$solution.v) #Variable weights assigned to each predictor variable
                  
                  w_synth_w
                  w_synth_v
                 
                  
                  #TABLE 1 DESIGN_____________________________________________________________________
                  # 1. Calculate the Treated Region's (Apulia and Basilicata) Characteristics
                  treated_region <- MafiaSynth %>%
                    filter(reg == 21, year >= 1951 & year <= 1960) %>%
                    summarise(
                      GDP_per_capita = mean(gdppercap, na.rm = TRUE),
                      Investment_GDP = mean(invrate, na.rm = TRUE),
                      VA_industry = mean(shvain, na.rm = TRUE),
                      VA_agriculture = mean(shvaag, na.rm = TRUE),
                      VA_services = mean(shvams, na.rm = TRUE),
                      VA_public = mean(shvanms, na.rm = TRUE),
                      Human_capital = mean(shskill, na.rm = TRUE),
                      Population_density = mean(density, na.rm = TRUE)
                    )%>%
                    mutate(Group = "Apulia and Basilicata")

                  # 2. Calculate the Synthetic Control's Characteristics using synth.w
                  # Create a named vector of weights
                  control_weights <- setNames(as.numeric(synth.out$solution.w), control_units)
                  
                  # Compute the weighted average for the synthetic control
                  synthetic_control <- MafiaSynth %>%
                    filter(reg %in% control_units, year >= 1951 & year <= 1960) %>%
                    group_by(reg) %>%
                    summarise(
                      GDP_per_capita = mean(gdppercap, na.rm = TRUE),
                      Investment_GDP = mean(invrate, na.rm = TRUE),
                      VA_industry = mean(shvain, na.rm = TRUE),
                      VA_agriculture = mean(shvaag, na.rm = TRUE),
                      VA_services = mean(shvams, na.rm = TRUE),
                      VA_public = mean(shvanms, na.rm = TRUE),
                      Human_capital = mean(shskill, na.rm = TRUE),
                      Population_density = mean(density, na.rm = TRUE)
                    ) %>%
                    mutate(Weight = control_weights[as.character(reg)]) %>%
                    summarise_all(~ sum(. * Weight, na.rm = TRUE)) %>%
                    mutate(Group = "Synthetic Control")
                  
                  # 3. Combine results into a single table (this is the comparission between treatment and synthetic controls)
                  table_1 <- treated_region %>%
                    bind_rows(synthetic_control) %>%
                    select(Group, everything()) %>%
                    pivot_longer(cols = -Group, names_to = "Variable", values_to = "Value") %>%
                    pivot_wider(names_from = Group, values_from = Value) %>%
                    filter(!Variable %in% c("reg", "Weight"))  # Remove unwanted rows
                    print(table_1)
                    
                  # 4. Creating the all control regions section in Table 1
                    
                    Table1_Averages<-MafiaSynth%>%
                      filter(reg %in% c(1:14, 20) & year >= 1951 & year <= 1960) %>%
                      summarise(Avg_GDPpercap = round(mean(gdppercap, na.rm = TRUE),0),
                                Avg_Investment = round(mean(invrate, na.rm = TRUE),2),
                                Avg_VA_industry = round(mean(shvain, na.rm = TRUE),2),
                                Avg_VA_agriculture = round(mean(shvaag, na.rm = TRUE),2),
                                Avg_VA_services = round(mean(shvams, na.rm = TRUE),2),
                                Avg_VA_public = round(mean(shvanms, na.rm = TRUE),2),
                                Avg_human_capital = round(mean(shskill, na.rm = TRUE),2),
                                Avg_density = round(mean(density, na.rm = TRUE),2)
                                )
                    Table1_SD<-MafiaSynth%>%
                      filter(reg %in% c(1:14, 20) & year >= 1951 & year <= 1960) %>%
                      summarise(SD_GDPpercap = round(sd(gdppercap, na.rm = TRUE),0),
                                SD_Investment = round(sd(invrate, na.rm = TRUE),2),
                                SD_VA_industry = round(sd(shvain, na.rm = TRUE),2),
                                SD_VA_agriculture = round(sd(shvaag, na.rm = TRUE),2),
                                SD_VA_services = round(sd(shvams, na.rm = TRUE),2),
                                SD_VA_public = round(sd(shvanms, na.rm = TRUE),2),
                                SD_human_capital = round(sd(shskill, na.rm = TRUE),2),
                                SD_density = round(sd(density, na.rm = TRUE),2)
                      )
                    Table1_min<-MafiaSynth%>%
                      filter(reg %in% c(1:14, 20) & year >= 1951 & year <= 1960) %>%
                      summarise(min_GDPpercap = round(min(gdppercap, na.rm = TRUE),0),
                                min_Investment = round(min(invrate, na.rm = TRUE),2),
                                min_VA_industry = round(min(shvain, na.rm = TRUE),2),
                                min_VA_agriculture = round(min(shvaag, na.rm = TRUE),2),
                                min_VA_services = round(min(shvams, na.rm = TRUE),2),
                                min_VA_public = round(min(shvanms, na.rm = TRUE),2),
                                min_human_capital = round(min(shskill, na.rm = TRUE),2),
                                min_density = round(min(density, na.rm = TRUE),2)
                      )
                    Table1_max<-MafiaSynth%>%
                      filter(reg %in% c(1:14, 20) & year >= 1951 & year <= 1960) %>%
                      summarise(max_GDPpercap = round(max(gdppercap, na.rm = TRUE),0),
                                max_Investment = round(max(invrate, na.rm = TRUE),2),
                                max_VA_industry = round(max(shvain, na.rm = TRUE),2),
                                max_VA_agriculture = round(max(shvaag, na.rm = TRUE),2),
                                max_VA_services = round(max(shvams, na.rm = TRUE),2),
                                max_VA_public = round(max(shvanms, na.rm = TRUE),2),
                                max_human_capital = round(max(shskill, na.rm = TRUE),2),
                                max_density = round(max(density, na.rm = TRUE),2)
                      )
                    
                    # Ensure all data frames have consistent column names before binding
                    colnames(Table1_SD) <- colnames(Table1_Averages)
                    colnames(Table1_min) <- colnames(Table1_Averages)
                    colnames(Table1_max) <- colnames(Table1_Averages)
                    
                    # Bind the four data frames (Averages, SD, Min, Max) by rows
                    Table1_combined <- rbind(Table1_Averages, Table1_SD, Table1_min, Table1_max)
                    
                    # Transpose the data frame so that variables are rows and statistics are columns
                    Table1_transposed <- as.data.frame(t(Table1_combined))
                    
                    # Rename the columns to meaningful labels
                    colnames(Table1_transposed) <- c("Average", "SD", "Min", "Max")
                    
                    # Add a column for the variable names
                    Table1_transposed$Variable <- rownames(Table1_transposed)
                    
                    # Reorder the columns so that 'Variable' is the first column
                    Table1_regioncontrols <- Table1_transposed[, c("Variable", "Average", "SD", "Min", "Max")]
                    Table1_regioncontrols$Variable <- c(
                      "GDP_per_capita",
                      "Investment_GDP",
                      "VA_industry",
                      "VA_agriculture",
                      "VA_services",
                      "VA_public",
                      "Human_capital",
                      "Population_density"
                    )
                    # Reset row names to remove the unnamed column
                    row.names(Table1_regioncontrols) <- NULL
                    print(Table1_regioncontrols)

                    # Ensure that both tables have the Variable column as a common identifier
                    Table1_final <- merge(table_1, Table1_regioncontrols, by = "Variable")
                    
                    # View the combined table
                    print(Table1_final)
                    
                    # Create the LaTeX table using kable
                    latex_table <- kable(Table1_final, format = "latex", booktabs = TRUE, caption = "Pre-treatment Characteristics in Apulia and Basilicata and in the Synthetic Control, Average Over the Period 1951-60", col.names = c("Variable", "Apulia and Basilicata", "Synthetic Control", "Average", "SD", "Min", "Max"))
                    
                    # Print the LaTeX code for the table
                    cat(latex_table)


  #FIGURE 6_______________________________________________________________________________________________
                    
                    # Extract solution weights from the synthetic control analysis
                    weights <- synth.out$solution.w
                    
                    # Create a named vector for the weights, with the names being the control unit region codes
                    weights <- setNames(as.numeric(weights), as.character(control_units))
                    
                    # Actual GDP per capita for Apulia and Basilicata (treated unit)
                    gdp_treated <- MafiaSynth %>%
                      filter(reg == 21) %>%
                      select(year, gdppercap) %>%
                      rename(treatgdp = gdppercap)
                    
                    # Synthetic GDP per capita (weighted average of control units)
                    gdp_synthetic <- MafiaSynth %>%
                      filter(reg %in% control_units) %>%
                      group_by(year) %>%
                      summarise(synthgdp = sum(gdppercap * weights[as.character(reg)], na.rm = TRUE))
                    
                    # Combine the actual and synthetic GDP per capita into one dataset
                    gdp_combined <- gdp_treated %>%
                      left_join(gdp_synthetic, by = "year")
                    
                    # Figure 6: GDP per capita over time____________________________________________________________________________________
                
                    # Create the plot
                    ggplot(gdp_combined, aes(x = year)) +
                      geom_line(aes(y = synthgdp, color = "Synthetic Control"), linetype = "dashed") +
                      geom_line(aes(y = treatgdp, color = "Actual with Mafia"), size = 1) +
                      labs(
                        y = "GDP Per Capita, Constant 1990 Euros",
                        x = "",
                        caption = "Replication Fig. 6. GDP Per Capita in the Treated Region \nand in the Synthetic Control, Years 1951–2007"
                      ) +
                      scale_x_continuous(breaks = seq(1955, 2005, by = 10)) +
                      theme_minimal() +
                      theme(
                        legend.position = "bottom",
                        legend.title = element_blank(),
                        axis.title.y = element_text(margin = margin(r = 15)),
                        axis.text.y = element_text(margin = margin(l = 5)),
                        legend.text = element_text(size = 10),
                        plot.caption = element_text(hjust = 0.5, size = 10, margin = margin(t = 20)),
                        plot.margin = unit(c(1, 1, 4, 1), "cm")  # Extra space at the bottom
                      ) +
                      guides(color = guide_legend(nrow = 1)) +
                      annotate("text", x = 1960, y = 12000, label = "Matching Period", hjust = 0.5) +
                      geom_vline(xintercept = 1960, linetype = "dotted") +
                      scale_color_manual(values = c("Actual with Mafia" = "black", "Synthetic Control" = "grey40"))
                    
  #FIGURE 7_______________________________________________________________________________________________
                    
                    ## Assuming gdp_combined and weights have already been calculated and exist in the environment
                    
                    # GDP per capita gap
                    gdp_combined <- gdp_combined %>%
                      mutate(gapgdp = (treatgdp - synthgdp) / synthgdp * 100)
                    
                    # Murder Rate Difference
                    # Assuming you have a similar setup for murder rates as you have for GDP per capita
                    murder_treated <- MafiaSynth %>%
                      filter(reg == 21) %>%
                      select(year, murd) %>%
                      rename(treatmurd = murd)
                    
                    murder_synthetic <- MafiaSynth %>%
                      filter(reg %in% control_units) %>%
                      group_by(year) %>%
                      summarise(synthmurd = sum(murd * weights[as.character(reg)], na.rm = TRUE))
                    
                    murder_combined <- murder_treated %>%
                      left_join(murder_synthetic, by = "year") %>%
                      mutate(gapmurd = treatmurd - synthmurd)
                    
                    # Step 3: Combine GDP and Murder data
                    combined_data <- gdp_combined %>%
                      left_join(murder_combined, by = "year")
                    
                    # Step 4: Create the plot
                    ggplot(combined_data, aes(x = year)) +
                      # Shaded area
                      geom_rect(aes(xmin = 1975, xmax = 1980, ymin = -20, ymax = 20), fill = "grey80", alpha = 0.5) +
                      
                      # GDP per capita gap
                      geom_bar(aes(y = gapgdp), stat = "identity", fill = "grey60") +
                      
                      # Murder rate difference
                      geom_line(aes(y = gapmurd * 5, color = "Murder Rate Difference"), size = 1) +
                      
                      # Labels and titles
                      labs(
                        y = "GDP per capita, % gap",
                        x = "",
                        caption = "Replication Fig. 7. GDP Per Capita and Murder Rate in the Treated Region \nand in the Synthetic Control, Estimated Gap, Years 1951–2007"
                      ) +
                      
                      # Secondary y-axis for murder rate
                      scale_y_continuous(sec.axis = sec_axis(~./5, name = "Murder Rate Difference")) +
                      
                      # X-axis settings
                      scale_x_continuous(breaks = seq(1955, 2005, by = 10)) +
                      
                      # Theme settings
                      theme_minimal() +
                      theme(
                        legend.position = "bottom",
                        legend.title = element_blank(),
                        axis.title.y = element_text(margin = margin(r = 15)),
                        axis.title.y.right = element_text(margin = margin(l = 15)),
                        plot.caption = element_text(hjust = 0.5, size = 10, margin = margin(t = 20)),
                        plot.margin = unit(c(1, 1, 4, 1), "cm")  # Extra space at the bottom
                      ) +
                      
                      # Legend settings
                      scale_color_manual(values = c("Murder Rate Difference" = "black")) +
                      guides(color = guide_legend(nrow = 1)) +
                      
                      # Shaded area label
                      annotate("text", x = 1977.5, y = 15, label = "Mafia Outbreak", hjust = 0.5, size = 3)
                    
   
  #TABLE 2_______________________________________________________________________________________________
                    
                   #Defining year ranges in 'period' column
                    
                    combined_data <- combined_data %>%
                      mutate(period = case_when(
                        year >= 1951 & year <= 1960 ~ "1951-1960",
                        year >= 1961 & year <= 1970 ~ "1961-1970",
                        year >= 1971 & year <= 1975 ~ "1971-1975",
                        year >= 1976 & year <= 1980 ~ "1976-1980",
                        year >= 1981 & year <= 1990 ~ "1981-1990",
                        year >= 1991 & year <= 2000 ~ "1991-2000",
                        year >= 2001 & year <= 2007 ~ "2001-2007"
                      ))
                    
                    rangeyears_Table2<-combined_data %>%
                      group_by(period) %>%
                      summarise(
                        treatgdp = round(mean(treatgdp, na.rm = TRUE),0),
                        synthgdp = round(mean(synthgdp, na.rm = TRUE),0),
                        gapgdp = round(mean(gapgdp, na.rm = TRUE),1),
                        treatmurd = round(mean(treatmurd, na.rm = TRUE),1),
                        synthmurd = round(mean(synthmurd, na.rm = TRUE),1),
                        gapmurd = round(mean(gapmurd, na.rm = TRUE),1)
                      )
                    
                    rangeyears_Table2<- rangeyears_Table2%>%
                      arrange(factor(period, levels = c(
                        "1951-1960", "1961-1970", "1971-1975", "1976-1980", 
                        "1981-1990", "1991-2000", "2001-2007"
                      )))
                    
                    print(rangeyears_Table2)
                    
                    #For specific years in the table2
                    specific_years <- c(1974, 1979, 1989, 2007)
                    
                    specificyears_Table2 <- combined_data %>%
                      filter(year %in% specific_years) %>%
                      select(year, treatgdp, synthgdp, gapgdp, treatmurd, synthmurd, gapmurd) %>%
                      mutate(
                        treatgdp = round(treatgdp, 1),
                        synthgdp = round(synthgdp, 1),
                        gapgdp = round(gapgdp, 1),
                        treatmurd = round(treatmurd, 1),
                        synthmurd = round(synthmurd, 1),
                        gapmurd = round(gapmurd, 1)
                      ) %>%
                      rename(period = year)
                  
                    print(specificyears_Table2)
                    
                    #Merge of both tables to create TABLE 2
                    specificyears_Table2 <- specificyears_Table2 %>%
                      mutate(period = as.character(period))
                    
                    Table2_final <- bind_rows(rangeyears_Table2, specificyears_Table2)
                    print(Table2_final )
                    
                    latex_table <- xtable(Table2_final)
                    print(latex_table, type = "latex")
                    #LaTeX table to a .tex file
                    print(latex_table, type = "latex", file = "Table2_final.tex")
                    
                    
######################################################################################################
#Using MSCMT
######################################################################################################
   
    #I have never use the method of MSCMT in R so the code is partially from Pinetti (2015) and from
                    #Becker et al (2017)

    # I ask chat gpt to Define the specification for the replication of Becker to my own code previously
    #ensembled from the Synth package since the authors import the weights from other software
    
                    # Convert your dataset to the list format required by MSCMT
                    SyntheticMSCMT <- listFromLong(MafiaSynth, "reg", "year", "region")  
                    
                    # Specify the treated unit (Apulia and Basilicata)
                    treated.unit <- "NEW"
                    
                    # Specify the control units (e.g., regions without treatment)
                    control.units <- c(colnames(SyntheticMSCMT[[1]])[c(1:14,20)])
                    
                    # Define the dependent variable (e.g., GDP per capita)
                    dependent <- "gdppercap"
                    
                    # List the predictor variables used to match control units to the treated unit
                    predictors <- c("gdppercap", "invrate", "shvain", "shvaag", "shvams", "shvanms", "shskill", "density")
                    
                    # Define the time periods for the dependent variable (pre-treatment period)
                    times.dep <- matrix(c(1951, 1960), nrow=2, ncol=1)  # 1951-1960 period
                    colnames(times.dep) <- dependent
                    
                    # Define the time periods for the predictor variables (the same as times.dep if before treatment)
                    times.pred <- matrix(c(1951, 1960), nrow=2, ncol=length(predictors))
                    colnames(times.pred) <- predictors
                    
                    # Specify the aggregation functions to be used for each predictor (mean in this case)
                    agg.fns <- rep("mean", length(predictors))
                    names(agg.fns) <- predictors
                    
                    # Combine all into a specification object
                    spec_paper <- list(data = SyntheticMSCMT,
                                       treated.unit = treated.unit,
                                       control.units = control.units,
                                       times.dep = times.dep,
                                       times.pred = times.pred,
                                       agg.fns = agg.fns)
                    
                    # Define the main function to execute MSCMT
                    #The main() function will handle the execution of the MSCMT analysis 
                    #based on the specification previously defined
                    main <- function(spec=spec_paper, Options=mscmtOptions) {
                      data          <- spec$data
                      treated.unit  <- spec$treated.unit
                      control.units <- spec$control.units
                      times.dep     <- spec$times.dep
                      times.pred    <- spec$times.pred
                      agg.fns       <- spec$agg.fns
                      
                      res  <- do.call("mscmt",
                                      c(list(data, treated.unit, control.units, times.dep, times.pred, agg.fns),
                                        Options))
                      list(main = res)
                    }	
                    
                    # Define the options for MSCMT
                    #The mscmtOptions list specifies the optimization settings for the MSCMT algorithm. 
                    #To Control parameters like the number of generations (nG), population size (nP)
                    mscmtOptions <- list(outer.optim = "DEoptC",
                                         outer.opar = list(nG = 10000, nP = 1000, waitgen = 1000))
    
                    # Execute the synthetic control analysis
                    res_narrow <- main(spec_paper, mscmtOptions)
                    
                    # Access the result
                    result_MSCMT <- res_narrow$main
                    print(result_MSCMT)
                    plot(result_MSCMT)
                    
                    
                    
    
    