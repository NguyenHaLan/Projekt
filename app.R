# Packages
library(shiny)
library(ggplot2)
library(dplyr)
library(shiny)
library(knitr)
library(dplyr)
library(DescTools)
library(lmom)
library(ggthemes)
library(RColorBrewer)
library(tibble)
library(readr)
library(tidyr)
library(ggplot2)
library(shinydashboard)
library(shinyWidgets)
library(tidyverse)

# Read dataset
titanic <- read.csv("titanic_data.csv")

# Set up factors
titanic$Survived <- as.factor(titanic$Survived)
titanic$Pclass <- as.factor(titanic$Pclass)
titanic$Sex <- as.factor(titanic$Sex)
titanic$Fare <- as.factor(titanic$Sex)
titanic$Embarked <- as.factor(titanic$Embarked)

# Define UI

ui <- fluidPage(
  titlePanel("Case Study on Influence of Different Characteristics on Chances of Survival on The Titanic"),
  
  sidebarLayout(
    sidebarPanel(
      checkboxInput("age", "Age", value = FALSE),
      checkboxInput("gender", "Gender", value = FALSE),
      checkboxInput("class", "Passenger Class", value = FALSE)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Diagram",
          br(),
          tags$h4("Overall Survival Rate"),
          tags$div(style = "border: 1px solid #ccc; padding: 10px;", plotOutput("hist_overview")),
          br(),
          br(),
          tags$div(style = "border: 1px solid #ccc; padding: 10px;", plotOutput("featurePlot")),
          br()
        ),
        tabPanel(
          "Dataset",
          DT::dataTableOutput("datasets")
        )
      )
    )
  )
)

# Define Server
server <- function(input, output) {
  
  gender <- titanic %>%
    group_by(Sex) %>%
    summarise(Count = n())
  
  gender_ratio <- titanic %>%
    group_by(Sex, Survived) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  pclass <- titanic %>%
    group_by(Pclass) %>%
    summarise(Count = n())
  
  Alterstufe <- titanic %>% 
    mutate(age_level = case_when(
      Age < 17                     ~ "Children",
      Age >= 17 & Age < 60         ~ "Adult",
      Age >= 60                    ~ "The Elderly",
      is.na(Age)                   ~ NA_character_
    )) 
  
  Alterstufe_df <- data.frame(
    Survived = Alterstufe$Survived,
    age_level = Alterstufe$age_level,
    Pclass = Alterstufe$Pclass,
    Sex = Alterstufe$Sex)
  
  Alterstufe_df_1 <- drop_na(Alterstufe_df)
  
  Alterstufe_df_2 <- Alterstufe_df_1 %>%
    group_by(age_level) %>%
    summarise(Count = n())
  Alterstufe_df_2_ratio <- Alterstufe_df_1 %>%
    group_by(age_level, Survived) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  Alterstufe_df_3 <- data.frame(
    Survived = Alterstufe$Survived,
    age_level = Alterstufe$age_level,
    Pclass = Alterstufe$Pclass,
    Sex = Alterstufe$Sex)
  
  Alterstufe_df_4 <- drop_na(Alterstufe_df_3)
  
  sex_age_survived <- Alterstufe_df_4 %>%
    group_by(Sex, age_level) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  sex_age_survived_ratio <- Alterstufe_df_4 %>%
    group_by(Sex, age_level, Survived) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  pclass_ratio <- titanic %>%
    group_by(Pclass, Survived) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  pclass_age_ratio <- Alterstufe_df_1 %>%
    group_by(Pclass, age_level) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  pclass_age_survived_ratio <- Alterstufe_df_1 %>%
    group_by(Pclass, age_level, Survived) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  pclass_gender_ratio <- titanic %>%
    group_by(Pclass, Sex) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  pclass_gender_survived_ratio <- titanic %>%
    group_by(Pclass, Sex, Survived) %>%
    summarise(Count = n()) %>%
    mutate(Percentage = round(Count/sum(Count)*100))
  
  # Output on tab Dataset
  output$datasets <- DT::renderDataTable(titanic)
  
  # Generate overview histogram
  output$hist_overview <- renderPlot({
    ggplot(titanic, aes(x = Survived)) +
      geom_bar(aes(fill = Survived),
               position = "stack") +
      labs(x = "Survival Status", y = "Number of Passengers", title = paste("Titanic Overall Survival Rate")) + 
      scale_fill_manual(values = c("cadetblue", "azure2"),
                        labels = c("Not Survived", "Survived")) +
      scale_x_discrete(labels = c("Not Survived", "Survived")) +
      geom_label(stat = "count",
                 aes(label = paste0(round((..count..)/sum(..count..) * 100,), "%")),
                 position = position_stack(vjust = 0.5),
                 fill = "white",
                 color = "black",
                 size = 4,
                 label.padding = unit(0.2, "lines"),
                 label.r = unit(0.1, "lines"),
                 label.size = 0.2) +
      geom_text(stat = "count",
                aes(label = after_stat(count)),
                fontface = "bold",
                vjust = -1) +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  # Generate plots for single features
  output$featurePlot <- renderPlot({
    
    # Check which feature is selected and show the according diagram
    # Generate plot for Age
    if(input$age == TRUE & input$gender == FALSE & input$class == FALSE){
      Alterstufe_df_1%>%
        mutate(age_level = factor(age_level, levels = c( "The Elderly", "Adult", "Children"))) %>%
        ggplot() +
        geom_bar(aes(x = age_level, fill = Survived)) +
        geom_text(data = Alterstufe_df_2,
                  aes(x = age_level, y = Count, label = Count),
                  position = position_dodge(width = 1),
                  vjust = -0.7, 
                  fontface = "bold") +
        geom_label(data = Alterstufe_df_2_ratio, 
                   aes(x = age_level, y = Count, label = paste0(Percentage, "%"), group = Survived), 
                   position = position_stack(vjust = 0.5)) +
        theme_minimal() +
        ggtitle("Survival Rate by Age Group") +
        scale_x_discrete(name = "Age Group") +
        scale_y_continuous(name = "Number of Passengers") +
        scale_fill_manual(values = c("indianred3", "lightpink1"), name = "Survival Status", labels = c("Not Survived", "Survived"))
    } 
    
    # Generate plot for Gender
    else if (input$age == FALSE & input$gender == TRUE & input$class == FALSE) {
      ggplot() +
        geom_bar(data = titanic, aes(x = Sex, fill = Survived)) +
        geom_text(data = gender,
                  aes(x = Sex, y = Count, label = Count), 
                  position = position_dodge( width = 1), 
                  vjust= -0.25, 
                  fontface = "bold") +
        geom_label(data = gender_ratio, 
                   aes(x = gender_ratio$Sex, y = gender_ratio$Count, label = paste(Percentage, "%"), group = Survived), 
                   position = position_stack(vjust = 0.5)) +
        theme_minimal() +
        ggtitle("Survival Rate by Gender") +
        scale_x_discrete(name= "Gender") +
        scale_y_continuous(name = "Numbers of Passenger") + 
        scale_fill_manual(values=c("indianred3","lightpink1"), name = "Survival Status", labels = c("Not Survived", "Survived"))
    }
    
    # Generate plot for Pclass
    else if (input$age == FALSE & input$gender == FALSE & input$class == TRUE) {
      ggplot() +
        geom_bar(data = titanic, aes(x = Pclass, fill = Survived)) +
        geom_text(data = pclass,
                  aes(x = Pclass, y = Count, label = Count), 
                  position = position_dodge( width = 1), 
                  vjust = -0.25, 
                  fontface = "bold") +
        geom_label(data = pclass_ratio, 
                   aes(x = pclass_ratio$Pclass, y = pclass_ratio$Count, label = paste(Percentage, "%"), group = Survived), 
                   position = position_stack(vjust = 0.5)) +
        theme_minimal() +
        ggtitle("Survival Rate by Passenger Class") +
        scale_x_discrete(name= "Passenger Class") +
        scale_y_continuous(name = "Numbers of Passenger") +
        scale_fill_manual(values=c("indianred3","lightpink1"), name = "Survival Status", labels = c("Not Survived", "Survived"))
    }
    
    # Combi of Age, Gender, Pclass
    else if (input$gender == TRUE & input$class == TRUE & input$age == TRUE){
      Alterstufe_df_1 %>%
        mutate(age_level = factor(age_level, levels = c("The Elderly", "Adult", "Children"))) %>%
        ggplot() +
        geom_bar(aes(x = age_level, fill = Survived)) +
        facet_grid(Sex ~ Pclass) +
        theme_bw() +
        ggtitle("Survival Rate by Age Group, Gender and Passenger Class") +
        scale_x_discrete(name= "Age Group", breaks = 10*c(0:8)) +
        scale_x_discrete(name = "Age Group by Passenger Class and Gender") +
        scale_y_continuous(name = "Number of Passengers") +
        scale_fill_manual(values=c("plum4","plum2"), name = "Survival Status", labels = c("Not Survived", "Survived"))
    } 
    
    # Combi of Gender, Pclass
    else if (input$gender == TRUE & input$class == TRUE & input$age == FALSE){
      titanic %>%
        ggplot() +
        geom_bar(aes(x = Sex, fill = Survived)) +
        facet_wrap(~ Pclass) +
        geom_text(data = pclass_gender_ratio, 
                  aes(x = Sex, y = Count, label = Count), 
                  position = position_dodge(width = 0.5), 
                  vjust= -0.7, 
                  fontface = "bold") +
        geom_label(data = pclass_gender_survived_ratio, 
                   aes(x = Sex, y = Count, label = paste(Percentage, "%"), group = Survived), 
                   position = position_stack(vjust = 0.5),
                   label.padding = unit(0.1, "lines"),
                   label.r = unit(0.1, "lines"),
                   label.size = 0.1) +
        theme_bw() +
        ggtitle("Survival Rate by Passenger Class and Gender") +
        scale_x_discrete(name= "Gender by Passenger Class") +
        scale_y_continuous(name = "Numbers of Passenger") +
        scale_fill_manual(values=c("plum4","plum2"), name = "Survival Status", labels = c("Not Survived", "Survived"))
    }
    
    # Combi of Age, Gender
    else if (input$gender == TRUE & input$class == FALSE & input$age == TRUE) {
      Alterstufe_df_4 %>%
        mutate(age_level = factor(age_level, levels = c("The Elderly", "Adult", "Children"))) %>%
        ggplot() +
        geom_bar(aes(x = age_level, fill = Survived)) +
        facet_wrap(~ Sex) +
        geom_text(data = sex_age_survived,
                  aes(x = age_level, y = Count, label = ifelse(Sex == "male", Count, "")),
                  position = position_dodge(width = 0.9),
                  vjust = -1,
                  fontface = "bold") +
        geom_text(data = sex_age_survived,
                  aes(x = age_level, y = Count, label = Count),
                  position = position_dodge(width = 0.9),
                  vjust = -1,
                  fontface = "bold") +
        geom_label(data = sex_age_survived_ratio,
                   aes(x = age_level, y = Count, label = paste0(Percentage, "%"), group = Survived),
                   position = position_stack(vjust = 0.5),
                   label.padding = unit(0.1, "lines"),
                   label.r = unit(0.1, "lines"),
                   label.size = 0.1) +
        theme_bw() +
        ggtitle("Survival Rate by Age Group and Gender") +
        scale_x_discrete(name = "Gender by Age Group") +
        scale_y_continuous(name = "Number of Passengers", limits = c(0, 500)) +
        scale_fill_manual(values = c("plum4", "plum2"), name = "Survival Status", labels = c("Not Survived", "Survived"))
    }
    
    # Combi of Age, Pclass
    else if (input$gender == FALSE & input$class == TRUE & input$age == TRUE){
      Alterstufe_df_1 %>%
        mutate(age_level = factor(age_level, levels = c("The Elderly", "Adult", "Children"))) %>%
        ggplot() +
        geom_bar(aes(x = age_level, fill = Survived)) +
        facet_wrap(~ Pclass) +
        geom_text(data = pclass_age_ratio, 
                  aes(x = age_level, y = Count, label = Count), 
                  position = position_dodge(width = 0.9), 
                  vjust= -0.9, 
                  fontface = "bold") +
        geom_label(data = pclass_age_survived_ratio, 
                   aes(x = age_level, y = Count, label = paste0(Percentage, "%"), group = Survived), 
                   position = position_stack(vjust = 0.5),
                   label.padding = unit(0.1, "lines"),
                   label.r = unit(0.1, "lines"),
                   label.size = 0.1) +
        theme_bw() +
        ggtitle("Survival Rate by Age Group and Pasenger Class") +
        scale_x_discrete(name= "Gender by Class ") +
        scale_y_continuous(name = "Numbers of Passenger", limits = c(0,360)) +
        scale_fill_manual(values=c("plum4","plum2"), name = "Survival Status", labels = c("Not Survived", "Survived"))
    }
  })
}

# Run the application
shinyApp(ui = ui, server = server)
