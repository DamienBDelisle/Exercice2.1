require(shiny)
require(bslib)
require(palmerpenguins)
require(tidyverse)
require(DT)
require(leaflet)
require(dygraphs)
install.packages("rsconnect")


#leaflet pour incorporer des données spatiales


data(penguins)
head(penguins)
tail(penguins)
str(penguins)
penguins$species



# Section UI ---------

ui <- page_sidebar(
  title = tags$h2("Données de manchots"),
  theme = bs_theme(preset = "yeti"),
  ## Sidebar
  sidebar = sidebar("Choisir l'espèce et l'année", 
                    
                    ## Liste des espèces
                    selectInput(
                      "espece",
                      tags$strong("Espèce"),
                      choices = c("Adelie", "Chinstrap", "Gentoo"),
                      selected = "Adelie"
                    ),
                    
                    ## Liste des années
                    checkboxGroupInput(
                      "annee",
                      tags$strong("Année"),
                      choices = list(2007, 2008, 2009),
                      selected = 2007)
  ),
  
  
  ## Carte principale 
  card(card_header(tags$strong("Tableau de bord")),
       "Présentation de données de manchots en Antarctique",
       
       layout_columns(
         
         # Les deux cartes de gauche
         
         # Avec tags$span
         card(
           
           plotOutput("plot1")
           
         ), 
         
         # Sans tags$span
        #card("Année(s) choisie(s): ", textOutput("annee_select"))),
      
         card(
           plotOutput("plot2")),
       ),
       # La carte de droite
       card(DT::DTOutput("tableau"))
       
      # card(
         
       #  dygraph(nhtemp, main = "New Haven Temperatures") %>% 
        #      dyRangeSelector(dateWindow = c("1920-01-01", "1960-01-01"))
       
  )
)


# Section serveur ---------
server <- function(input, output) {
  
  output$plot1 <- renderPlot(penguins  %>%
                               filter(!is.na(flipper_length_mm),!is.na(body_mass_g), species %in% input$espece) %>%
                               ggplot( aes(x = body_mass_g, y = flipper_length_mm)) +
                               geom_point(color = "#74ADD1", alpha = 0.7) + 
                               geom_smooth(method = "lm", se = FALSE, color = "#2B83BA", linewidth = 1) +
                               labs(title = "Longueur de l'aile selon la masse corporelle",
                                    x = "Masse corporelle (g)",
                                    y = "Longueur de l'aile (mm)" ) +
                               theme_minimal())
  
  
 output$plot2 <- renderPlot( penguins %>%
    mutate(sex = recode(sex, "female" = "femelle", "male"   = "mâle")) %>%
    filter(!is.na(body_mass_g), !is.na(sex),species %in% input$espece, year %in% input$annee) %>%
    ggplot(aes(x = sex, y = body_mass_g, color = sex)) +
    stat_summary(fun = mean, geom = "point", size = 3) +
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
    facet_wrap(~ year) +
    scale_color_manual(values = c("femelle" = "#74ADD1", "mâle"   = "#2B83BA")) +
    labs(title = "Masse corporelle selon le sexe",
         x = NULL,
         y = "Masse corporelle (g)",
         color = "Sexe") +
    theme_minimal() +
    theme(axis.text.x = element_blank()))
  
 output$tableau = DT::renderDT({
   
   penguins %>% filter(year %in% input$annee, species %in% input$espece)
   
 }) 
  
#  output$annee_select = renderText({
    
 #   validate(
##      need(length(input$annee) > 0,
 #          "Veuillez sélectionner au moins une année"))
    
#    input$annee
#  })
  
}

# Rouler l'application ---------
shinyApp(ui = ui, server = server,
         options=list(display.mode="showcase"))
