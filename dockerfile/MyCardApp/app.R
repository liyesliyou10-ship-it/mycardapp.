# Load packages
library(shiny)
library(shinyWidgets)
library(bslib)
library(colourpicker)
library(webshot2)
library(htmltools)

# UI
ui <- fluidPage(
  theme = bs_theme(
    bg = "#f0f0f0",
    fg = "#212121",
    primary = "#00acc1",
    secondary = "#8bc34a"
  ),
  
  titlePanel("My Card - Create Your Business Card"),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      style = "background-color:#e0e0e0; padding:15px; border-radius:10px;",
      
      colourInput("card_color", "Card Background Color", value = "#ffffff"),
      textInput("company_name", "Company / Business Name", placeholder = "Required"),
      textInput("instagram", "Instagram", placeholder = "Optional"),
      textInput("facebook", "Facebook", placeholder = "Optional"),
      textInput("telegram", "Telegram", placeholder = "Optional"),
      selectInput("country_code", "Country Code",
                  choices = c("Algeria (+213)" = "+213",
                              "USA (+1)" = "+1",
                              "France (+33)" = "+33")),
      textInput("phone_number", "Phone Number", placeholder = "Required"),
      textInput("email", "Email", placeholder = "Required"),
      textAreaInput("note", "Note", placeholder = "Optional"),
      fileInput("logo_note", "Upload Logo / Background Image (for internal use)"),
      helpText("The uploaded image will not appear in the card preview. We will blend it manually."),
      numericInput("quantity", "Quantity (50 DA each)", value = 1, min = 1),
      selectInput("material", "Material", choices = c("Plastic", "Metal (+50 DA per card)")),
      textAreaInput("address", "Address", placeholder = "Required"),
      downloadButton("download_card", "Download Card as Image")
    ),
    
    mainPanel(
      width = 8,
      style = "padding:20px;",
      
      tags$h3("Business Card Preview"),
      
      # Card container
      tags$div(
        id = "card_container",
        style = "width:450px; height:250px; border-radius:15px; position:relative; box-shadow:2px 2px 12px rgba(0,0,0,0.3); overflow:hidden;",
        
        # Card background
        uiOutput("card_bg"),
        
        # Card content inside absolute div
        uiOutput("card_contents")
      ),
      
      # Fee info
      tags$div(textOutput("shipping_fee"), style="margin-top:10px; font-weight:bold;"),
      tags$div(textOutput("delivery_time"), style="margin-top:5px; font-weight:bold;"),
      tags$div(textOutput("total_fee"), style="margin-top:5px; font-weight:bold;")
    )
  )
)

# Server
server <- function(input, output, session) {
  
  shipping_fee <- 500
  delivery_time <- "2-3 days"
  
  # Fee outputs
  output$shipping_fee <- renderText({ paste("Shipping Fee:", shipping_fee, "DA") })
  output$delivery_time <- renderText({ paste("Delivery Time:", delivery_time) })
  output$total_fee <- renderText({
    material_fee <- ifelse(input$material == "Metal (+50 DA per card)", 50, 0)
    total <- input$quantity * (50 + material_fee) + shipping_fee
    paste("Total Fee:", total, "DA")
  })
  
  # Card background
  output$card_bg <- renderUI({
    tags$div(style=paste0("background-color:", input$card_color, "; width:100%; height:100%; position:absolute; top:0; left:0;"))
  })
  
  # Card contents
  output$card_contents <- renderUI({
    tags$div(
      style = "position:absolute; top:15px; left:15px; width:420px; height:220px; z-index:1; color:#212121; text-shadow:1px 1px 2px #ffffff; display:flex; flex-direction:column; justify-content:flex-start;",
      
      tags$div(ifelse(nchar(input$company_name) > 0, input$company_name, "Company Name"), style="font-weight:bold; font-size:16px; margin-bottom:4px;"),
      if (!is.null(input$instagram) && nchar(input$instagram) > 0) tags$div(paste("Instagram:", input$instagram), style="margin-bottom:2px;"),
      if (!is.null(input$facebook) && nchar(input$facebook) > 0) tags$div(paste("Facebook:", input$facebook), style="margin-bottom:2px;"),
      if (!is.null(input$telegram) && nchar(input$telegram) > 0) tags$div(paste("Telegram:", input$telegram), style="margin-bottom:2px;"),
      tags$div(ifelse(nchar(input$phone_number) > 0, paste("Phone:", input$country_code, input$phone_number), "Phone:"), style="margin-bottom:2px;"),
      tags$div(ifelse(nchar(input$email) > 0, paste("Email:", input$email), "Email:"), style="margin-bottom:2px;"),
      if (!is.null(input$note) && nchar(input$note) > 0) tags$div(paste("Note:", input$note), style="margin-top:4px;")
    )
  })
  
  # Download card
  output$download_card <- downloadHandler(
    filename = function() { paste0("business_card_", Sys.Date(), ".png") },
    content = function(file) {
      tmp <- tempfile(fileext = ".html")
      save_html(
        tags$div(
          style = paste0("width:450px; height:250px; position:relative; border-radius:15px; background-color:", input$card_color, ";"),
          tags$div(
            style = "position:absolute; top:15px; left:15px; width:420px; height:220px; z-index:1; color:#212121; text-shadow:1px 1px 2px #ffffff; display:flex; flex-direction:column; justify-content:flex-start;",
            tags$div(ifelse(nchar(input$company_name) > 0, input$company_name, "Company Name"), style="font-weight:bold; font-size:16px; margin-bottom:4px;"),
            if (!is.null(input$instagram) && nchar(input$instagram) > 0) tags$div(paste("Instagram:", input$instagram), style="margin-bottom:2px;"),
            if (!is.null(input$facebook) && nchar(input$facebook) > 0) tags$div(paste("Facebook:", input$facebook), style="margin-bottom:2px;"),
            if (!is.null(input$telegram) && nchar(input$telegram) > 0) tags$div(paste("Telegram:", input$telegram), style="margin-bottom:2px;"),
            tags$div(ifelse(nchar(input$phone_number) > 0, paste("Phone:", input$country_code, input$phone_number), "Phone:"), style="margin-bottom:2px;"),
            tags$div(ifelse(nchar(input$email) > 0, paste("Email:", input$email), "Email:"), style="margin-bottom:2px;"),
            if (!is.null(input$note) && nchar(input$note) > 0) tags$div(paste("Note:", input$note), style="margin-top:4px;")
          )
        ),
        file = tmp
      )
      webshot2::webshot(tmp, file = file, vwidth = 500, vheight = 300)
    }
  )
  
}

shinyApp(ui = ui, server = server)





