library(shiny)
library(ggplot2)
library(dplyr)

expressionData <- read.delim("expression_data.txt")
expressionData$median_expression <- log(expressionData$median_expression)

ui <- fluidPage(
  titlePanel("GTEx Gene Expression Viewer"),
  
  "Name: Marc Trujillo", br(),
  "Date: ", strong(Sys.Date()), br(),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput(
        "expressionInput",
        "Median expression (log)",
        min = -6,
        max = 12,
        value = c(1, 5)
      ),
      
      checkboxGroupInput(
        "tissueInput", "Tissue",
        choices = c("Adipose", "Brain", "Liver",
                    "Lung", "Lymphocytes", "Muscle",
                    "Stomach", "Testis"),
        selected = "Brain"
      ),
      
      radioButtons(
        "geneAnnotInput", "Gene annotation",
        choices = c("ENSEMBL", "HAVANA"),
        selected = "HAVANA"
      ),
      
      selectInput(
        "geneTypeInput", "Gene type",
        choices = c("antisense", "lincRNA", "miRNA", "misc_RNA",
                    "protein_coding", "pseudogene", "rRNA",
                    "snoRNA", "snRNA"),
        selected = "protein_coding"
      ),
      
      selectInput(
        "chromosomeInput", "Chromosome",
        choices = c(paste0("chr", 1:22), "chrX", "chrY"),
        selected = "chr1"
      )
    ),
    
    mainPanel(
      plotOutput("plot"),
      br(), 
      tableOutput("results"),
      br(),
      textOutput("nresults")
      
    )
  )
)

server <- function(input, output) {
  
  output$plot <- renderPlot({
    
    filtered <-
      expressionData %>%
      filter(
        median_expression >= input$expressionInput[1],
        median_expression <= input$expressionInput[2],
        tissue %in% input$tissueInput,
        gene_annotation %in% input$geneAnnotInput,
        gene_type %in% input$geneTypeInput
      )
    
    ggplot(filtered, aes(x = median_expression, fill = tissue)) +
      geom_histogram(bins = 30, alpha = 0.7) +
      facet_wrap(~ tissue, scales = "free_y") +
      theme_minimal() +
      labs(
        title = "Distribution of Gene Expression",
        x = "Median Expression (log)",
        y = "Count"
      )
    
  })
  
  
  output$results <- renderTable({
    
    filtered <-
      expressionData %>%
      filter(
        median_expression >= input$expressionInput[1],
        median_expression <= input$expressionInput[2],
        tissue %in% input$tissueInput,
        gene_annotation %in% input$geneAnnotInput,
        gene_type %in% input$geneTypeInput
      )
    
    filtered
    
  })
  
  
  output$nresults <- renderText({
    
    filtered <-
      expressionData %>%
      filter(
        median_expression >= input$expressionInput[1],
        median_expression <= input$expressionInput[2],
        tissue %in% input$tissueInput,
        gene_annotation %in% input$geneAnnotInput,
        gene_type %in% input$geneTypeInput
      )
    
    paste("Number of genes found:", nrow(filtered))
    
  })
  
}

shinyApp(ui = ui, server = server)