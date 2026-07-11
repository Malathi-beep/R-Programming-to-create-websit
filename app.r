library(shiny)

ui <- fluidPage(
  titlePanel("Student Performance Analysis Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("name","Student Name"),
      textInput("dept","Department"),
      numericInput("attendance","Attendance (%)",80,0,100),
      
      numericInput("s1","Python",0,0,100),
      numericInput("s2","Java",0,0,100),
      numericInput("s3","DBMS",0,0,100),
      numericInput("s4","Operating System",0,0,100),
      numericInput("s5","Computer Networks",0,0,100),
      numericInput("s6","Software Engineering",0,0,100)
    ),
    
    mainPanel(
      h3("Student Report"),
      verbatimTextOutput("report"),
      h3("Automatic Task Generator"),
      verbatimTextOutput("task"),
      plotOutput("chart")
    )
  )
)

server <- function(input, output){
  
  output$report <- renderPrint({
    
    marks <- c(input$s1,input$s2,input$s3,input$s4,input$s5,input$s6)
    subjects <- c("Python","Java","DBMS","OS","CN","SE")
    
    total <- sum(marks)
    avg <- total/6
    
    if(avg>=90){
      grade <- "O"
    } else if(avg>=80){
      grade <- "A+"
    } else if(avg>=70){
      grade <- "A"
    } else if(avg>=60){
      grade <- "B"
    } else if(avg>=50){
      grade <- "C"
    } else{
      grade <- "F"
    }
    
    result <- if(any(marks<40)) "FAIL" else "PASS"
    
    cat("Name :",input$name,"\n")
    cat("Department :",input$dept,"\n")
    cat("Attendance :",input$attendance,"%\n")
    cat("Total :",total,"\n")
    cat("Average :",round(avg,2),"\n")
    cat("Grade :",grade,"\n")
    cat("Result :",result,"\n")
    cat("Highest Subject :",subjects[which.max(marks)],"\n")
    cat("Lowest Subject :",subjects[which.min(marks)],"\n")
  })
  
  output$task <- renderPrint({
    
    if(input$s1<40) cat("• Python: Complete 10 programs\n")
    if(input$s2<40) cat("• Java: Practice OOP concepts\n")
    if(input$s3<40) cat("• DBMS: Practice SQL queries\n")
    if(input$s4<40) cat("• Operating System: Revise scheduling\n")
    if(input$s5<40) cat("• Computer Networks: Study OSI model\n")
    if(input$s6<40) cat("• Software Engineering: Prepare SDLC notes\n")
    
    if(all(c(input$s1,input$s2,input$s3,input$s4,input$s5,input$s6)>=40))
      cat("Congratulations! No tasks assigned.")
  })
  
  output$chart <- renderPlot({
    barplot(
      c(input$s1,input$s2,input$s3,input$s4,input$s5,input$s6),
      names.arg=c("Python","Java","DBMS","OS","CN","SE"),
      col="skyblue",
      ylim=c(0,100),
      main="Subject Marks"
    )
  })
  
}

shinyApp(ui, server)