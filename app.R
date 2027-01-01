library(shiny)
source("schedule.R", local=TRUE)
source("monthly.R",local=TRUE)

city_field <- function(id,label,value) {
  search <- paste0(id,"-search")
  choices <- paste0(id,"-options")
  div(class="field", tags$label(`for`=search,label),
      tags$input(id=search,type="text",value=value,class="form-control",
                 role="combobox",`aria-autocomplete`="list",`aria-expanded`="false",
                 `aria-controls`=choices, maxlength=150,autocomplete="off",placeholder="City, country"),
      tags$ul(id=choices,class="city-options",role="listbox",`aria-label`=label),
      span(id=paste0(id,"-feedback"),class="city-feedback",role="status"))
}
ui <- fluidPage(
  tags$head(tags$title("Adhaan · Prayer time alignment"),
    tags$link(rel="stylesheet",href="style.css"),
    tags$script(src="cities.js"),
    tags$script(src="location.js")
  ),
  tags$header(div(class="brand",span("☾"),"Adhaan"),
    tags$a(href="https://gacatag.blogspot.com/2024/04/adhan-package-retreiving-and-aligning.html",
           target="_blank",rel="noopener","How alignment works ↗")),
  tags$main(
    div(class="hero",div(class="eyebrow","DAILY PRAYER GUIDE"),
        h1("Prayer time alignment"),
        p("Keep one prayer at its local time and follow another city’s intervals for the rest.")),
    div(class="settings",
      div(class="locations",city_field("local","Your city",""),
          city_field("reference","Reference city","Mecca, Saudi Arabia")),
      div(class="location-tools",
          tags$button(id="locate",type="button","Use my location"),
          span(id="location-status",role="status")),
      div(class="choices",
        selectInput("anchor","Align by",events[1:8],"Dhuhr",selectize=FALSE),
        selectInput("method","Calculation method",methods,"7",selectize=FALSE),
        dateInput("date","Date",format="dd M yyyy",weekstart=1,autoclose=TRUE)),
      p(class="hint","Without a saved city, GeoJS estimates your city from your IP. Use my location sends rounded coordinates to AlAdhan for this visit.")),
    uiOutput("schedule"),
    tags$footer(
      div(class="credits",
        span("Created by ", tags$a(href="https://github.com/gacatag", "Ali Oghabian")),
        span("Alignment adapted from the ",
             tags$a(href="https://github.com/gacatag/adhan", "adhan R package")),
        span("Prayer times from ", tags$a(href="https://aladhan.com/", "AlAdhan"))),
      p("Programming assistance from OpenAI Codex."),
      p("City searches go to ",tags$a(href="https://open-meteo.com/","Open-Meteo"),
        " using data from ",tags$a(href="https://www.geonames.org/","GeoNames"),
        ". AlAdhan receives the selected coordinates or a manually entered city. All times use a 24-hour clock."))
  )
)

server <- function(input, output, session) {
  observeEvent(input$ready, updateDateInput(session,"date",value=as.Date(input$ready)),once=TRUE)
  places <- reactive({
    req(input$local,input$reference)
    list(input$local,input$reference)
  })
  cities <- reactive(vapply(places(), function(x) x$query, character(1)))
  place_labels <- reactive(vapply(places(), function(x) x$label, character(1)))
  lookup <- function(index) {
    reactive({
      city <- cities()[index]
      tryCatch(fetch_day(city,input$date,input$method),
        error=function(e) {
          NULL
        })
    }) |> bindCache(cities()[index],input$date,input$method,cache="session")
  }
  home <- lookup(1)
  away <- lookup(2)
  output$month <- downloadHandler(
    filename=function() paste0("Adhaan-",format(input$date,"%Y-%m"),"-",input$anchor,".png"),
    contentType="image/png",
    content=function(file) {
      locations <- cities()
      withProgress(message="Preparing monthly timetable…",value=0.15,{
        tryCatch({
          times <- monthly_times(locations,input$date,input$method,input$anchor)
          incProgress(.65)
          draw_month(file,times,place_labels(),input$date,input$method,input$anchor)
        },error=function(e) {
          showNotification("Couldn’t create the monthly image. Check both cities and try again.",type="error")
          stop(e)
        })
      })
    }
  )
  output$schedule <- renderUI({
    req(input$ready,input$date,input$anchor,input$method)
    names <- place_labels()
    validate(need(length(names)==2 && all(nzchar(names)),"Enter both cities."))
    a <- home()
    b <- away()
    validate(need(!is.null(a) && !is.null(b),
      paste("Couldn’t load times for",if(is.null(a)) names[1] else names[2],
            "— check the city and country or reload to retry.")))
    mapped <- align_times(a$minutes,b$minutes,input$anchor)
    labels <- c(Firstthird="First third",Lastthird="Last third")
    heading <- function(label,zone) tags$th(label,tags$small(zone))
    row <- function(event) {
      selected <- event==input$anchor
      diff <- mapped[event]-a$minutes[event]
      tags$tr(class=if(selected) "selected",
        tags$th(scope="row",if(event %in% names(labels)) labels[[event]] else event,
          if(selected) span(class="badge-anchor","Anchor")),
        tags$td(clock_text(a$minutes[event])),tags$td(clock_text(b$minutes[event])),
        tags$td(class="aligned",clock_text(mapped[event])),
        tags$td(span(class=if(diff<0) "early" else if(diff>0) "late" else "zero",delta_text(diff))))
    }
    div(class="results",
        div(class="summary",h2("Daily schedule"),strong(format(input$date,"%A, %d %B %Y"))),
        downloadButton("month",paste("Download",format(input$date,"%B %Y"),"timetable · PNG"),class="monthly"),
        p(input$anchor," stays at ",strong(clock_text(mapped[input$anchor]))," in ",paste0(names[1], "."),
          "Changes show how much earlier (−) or later (+) each aligned time is than the local time."),
        div(class="scroll",tags$table(
          tags$thead(tags$tr(tags$th("Prayer"),heading(names[1],a$zone),heading(names[2],b$zone),
                         heading("Aligned","Your clock"),tags$th("Change"))),
          tags$tbody(lapply(events[1:8],row),
                     tags$tr(class="night",tags$th(colspan=5,"Night markers")),
                     lapply(events[9:11],row)))),
        p(class="hint","Day offsets such as (+1d) are relative to the selected date. Each city column uses its own local clock."))
  })
}
shinyApp(ui,server)
