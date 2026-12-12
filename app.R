# By Steve Haroz. This code is shared with an MIT license.
#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# https://shiny.rstudio.com/images/shiny-cheatsheet.pdf

library(shiny)
library(shinyjs) # show/hide
library(dplyr)
library(stringr)
library(metathis)
library(statcheck)

CLOSE_RANGE = 0.01 # proportion proximity of computed vs reported p-values to still be considered "close"

# Define UI for application that draws a histogram
ui <- fixedPage(
    tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
        tags$link(rel="icon", type="image/png", href="favicon.png")
    ),
    
    # Application metadata
    meta() %>%
      meta_social(
        title = "StatCheck simple edition",
        description = "Check for errors in statistical tests",
        image = "https://statcheck.steveharoz.com/logo.png",
        twitter_creator = "@sharoz",
        twitter_card_type = "summary"
      ),
    
    # enable shinyjs
    useShinyjs(),
    
    # Application title
    fixedRow( column(width = 12,
      titlePanel(
        img(src='logo_wide_transparent.png', width='100%', alt='StatCheck simple edition'),
        windowTitle = 'StatCheck simple edition'
      )
    )),
    
    # Sidebar with a slider input for number of bins 
    fixedRow(
        column(width = 6, div(
            
            # the input
            textAreaInput("statcheckInput", "Enter text that reports statistical tests:", "Here is some text with statistical tests t(123)=.45, p=0.65. Sometimes, the reported statistics are so internally inconsistent, that they can lead to a decision error F(12,34)=0.56, p=0.048. Sometimes, we can speculate what's off about them T(100)=1.9, P=0.03. Hopefully, everything is correct X2(1, N=56) = 7.8, p < .01. Here's a correlation r(20) = 0.50, p=0.017. \n\nSome non-standard reporting F2,20=2; p = 0.16 and some abnormal spaces F(2,20)\u202F=\u202F2; p\u00A0=\u00A00.26 and T[25] = 1.8;p=0.08 and T25 = 35;p=0 and X\u00B2(1, N=56) = 7.8, p=0.005", width = "100%", row = "10"),
            
            # URL input
            # textInput("URL_input", "Or enter the URL of an article:", ""),
            
            # formatting fixes
            div(
              checkboxInput("statCheckFix", NULL, TRUE, width = '20px'), 
              strong("Recognize non-standard reporting"),
              title = "(Recommended) Extend statcheck to be much more forgiving of deviations from APA style.",
              id="formatting_input", class = "option"
            ),
            checkboxInput("stripPastedLineNumbers", "Remove pasted line numbers", FALSE),
            # check for small errors
            div(
              checkboxInput("checkSmallErrors", NULL, TRUE, width = '20px'), 
              strong("Differentiate small errors"),
              title = "Point out \"small errors\" that: \n(1) don't cross the 0.05 boundary, \n(2) cannot be explained by a rounding error, \n(3) are less than 5% of the p-value or less than 0.0001.",
              id="check_small_errors", class = "option"   
            ),
            # try one-tailed too
            div(
              checkboxInput("checkOneTailed", NULL, TRUE, width = '20px'), 
              strong("Detect possible one-tailed tests"),
              title = "If the reported p-value doesn't match, try to match it to a one-tailed test.",
              id="check_onetailed", class = "option"
            )
        )),

        # Show the statcheck result table
        column(width = 6, div(
           tableOutput("statcheckOutput"),
           downloadButton("downloadData", "Download as CSV", style="display:none; float:right"),
           id = "results"
        ))
    ),
    
    # Credit
    fixedRow( column(width = 12, wellPanel(id = "credit_box",
              p(
                "StatCheck simple edition by",
                a('Steve Haroz ', href="http://steveharoz.com")
              ),
              p(
                a('StatCheck', href="http://statcheck.io"),
                "by",
                a('Sacha Epskamp', href="http://sachaepskamp.com/"),
                "and",
                a('Michèle B. Nuijten', href="https://mbnuijten.com")
              ),
              p(
                span("Updates: "),
                a(icon("twitter"), span(" @sharoz"), href="https://twitter.com/sharoz")
              ),
              p(
                span("Source code: "),
                a(icon("github"), span("Github"), href="https://github.com/steveharoz/statcheck-simple-edition")
              ),
              br(), 
              p(
                "To cite this page: ", br(), 
                span("1. Haroz, Steve. (2021). StatCheck simple edition [web application]. Retrieved from http://statcheck.steveharoz.com", class="citation"), br(),
                span("2. Epskamp, S., & Nuijten, M. B. (2018). statcheck: Extract statistics from articles and recompute p-values (1.3.0) [R package].", class="citation"), br()
              )
    )))
    
    
    
#     ,div(HTML(
#     '<!-- StatCounter -->
# 	  <script type="text/javascript">
# 		sc_project=1771316;
# 		sc_invisible=1;
# 		sc_partition=16;
# 		sc_security="caf1424b";
# 	  </script>
#     <script type="text/javascript" src="https://www.statcounter.com/counter/counter_xhtml.js"></script><noscript><div class="statcounter"><a href="https://www.statcounter.com/" target="_blank"><img class="statcounter" src="https://c17.statcounter.com/1771316/0/caf1424b/1/" alt="hit counter code" /></a></div></noscript>'
#     ))
)


# authors and copy editors seem to think that reporting statistics is the right time to get creative with typography
# this function makes text more statcheck-friendly
preprocess_text = function(text) {
  # the edge of paragraph can cause issues
  text = paste("", text, "")
  
  # weird spaces
  text = text %>% 
    str_replace_all(fixed(" "), " ") %>%  # half spaces
    str_replace_all("\\s", " ")
  
  # non-standard separators
  text = text %>% 
    str_replace_all(fixed(";"), fixed(",")) %>% 
    str_replace_all(fixed("["), fixed("(")) %>% 
    str_replace_all(fixed("]"), fixed(")"))
  
  # squared symbol
  text = text %>% str_replace_all(fixed("\u00B2"), fixed("2"))
  
  # statcheck has trouble with statistics or p values that are exactly 0 or 1
  text = text %>% 
    str_replace_all("=\\s?0(?!(\\d|(\\.\\d)))", fixed("= 0.0")) %>% # seen this one
    str_replace_all("<\\s?0(?!(\\d|(\\.\\d)))", fixed("< 0.0")) %>% # seen this one
    str_replace_all(">\\s?0(?!(\\d|(\\.\\d)))", fixed("> 0.0")) %>% 
    str_replace_all("=\\s?1(?!(\\d|(\\.\\d)))", fixed("= 1.0")) %>% # seen this one 
    str_replace_all("<\\s?1(?!(\\d|(\\.\\d)))", fixed("< 1.0")) %>% # seen this one
    str_replace_all(">\\s?1(?!(\\d|(\\.\\d)))", fixed("> 1.0")) 
  
  # recognize t and f tests without parentheses
  # this issue is common when subscripts are used for the degrees of freedom
  REGEX_NUMBER = "[0-9]*\\.?[0-9]+" # positive number with optional decimal
  REGEX_T = paste0("[^A-Za-z](t|T)", REGEX_NUMBER, "\\s*=")
  REGEX_F = paste0("[^A-Za-z](f|F)", REGEX_NUMBER, ",", REGEX_NUMBER, "\\s*=")
  
  # add parentheses to smooshed t-tests
  text = text %>% 
    str_replace_all(REGEX_T, function(s) {
      degrees_of_freedom = str_extract(s, REGEX_NUMBER)
      paste0(" t(", degrees_of_freedom, ")=")
    })
  
  # add parentheses to smooshed f-tests
  text = text %>% 
    str_replace_all(REGEX_F, function(s) {
      degrees_of_freedom = str_extract_all(s, REGEX_NUMBER)[[1]]
      paste0(" f(", degrees_of_freedom[[1]], ",", degrees_of_freedom[[2]], ")=")
    })
  
  return(text)
}

remove_pasted_line_numbers = function(text) {
  lines = str_split(text, "\\r\\n|\\r|\\n")[[1]]
  nonempty = str_detect(lines, "\\S")
  parts = str_match(lines[nonempty], "^[ \t]*([0-9]+)[ \t]+([^\\s,;].*)$")
  numbers = as.numeric(parts[, 2])

  # Require a single consecutive sequence across the nonempty lines.
  if (length(numbers) < 2L || any(!is.finite(numbers)) || any(diff(numbers) != 1)) {
    return(text)
  }

  lines[nonempty] = parts[, 3]
  paste(lines, collapse = "\n")
}

# Define server logic required to draw the table
server <- function(input, output) {
    output$statcheckOutput <- renderTable({ 
        # get text from textbox
        statcheck_input = input$statcheckInput %>% str_to_lower()
        # get options
        statcheck_fix = input$statCheckFix
        checkSmallErrors = input$checkSmallErrors
        checkOneTailed = input$checkOneTailed

        if (isTRUE(input$stripPastedLineNumbers)) {
          statcheck_input = remove_pasted_line_numbers(statcheck_input)
        }
        
        # fix formatting issues if possible
        if (statcheck_fix) {
          statcheck_input = preprocess_text(statcheck_input)
        }
        
        # get raw statcheck results
        resultTable = statcheck(statcheck_input)
        if (is.null(resultTable)) {
            shinyjs::hide("downloadData")
            return(NULL)
        }
        
        # clean up the columns
        resultTable = resultTable %>% 
            rename(Reported_P = Reported.P.Value, Computed_P = Computed)
        
        # is p close?
        resultTable = resultTable %>% 
          mutate(P_is_close = (abs(Reported_P - Computed_P)/(Reported_P/2 + Computed_P/2) < CLOSE_RANGE)) %>% 
          mutate(P_is_close = P_is_close | abs(Reported_P-Computed_P) < 0.0001) %>% 
          mutate(P_is_close = P_is_close & checkSmallErrors)
        
        # digits
        resultTable = resultTable %>% 
            mutate(df1 = ifelse(is.na(df1), "-", df1)) %>% 
            mutate(df2 = ifelse(is.na(df2), "-", df2)) %>% 
            rowwise() %>% 
            mutate(df1 = format(df1, digits=3, drop0trailing=TRUE)) %>% 
            mutate(df2 = format(df2, digits=3, drop0trailing=TRUE)) %>% 
            mutate(Reported_P = format(Reported_P, digits=2, nsmall=3, drop0trailing=TRUE)) %>% 
            mutate(Computed_P = format(Computed_P, digits=2, nsmall=3, drop0trailing=TRUE)) %>% 
            ungroup()
        
        # downloadable version of table without formatting
        downloadTable = resultTable
        
        # statistics symbols
        resultTable = resultTable %>% 
          mutate(Statistic = ifelse(Statistic == "Chi2", "&chi;<sup>2<sup>", Statistic))
        
        # comparison type
        resultTable = resultTable %>% 
            mutate(Test.Comparison = ifelse(Test.Comparison == "=", "", Test.Comparison)) %>% 
            mutate(Value = paste0(Test.Comparison, "&nbsp;", Value)) %>% 
            mutate(Reported.Comparison = ifelse(Reported.Comparison == "=", "", Reported.Comparison)) %>% 
            mutate(Reported_P = paste0(Reported.Comparison, "&nbsp;", Reported_P))
        
        # make it fancy
        resultTable = resultTable  %>% 
            mutate(Reported_P = case_when(
              DecisionError & !(checkOneTailed & OneTail) ~ paste("<span class='decision_error'>", Reported_P, "</span>"),
              Error & !(checkOneTailed & OneTail) & !P_is_close ~ paste("<span class='error'>", Reported_P, "</span>"),
              TRUE ~ Reported_P
            )) %>% 
            mutate(Computed_P = case_when(
              DecisionError & !(checkOneTailed & OneTail) ~ paste("<span class='decision_error'>", Computed_P, "</span>"),
              Error & !(checkOneTailed & OneTail) & !P_is_close ~ paste("<span class='error'>", Computed_P, "</span>"),
              TRUE ~ Computed_P
            )) %>% 
            mutate(Correct = case_when(
              OneTail & checkOneTailed ~ "<span title='This discrepancy might be explained by a one-way test instead of the assumed two-way test.'>One-tailed?</span>",
              DecisionError ~ "<span class='decision_error' title='This error crosses the common 0.05 threshold, which may cause an dichotomous interpretation error'>INCORRECT</span>",
              Error & P_is_close ~ "<span title='This error is very small and may be due to mistaken rounding.'>Small error</span>",
              Error ~ "<span class='error'>INCORRECT</span>",
              TRUE ~ "&#10003;"
            )) %>% 
            rename(" " = Statistic)
        
        # Downloadable csv of the table
        downloadTable = downloadTable %>% 
          mutate(Correct = ifelse(checkOneTailed & OneTail, "One-tailed?", ifelse(Error, "Incorrect", "yes"))) %>% 
          mutate(df1 = ifelse(df1=="-", "", df1)) %>% 
          mutate(df2 = ifelse(df2=="-", "", df2)) %>% 
          select(Statistic, df1, df2, Value, Reported_P, Computed_P, Correct)
        # save as CSV
        output$downloadData <- downloadHandler(
          "statchecksimple.csv",
          content = function(file) {
            write.csv(downloadTable, file, row.names = FALSE)
          }
        )
        # make the button visible
        shinyjs::show("downloadData")
        
        # drop unnecessary columns and return
        resultTable %>% select(-Source, -APAfactor, -Raw, -DecisionError, -Test.Comparison, -Reported.Comparison, -Error, -OneTail, -OneTailedInTxt, -P_is_close)
        
    }, 
    striped = TRUE,
    align = "r",
    width = "100%",
    sanitize.text.function = function(x) {x})
    # # from https://stackoverflow.com/a/51516534/529799
    # sanitize.text.function = function(x) sapply(x, function(x){
    #     xs <- strsplit(as.character(x), "")[[1]]
    #     paste0(sprintf("&#%d;", sapply(xs, utf8ToInt)), collapse="")
    # }))
}

# Run the application 
shinyApp(ui = ui, server = server)
