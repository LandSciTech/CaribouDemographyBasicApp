# Run to install dependencies
# devtools::install_deps()

#' Run the Boreal Caribou Demographic Projection Explorer
#'
#' @param private If private then you will need to follow instructions in console to authenticate google drive.
#' @param lang Language to launch the app in. Options are "en" or "fr".
#' @param allow_update_data Should the update data button be available?
#' @param data_dir Directory where data can be stored on the users computer.
#'
#' @return launches the app in your default browser
#' @export
#'
run_caribou_demog_app <- function(private = FALSE, lang = "en", allow_update_data = TRUE,
                                  data_dir = tools::R_user_dir("CaribouDemographyBasicApp", "data")){
# default data is stored in the package but if the user updates the data it is
# stored in data_dir.
  inst_dir <- system.file(package = "CaribouDemographyBasicApp")
  if(allow_update_data){
    if(!dir.exists(data_dir)) dir.create(data_dir, recursive = TRUE)
    if(!dir.exists(file.path(data_dir, "www"))) dir.create(file.path(data_dir, "www"))
    if(!dir.exists(file.path(data_dir, "extdata"))) dir.create(file.path(data_dir, "extdata"))

    if(!dir.exists(data_dir)){
      warning(data_dir, "does not exist and was not sucessfully created.")
    }

  }

  # use data_dir version if it works and copy it into www so app can find images
  if(file.exists(file.path(data_dir, "extdata/temp_pop_file_local.csv")) && allow_update_data){
    pop_file_temp <- read.csv(file.path(data_dir, "extdata/temp_pop_file_local.csv"))
    file.copy(from = file.path(data_dir, "www"), to = inst_dir,
              recursive = TRUE)
  } else {
    pop_file_temp <- read.csv(file.path(inst_dir, "extdata/temp_pop_file_local.csv"))
  }



  #Authenticate Google Sheets
  if(!private){
    # # note it must be saved as a google sheet. Saving as excel in Google does not work
    def_survey_url <- "https://docs.google.com/spreadsheets/d/1i53nQrJXgrq3B6jO0ATHhSIbibtLq5TmmFL-PxGQNm8/edit?usp=sharing"

  } else {
    # Quebec survey url
    def_survey_url <- "https://docs.google.com/spreadsheets/d/1FJZ06dc1-oKUEsNrrjSfqlEn3MGsXODQhJ3gmbqmp-s/edit?usp=sharing"

  }


  # File with translations
  i18n <- Translator$new(translation_csvs_path = file.path(inst_dir, "extdata/translations"))
  i18n$set_translation_language(lang) # default translation to display

  # add JavaScript to add an id to the <section> tag
  # so we can overlay waiter on top of it
  # Also creates an input with the window width for use in plot sizing
  add_id_to_section <- "
$( document ).ready(function() {
  var section = document.getElementsByClassName('content');
  section[0].setAttribute('id', 'waiter-content');
});
var dimension = [0, 0];
$(document).on('shiny:connected', function(e) {
    dimension[0] = window.innerWidth;
    dimension[1] = window.innerHeight;
    Shiny.onInputChange('dimension', dimension);
});
$(window).resize(function(e) {
    dimension[0] = window.innerWidth;
    dimension[1] = window.innerHeight;
    Shiny.onInputChange('dimension', dimension);
});
"

  mod_defaults <- caribouPopGrowth %>% formals() %>% eval()
  # UI #-------------------------------------------------------------------------
  {
    ui <-  page_sidebar(
      window_title = "app",
      padding = 1,
      div(class = "container-fluid", style ="background-color: #E8BA59",
          span(i18n$t("Boreal Caribou Demographic Projection Explorer"),
             style = "color: white; font-size: 30px; font-weight: bold")
      ),
      theme = bs_theme(bootswatch = "bootstrap", success = "#E8BA59") %>%
        bs_add_rules(
          list(
            "body { --bslib-page-sidebar-title-bg: #E8BA59; }"
          )
        ),

      # Sidebar --------------------------------------------------------------------
      sidebar = sidebar(
        shiny.i18n::usei18n(i18n),
        shinyjs::useShinyjs(),
        width = 400,
        open = "always",
        uiOutput("lang_select_ui"),
        h4(i18n$t("Define simulation inputs")),
        uiOutput("param_source_ui"),
        numericInput("numSteps",
                     label = i18n$t("Number of years"),
                     value = 20
        ) %>% tagAppendAttributes(style = 'font-size:20px'),
        # Alternative Scenarios #-------------------------------------------------

        h4(i18n$t("Run model"), id = "run-section"),
        actionButton("run_model", i18n$t("Run model"), icon("paper-plane"),
                     class = "btn-success"),
        actionButton("add_alt", i18n$t("Add alternative scenario"),
                     icon("plus", lib = "glyphicon"),
                     class = "btn-success"),
        if(allow_update_data){
          actionButton("update_data", i18n$t("Update data"),
                       icon("cloud-download", lib = "glyphicon"),
                       class = "btn-success")
        } else {
          NULL
        },
        downloadButton("download_data", label = i18n$t("Download data")),

        uiOutput("adv_params_ui"),
        tags$footer(em(paste0("R package version: ",
                           packageVersion("CaribouDemographyBasicApp"))),
                    align = "center",
                    style = "
                 bottom:11.5px;
                 width:100%;
                 height:25px;
                 color: black;
                 padding: 0px;
                 z-index: 100;
                ")



        # This .rmd file is missing
        # radioButtons('format', 'Document format', c('HTML', 'PDF', 'Word'),
        #              selected="HTML",  inline = TRUE),
        # downloadButton("downloadOutput", label = "Download output"),
      ),
      # Body #---------------------------------------------------------------------
      # import our custom JavaScript
      tags$head(
        tags$script(add_id_to_section)
      ),
      navset_bar(
        id = "body",
        fillable = FALSE,
        nav_panel(
          i18n$t("Welcome"),
          value = "welcome_tab",
          uiOutput("welcome")
        ),
        nav_panel(
          i18n$t("Survey data"),
          value = "input_data_tab",
          uiOutput("input_data")
        ),
        nav_panel(
          i18n$t("Projections"),
          value = "results_tab",
          uiOutput("results")
        ),
        nav_panel(
          i18n$t("Documentation"),
          value = "documentation",
          uiOutput("documentation")
        )
      )
    )
  }

  # Server #----------------------------------------------------------------------
  server <- function(input, output, session) {
    theme_set(
      theme_classic()+
        theme(text = element_text(size = 20),
              plot.caption = element_text(hjust = 0))
    )

    output$lang_select_ui <- renderUI({
      input$selected_language
      # languages tbl
      lang_choice <- data.frame(
        language = c("English", "Fran\u00E7ais",
                     "Plain English", "Fran\u00E7ais simple"),
        code = c("en", "fr", "en2", "fr2")
      )
      lang_choice <- lang_choice$code %>% set_names(lang_choice$language)

      if(isTruthy(input$selected_language)){
        selectInput('selected_language',
                    i18n$t("Change language"),
                    choices = lang_choice,
                    selected = input$selected_language) %>%
          tagAppendAttributes(style = 'font-size:20px')
      }else {
        selectInput('selected_language',
                    i18n$t("Change language"),
                    choices = lang_choice,
                    selected = lang) %>%
          tagAppendAttributes(style = 'font-size:20px')
      }

    })


    observeEvent(input$selected_language, {
      # This print is just for demonstration
      print(paste("Language change!", input$selected_language))
      # Here is where we update language in session
      shiny.i18n::update_lang(input$selected_language)
    })

    # make model run on tab Projections
    observeEvent(input$body, {
      if(input$body == "results_tab"){
        req(pop_file())
        req(all_pops())
        req(input$S_bar)
        req(input$pop_name)
        pop_file(all_pops() %>% filter(PopulationName == input$pop_name))
        shinyjs::click("run_model")
        # nav_select(id = "body", selected = "welcome_tab")
        # o$destroy() # destroy observer as it has no use after initial button click
      }
    })

    output$param_source_ui <- renderUI({
      input$selected_language

      pops_use <- all_pops() %>% filter(nSurvYears > 1, nRecruitYears > 1) %>%
        pull(PopulationName)

      tagList(
        div(
          id = "from_file",
          selectInput("pop_name", label = i18n$t("Population name"),
                      choices = pops_use
          ) %>% tagAppendAttributes(style = 'font-size:20px')
        )
      )
    })
    output$adv_params_ui <- renderUI({
      input$selected_language
      # rendering dynamically so translation works
      accordion(
        open = FALSE,
        accordion_panel(
          i18n$t("Other model parameters"),
          value = "adv_mod_params",
          markdown(paste0(i18n$t("Advanced users can adjust these parameters to explore sensitivity to various demographic model assumptions."), " ",
                          i18n$t("Detailed descriptions will be provided in the app documentation (not yet written).")," ",
                          i18n$t("In the meantime, see the"), " ",
                          "[caribouMetrics](https://landscitech.github.io/caribouMetrics/articles/caribouDemography.html)",
                          " ",
                          i18n$t("package documentation to learn about some of the parameters."))),
          numericInput("numPops",
                       label = i18n$t("Number of example trajectories shown"),
                       value = 35
          ),
          numericInput("numPopsFit",
                       label = i18n$t("Number of example trajectories"),
                       value = 500
          ),
          uiOutput("cur_pop_ui")
        )
      )
    })

    # make reactive so it can be updated
    all_pops_in <- reactiveVal(pop_file_temp)
    pop_file <- reactiveVal()

    # convert loaded data to format used in app
    all_pops <- eventReactive(all_pops_in(), {
      dat_sum_cols <- c("nSurvYears", "nRecruitYears", "Anthro", "Fire_excl_anthro")
      all_pops_in() %>%
        filter(MetricTypeID %in% dat_sum_cols) %>%
        pivot_wider(id_cols = PopulationName, values_from = c(mean),
                    names_from = MetricTypeID) %>%
        select(PopulationName, any_of(dat_sum_cols)) %>%
        left_join(
          all_pops_in() %>%
            filter(MetricTypeID %in% c("FemalePopulation")) %>%
            pivot_wider(values_from = c(upper, lower), names_from = MetricTypeID) %>%
            mutate(N0 = paste0(lower_FemalePopulation, " - ", upper_FemalePopulation),
                   PopulationName = PopulationName,
                   Year = Year, .keep = "used"),
          by = "PopulationName"
        ) %>%
        left_join(
          all_pops_in() %>%  filter(stringr::str_detect(MetricTypeID, "bar")) %>%
            pivot_wider(id_cols = PopulationName,
                        values_from = c(mean, sd, lower, upper),
                        names_from = MetricTypeID,
                        names_glue = "{MetricTypeID}_{.value}") %>%
            rename_with(\(x) {stringr::str_replace(x, "bar", "_bar") %>%
                stringr::str_replace("_bar_sd", "_sd") %>%
                stringr::str_remove("_mean")}),
          by = "PopulationName"
        ) %>%
        left_join(
          all_pops_in() %>%  filter(stringr::str_detect(MetricTypeID, "_iv|_cv"))%>%
            pivot_wider(id_cols = PopulationName,
                        values_from = c(lower, upper, mean, sd),
                        names_from = MetricTypeID,
                        names_glue = "{MetricTypeID}_{.value}",
                        values_fn = list) %>%
            mutate(PopulationName = list(all_pops_in() %>%
                                           filter(MetricTypeID == "Rbar") %>%
                                           pull(PopulationName) %>%
                                           unique())) %>%
            tidyr::unnest(everything()) |>
            select(where(\(x)!all(is.na(x)))),
          by = "PopulationName"
        )
    })

    observeEvent(all_pops(),{
      pop_file(all_pops() %>% filter(PopulationName == "Basse-C\u00F4te-Nord"))
    })
    # Current population --------------------------------
    output$cur_pop_ui <- renderUI({
      # req(input$param_source)
      # if(input$param_source == "file"){
      # option for loading data from file
      input$selected_language
      req(input$pop_name)

      pop_default <- all_pops() %>% filter(PopulationName == input$pop_name) %>%
        select(-PopulationName, -contains("iv"))

      iv_default <- all_pops() %>% filter(PopulationName == input$pop_name) %>%
        select(matches("_iv|_cv"))

      req(nrow(iv_default) > 0)

      if(any(stringr::str_detect(colnames(iv_default), "_iv"))){
        iv_default$type <- "logistic"
        iv_div <- div(
          sliderInput("S_iv_mean",
                      label = i18n$t("Interannual variation of survival rate"),
                      value = iv_default$S_iv_mean, min = 0.01, max = 2, step = 0.01
          ),
          sliderInput("R_iv_mean",
                      label = i18n$t("Interannual variation of calves per 100 females"),
                      value = iv_default$R_iv_mean, min = 0.01, max = 2, step = 0.01
          ),
          # note shape is stored under sd to have consistent column names
          sliderInput("S_iv_shape",
                      label = i18n$t("Shape of the distribution of interannual variation of survival rate"),
                      value = iv_default$S_iv_sd, min = 0.01, max = 50, step=0.1
          ),
          sliderInput("R_iv_shape",
                      label = i18n$t("Shape of the distribution of interannual variation of calves per 100 females"),
                      value = iv_default$R_iv_sd, min = 0.01, max = 50, step=0.1
          )
        )
      } else if(any(stringr::str_detect(colnames(iv_default), "_cv"))){
        iv_default$type <- "beta"
        iv_div <- div(
          sliderInput("S_cv",
                      label = i18n$t("Interannual variation of survival rate"),
                      value = c(iv_default$S_cv_lower, iv_default$S_cv_upper),
                      min = 0.01, max = 2, step = 0.01
          ),
          sliderInput("R_cv",
                      label = i18n$t("Interannual variation of calves per 100 females"),
                      value = c(iv_default$S_cv_lower, iv_default$S_cv_upper),
                      min = 0.01, max = 2, step = 0.01
          )
        )
      }

      # } else {
      #   iv_default <- eval(formals(caribouPopGrowth)$interannualVar)
      #   iv_default$type <- "beta"
      #   iv_default$R_shape <- 0
      #   iv_default$S_shape <- 0
      #
      #   pop_default <- estimateNationalRates(data.frame(fire = 0, Anthro = 0, fire_excl_anthro = 0),
      #                                   getNationalCoefficients(100)) %>%
      #     mutate(across(everything(), \(x)round(x, 2)),
      #            N0 = 1000) %>%
      #     rename_with(\(x)str_replace(x, "stdErr", "sd"))
      # }
      accordion(
        open = FALSE,
        id = "cur_pop",
        accordion_panel(
          title = i18n$t("Estimated demographic parameters"),
          div(
            id = "manual_entry",
            selectInput("ivType",
                        label = i18n$t("Type of interannual variation"),
                        choices = c("beta",
                                    "logistic"),
                        selected = iv_default$type
            ),
            sliderInput("N0",
                        label = i18n$t("Initial number of adult females"),
                        value = c(pop_default$lower_FemalePopulation,
                                  pop_default$upper_FemalePopulation),
                        min = 0, max = pop_default$upper_FemalePopulation + 1000
            ),
            sliderInput("S_bar",
                        label = i18n$t("Average % female survival"),
                        value = pop_default$S_bar * 100, min = 0, max = 99, step = 0.1
            ),
            sliderInput("R_bar",
                        label = i18n$t("Average calves per 100 females"),
                        value = pop_default$R_bar * 100, min = 0, max = 100, step = 0.1
            ),
            numericInput("S_sd",
                         label = i18n$t("Standard deviation of survival rate"),
                         value = round(pop_default$S_sd, 3)
            ),
            numericInput("R_sd",
                         label = i18n$t("Standard deviation of calves per 100 females"),
                         value = round(pop_default$R_sd, 3)
            ),
            iv_div
          )
        ),
        addl_params_ui("cur", mod_defaults, i18n, i18n$t("Current"))
      )

    })

    outputOptions(output, "cur_pop_ui", suspendWhenHidden = FALSE)

    # observeEvent(input$param_source, {
    #   if(input$param_source == "man"){
    #     accordion_panel_open("cur_pop", values = TRUE)
    #   }
    #   shinyjs::toggle("from_file", condition = input$param_source == "file")
    # })

    # # Alt scenario UI #-----------------------------------------------------------
    counter <- reactiveValues(n = 0)

    observeEvent({
      input$add_alt
    }, {
      req(input$add_alt)
      counter$n <- counter$n + 1

      n <- counter$n
      r <- input$R_bar
      s <- input$S_bar

      insertUI(
        div(id = paste0("alt_menu_", n),
            accordion(
              id = paste0("alt_box_", n),
              open = TRUE,
              accordion_panel(
                title = paste0(i18n$t("Alternative scenario"), " ", n),
                value = paste0("alt_box_p_", n),
                textInput(inputId = paste0("alt_name_", n),
                          label = i18n$t("Alternative scenario name")),
                sliderInput(inputId = paste0("alt_S_bar_", n),
                            label = i18n$t("Average % female survival"),
                            value = input$S_bar, min = 0, max = 99, step = 1),
                sliderInput(inputId = paste0("alt_R_bar_", n),
                            label = i18n$t("Average calves per 100 females"),
                            value = input$R_bar, min = 0, max = 100, step = 1),
                actionButton(paste0("alt_remove_", n),
                             i18n$t("Remove scenario"), icon("remove", lib = "glyphicon"),
                             style = "color: #fff; background-color: #800000; border-color: #800000")
              )
            )
        ),
        selector = "#run-section",
        where = "beforeBegin"
      )

      insertUI(addl_params_ui(n, mod_defaults, i18n, paste0(i18n$t("Scenario"), " ", n)),
               selector = "#cur_pop",
               where = "afterEnd")

      # close any existing alt scenario boxes
      to_close <- get_not_null_input("alt_box", input) %>% names()
      walk(to_close, \(x){
        accordion_panel_close(x, values = TRUE)
      })
    })


    remove_lst <- reactive({
      out <- get_not_null_input("alt_remove_", input)

      if(length(out) == 0){
        req(FALSE)
      }
      if(!any(unlist(out) > 0)){
        req(FALSE)
      }
      out
    })

    observeEvent(remove_lst(), {
      to_remove <- names(which((remove_lst() %>% unlist()) > 0)) %>%
        str_remove("alt_remove")

      removeUI(selector = paste0("div[id*='alt_menu", to_remove, "']"))

      removeUI(selector = paste0("div[id*='addl_params", to_remove, "']"))

      in_to_remove <- str_subset(names(input), paste0("^alt_.*", to_remove))

      # Note this sets the input to NULL but it still exists and has a name in
      # input
      walk(in_to_remove, \(x){
        shinyjs::runjs(paste0('Shiny.onInputChange("',x,'", null)'))
      })
    })

    #
    # # Run simulations #---------------------------------------------------------
    do_alt_scns <- reactive({
      alt_nms <-  str_subset(names(input), "^alt_")
      out <- map(alt_nms, \(x)input[[x]]) %>% set_names(alt_nms)

      if(length(out) == 0){
        return(FALSE)
      }

      unlist(out) > 0
    })

    input_hash <- reactive({
      digest::digest(list(
        input$R_cv,
        input$S_cv,
        input$R_iv_mean,
        input$R_iv_shape,
        input$S_iv_mean,
        input$S_iv_shape,
        input$numSteps,
        input$numPopsFit,
        input$pop_name,
        all_pops(),
        input$N0,
        input$R_bar,
        input$R_sd,
        input$S_bar,
        input$S_sd,
        input$ivType,
        get_addl_params("cur", input)
      ))
    })

    last_hash <- reactiveVal(NULL)

    iv_tbl <- reactive({
      if(input$ivType == "beta"){
        Riv_tbl <- data.frame(R_cv_min = input$R_cv[1],
                              R_cv_max = input$R_cv[2])
        Siv_tbl <- data.frame(S_cv_min = input$S_cv[1],
                              S_cv_max = input$S_cv[2])
      } else {
        Riv_tbl <- data.frame(R_iv_mean = input$R_iv_mean,
                              R_iv_shape = input$R_iv_shape)
        Siv_tbl <- data.frame(S_iv_mean = input$S_iv_mean,
                              S_iv_shape = input$S_iv_shape)
      }
      list(S = Siv_tbl, R = Riv_tbl)
    })

    last_cur_res <- reactiveVal(NULL)

    cur_res <- eventReactive(input$run_model, {

      # avoid re-running if it hasn't changed
      hash <- input_hash()

      if (identical(hash, isolate(last_hash()))) {
        return(isolate(last_cur_res()))
      }

      withProgress(message = i18n$t('Generating projections'), {
        incProgress(detail = i18n$t("Current scenario"))
        last_hash(hash)

        # update pop_file when model re-runs
        pop_file(all_pops() %>% filter(PopulationName == input$pop_name))

        n_steps <- max(c(input$numSteps, 100))


        cur_res <- suppressMessages(
          do.call(
            trajectoriesFromSummary,
            c(list(input$numPopsFit, # setting high and filtering later so matches inputs directly
                   N0 = data.frame(PopulationName = input$pop_name,
                                   N0 = mean(input$N0),
                                   N.lower = input$N0[1],
                                   N.upper = input$N0[2]),
                   Rbar = data.frame(PopulationName = input$pop_name,
                                     mean = input$R_bar/100,
                                     sd = input$R_sd,
                                     Year = 1:n_steps,
                                     Annual = 1:n_steps),
                   Sbar = data.frame(PopulationName = input$pop_name,
                                     mean = input$S_bar/100,
                                     sd = input$S_sd,
                                     Year = 1:n_steps,
                                     Annual = 1:n_steps),
                   Riv = iv_tbl()$R,
                   Siv = iv_tbl()$S,
                   type = input$ivType,
                   doSummary = TRUE,
                   returnSamples = TRUE),
              get_addl_params("cur", input)
            )
          )
        )
      })
      last_cur_res(cur_res)
      cur_res
    })

    pop_mod_all <- eventReactive(input$run_model, {
      n_steps <- max(c(input$numSteps, 100))
      req(cur_res())
      if(any(do_alt_scns())){
        R_lst <- get_not_null_input("alt_R_bar_", input)
        S_lst <- get_not_null_input("alt_S_bar_", input)
        scn_nms_lst <- get_not_null_input("alt_name_", input)
        withProgress(message = i18n$t('Generating projections'), {
        scn_res <- purrr::pmap(
          list(R_lst, S_lst, scn_nms_lst, names(scn_nms_lst), scn_nms_lst),
          \(x, y, z, nm, nm2){
            incProgress(detail = paste0(i18n$t("Alternative scenario: "), nm2), amount = 0.2)
            alt_res <- do.call(
              trajectoriesFromSummary,
              c(list(input$numPopsFit,
                     N0 = data.frame(PopulationName = input$pop_name,
                                     N0 = mean(input$N0),
                                     N.lower = input$N0[1],
                                     N.upper = input$N0[2]),
                     Rbar = data.frame(PopulationName = input$pop_name,
                                       mean = x/100,
                                       sd = input$R_sd,
                                       Year = 1:n_steps,
                                       Annual = 1:n_steps),
                     Sbar = data.frame(PopulationName = input$pop_name,
                                       mean = y/100,
                                       sd = input$S_sd,
                                       Year = 1:n_steps,
                                       Annual = 1:n_steps),
                     Riv = iv_tbl()$R,
                     Siv = iv_tbl()$S,
                     type = input$ivType,
                     doSummary = TRUE,
                     returnSamples = TRUE),
                     get_addl_params(str_remove(nm, "alt_name_"),
                                     input))
            )
            return(alt_res)
          }) %>%
          purrr::set_names(scn_nms_lst)
        })
      }else {
        scn_res <- NULL
      }

      out <- c(list(Current = cur_res()), scn_res)

      # set factor levels so Current is always first
      scn_levs <- c("Current", setdiff(unique(names(out)), "Current"))

      # combine lists
      out <- out |>
        purrr::imap(
          \(pop_list, pop_name) {
            purrr::map_if(pop_list, is.data.frame,
              \(x) {dplyr::mutate(x, PopulationName = pop_name)})
          })
      if(any(do_alt_scns())){
        out <- out |> purrr::transpose() |>
          purrr::map(
            ~ purrr::keep(.x, is.data.frame) %>%
              bind_rows() %>%
              mutate(PopulationName = factor(PopulationName,
                                             levels = scn_levs,
                                             labels = scn_levs))
          )
      } else {
        out <- out$Current
      }

      return(out)
    })

    pop_mod <- eventReactive(pop_mod_all(), {
      req(pop_mod_all())

      # filter to number of steps
      mod_lst <- pop_mod_all() %>%
        purrr::map_at(.at = c("summary", "samples"), \(x){
          x %>% filter(Timestep <= input$numSteps)
        })


      # get an evenly spread subset of replicates
      breaks <- seq(2.5, 97.5, length.out = input$numPops+1)

      even_subset <- mod_lst$samples %>% distinct(Replicate, LambdaPercentile) %>%
        mutate(bin = cut(LambdaPercentile, breaks = breaks, include.lowest = TRUE)) %>%
        filter(!is.na(bin)) %>%
        slice_sample(n = 1, by = bin) %>%
        select(Replicate)

      mod_lst$samples <- mod_lst$samples %>%
        semi_join(even_subset, by = c("Replicate"))
      mod_lst
    })
    # Population plot #--------------------------------------------------------------
    output$pop_plot <- renderPlot({
      req(pop_mod())
      input$selected_language

      maxN <- pop_mod()$samples %>% filter(MetricTypeID == "N") %>%
        pull(Amount) %>% max()

      plt <- plotTrajectories(pop_mod(), metrics = "Female population size",
                              centralTendency = "fromRates",
                              replicates = isolate(input$numPops),
                              multicolour_samples = FALSE, ribbon = FALSE,
                              add_N0 = TRUE)+
        ggplot2::labs(col = i18n$t("Scenario"), x = i18n$t("Years in the future"),
                      y =  i18n$t("Female population size") %>% str_wrap(25),
                      linewidth = i18n$t("Trajectory"))+
        ggplot2::guides(linewidth = ggplot2::guide_legend(override.aes = list(linewidth = c(1,2))),
                        color = ggplot2::guide_legend(override.aes = list(linewidth = c(2))))+
        scale_color_brewer(palette = "Dark2", labels = \(x)i18n$t(x))+
        scale_linewidth_continuous(range = c(1, 2), breaks = c(1,2),
                                   labels = c(i18n$t("Plausible"), i18n$t("Expected")))+
        scale_y_continuous(limits = c(0, min(isolate(max(input$N0))*3, maxN+10)),
                           expand = expansion())+
        scale_x_continuous(expand = expansion())
      plt
    })

    # Population change plot #---------------------------------------------------
    output$pop_change <- renderPlot({
      # Note: not currently in use will need updating
      req(FALSE)
      # req(pop_mod())
      # pop_plt <- pop_mod() %>%
      #   filter(time <= isolate(input$numSteps))
      #
      # ddg <- position_dodge()
      #
      # pop_plt %>%
      #   mutate(deaths = N0 - surviving_adFemales,
      #          fem_recruit = n_recruits/2,
      #          time = as.factor(time)) %>%
      #   pivot_longer(c(deaths, fem_recruit), names_to = "var", values_to = "num_animals") %>%
      #   pivot_wider(names_from = type, values_from = num_animals) %>%
      #   group_by(time, scn, var) %>%
      #   summarise(num_animals = mean(mean, na.rm = TRUE),
      #             min_animals = min(samp, na.rm = TRUE),
      #             max_animals = max(samp, na.rm = TRUE),
      #             .groups = "drop") %>%
      #   ggplot(aes(time, y = num_animals, ymax = max_animals, ymin = min_animals,
      #              fill = scn, alpha = var))+
      #   geom_col(position = ddg)+
      #   geom_errorbar(position = ddg)+
      #   scale_fill_brewer(palette = "Dark2")+
      #   scale_y_continuous(expand = expansion())+
      #   scale_x_discrete(expand = expansion())+
      #   scale_alpha_discrete(range = c(0.5, 1), labels = c(i18n$t("Deaths"), i18n$t("Recruits")))+
      #   labs(fill = i18n$t("Scenario"), y = i18n$t("Number of females"),
      #        x = i18n$t("Years in the future"), alpha = NULL)+
      #   facet_wrap(~scn, ncol = 1)


    })

    observeEvent(input$run_model, {
      # if(input$run_model > 1){
        nav_select(id = "body", selected = "results_tab")
      # }
    })


    # Population stats table #---------------------------------------------------
    pop_table <- eventReactive(input$run_model,{
      # R_t_mean came from the estimateBayesianRates estimate for the new year
      # and was the input to trajFromSum while Mean_Rbar is the output from
      # trajFromSum so they are slightly different but we should use R_t_mean
      # since that will match the inputs
      cur_tab <- data.frame(Scenario = "Current",
                        R_t_mean = input$R_bar,
                        S_t_mean = input$S_bar)

      if(any(do_alt_scns())){
        R_lst <- get_not_null_input("alt_R_bar_", input)
        S_lst <- get_not_null_input("alt_S_bar_", input)
        scn_nms_lst <- get_not_null_input("alt_name_", input)

        alt_tab <- pmap_dfr(list(R_lst, S_lst, scn_nms_lst, names(scn_nms_lst)),
                            \(x, y, z, nm) data.frame(
                              Scenario = ifelse(z == "", nm, z),
                              R_t_mean = x,
                              S_t_mean = y
                            ))
      } else {
        alt_tab <- NULL
      }

      in_tab <- bind_rows(cur_tab, alt_tab)

      min_max_tab <- pop_mod()$summary %>%
        filter(MetricTypeID %in% c("Rbar", "Sbar", "lambda_bar")) %>%
        distinct(MetricTypeID, PopulationName, Mean, lower, upper, probViable) %>%
        pivot_wider(names_from = MetricTypeID, names_prefix = "traj",
                    values_from = c(Mean, lower, upper, probViable)) |>
        select(-matches("probViable.*[R,S]bar"),
               -matches("upper.*lambda|lower.*lambda|ean.*lambda"))

      yr_min_pop <- pop_mod_all()$summary %>% filter(MetricTypeID == "N") %>%
        group_by(PopulationName) %>%
        summarise(
          `Time to < 10 females` =
            ifelse(length(which(Mean < 10)) == 0, paste0(">", max(c(input$numSteps, 100))),
                   as.character(min(Timestep[which(Mean < 10)])))
        )

      left_join(in_tab, yr_min_pop, by = join_by(Scenario == PopulationName)) %>%
        left_join(min_max_tab, by = join_by(Scenario == PopulationName))
    })

    output$pop_table <- renderTable({
      # Get upper and lower bounds from input file
      bar_bounds <- pop_file() %>%
        select(matches("bar_upper|bar_lower")) %>%
        mutate(across(everything(), \(x){round(x * 100)}))

      pct_change <- function(old, new, digits = 0){
        new <- round(new, digits)
        old <- round(old, digits)
        out <- round((new - old)/old *100, digits)
        paste0(ifelse(out > 0, "+", ""), out)
      }

      pop_table() %>%
        rowwise() %>%
        mutate(
          `Calves per 100 females` = ifelse(
            Scenario == "Current",
            paste0(round(R_t_mean, 0), "<br>", i18n$t("Range"), ": ",
                   bar_bounds$R_bar_lower, "-", bar_bounds$R_bar_upper),
            paste0(round(R_t_mean, 0),  "<br>% ",i18n$t("Difference"),": ",
                   pct_change(isolate(input$R_bar), R_t_mean))
          ),
          `Female survival` = ifelse(
            Scenario == "Current",
            paste0(round(S_t_mean, 0), "% <br>", i18n$t("Range"), ": ",
                   bar_bounds$S_bar_lower, "-", bar_bounds$S_bar_upper, "%"),
            paste0(round(S_t_mean, 0), "%<br>% ",i18n$t("Difference"),": ",
                   pct_change(isolate(input$S_bar), S_t_mean))
          ),
          probViable = round(probViable_trajlambda_bar * 100),
          .before = `Time to < 10 females`
        ) %>%
        select(-R_t_mean, -S_t_mean, -matches("_traj.*bar")) %>%
        # rename_with(\(x){paste(ifelse(str_detect(x, "min"), "Minimum", "Maximum"),
        #                        "realized",
        #                        ifelse(str_detect(x, "^R"), "recruitment", "survival"))},
        #             .cols = matches("._t_m"))%>%
        mutate(Scenario = ifelse(Scenario == "Current", i18n$t("Current"), Scenario)) %>%
        set_names(c(i18n$t("Scenario"), i18n$t("Calves per 100 females"), i18n$t("% Female survival"),
                    i18n$t("% Viable trajectories"), i18n$t("Years to < 10 females")))
    }, striped = TRUE, hover = TRUE, bordered = TRUE, digits = 0,
    sanitize.text.function = identity)

    # Recruitment and mortality plot #---------------------------------------------------
    # Only on button click so don't rerun simulations on resize window
    pop_cont_w <- eventReactive(input$run_model,{
      if(!is.null(session$clientData[["output_pop_plot_width"]])){
        return(session$clientData[["output_pop_plot_width"]])
      }else {
        # Uses window size if container does not exist yet
        return(input$dimension[1]-450)
      }
    })

    # Only on button click so don't rerun simulations on resize window
    r_m_cont_w <- eventReactive(input$run_model,{
      session$clientData[["output_r_m_plot_width"]]
    })

    output$r_m_plot <- renderPlot({
      req(pop_table())

      # Here we are using the results of the scenario which may differ slightly
      # from the inputs but we don't have upper and lower bounds on the inputs
      # for the alt scenario. Have set replicates high to make this better
      pop_table() %>%
        mutate(Scenario = factor(Scenario,
                                 levels = c("Current",
                                            setdiff(unique(pop_table()$Scenario),
                                                    "Current")),
                                 labels = c(i18n$t("Current"),
                                            setdiff(unique(pop_table()$Scenario),
                                                    "Current"))),
               across(matches("traj"), ~.x*100)) %>%
        select(Scenario, matches("traj"), -matches("probViable")) %>%
        pivot_longer(matches("_traj[R,S]"), names_to = c("var", ".value"),
                     names_sep = "_traj") %>%
        mutate(B = Rbar*Sbar/200,
               M = (100 - Sbar), .keep = "unused") %>%
        pivot_wider(names_from = var, values_from = c(B, M)) %>%
        pivot_longer(-Scenario, names_to = c("var", ".value"), names_sep = "_") %>%
        mutate(var = ifelse(var == "B", i18n$t("Female replacement rate"),
                            i18n$t("% Female mortality")) %>% str_wrap(14)) %>%

        ggplot(aes(var, y = Mean, ymax = upper, ymin = lower, fill = Scenario))+
        geom_col()+
        geom_errorbar()+
        facet_wrap(~Scenario, nrow = 1)+
        scale_fill_brewer(palette = "Dark2")+
        labs(x = NULL, y = NULL, fill = i18n$t("Scenario"))
    })

    # Body UI #-------------------------------------------------------------------
    output$welcome <- renderUI({
      req(input$selected_language)
      ret <- page_fillable(
        includeMarkdown(file.path(inst_dir, "app_text",
                                   paste0("intro_", input$selected_language, ".md"))),
        # this hidden input allows us to wait for this UI to render before adding to it
        div(style = "display:none", textInput(inputId = "hidden", label = "", value = "1"))
      )
      ret
    })
    output$input_data <- renderUI({
      desc_nm <- paste0("[d,D]escription_", input$selected_language, "$")
      desc_text <- all_pops_in() %>%
        filter(stringr::str_detect(MetricTypeID, desc_nm))
      if(nrow(desc_text)<1){
        desc_txt <- paste0("Description could not be loaded because there was ",
                           "no column matching: ", desc_nm)
      } else {
        desc_text <- desc_text %>% pull(PopulationName)
      }
      page_fillable(
        layout_column_wrap(
          width = "600px",
          heights_equal = "row",
          card(
            full_screen = TRUE,
            h4(i18n$t("Data description"), id = "intro-data-descrip"),
            markdown(desc_text),
            max_height = 300
          ),
          card(
            h4(i18n$t("Disclaimer"), id = "intro-survey-data"),
            p(i18n$t('Note that the data summarized and described here is provided by app users, and will differ among projects. The creators of the app do not take responsibility for the quality of the data.')),
            max_height = 300
          ),
          navset_card_tab(
            title = h4(i18n$t("Survey data summary")),
            nav_panel(
              i18n$t("Survival"),
              card_image(file = file.path(inst_dir, "www",
                                          paste0("survivalSummary", "_", input$selected_language,".png")),
                         fill = FALSE, width = 600),
              height = 400
            ),
            nav_panel(
              i18n$t("Recruitment"),
              card_image(file = file.path(inst_dir, "www",
                                          paste0("recruitmentSummary", "_", input$selected_language,".png")),
                         fill = FALSE, width = 600),
              p(em(i18n$t("Note, this graph displays the number of animals counted in aerial surveys in each year. The survey area or time spent surveying may differ from year to year so the numbers should not be directly compared from one year to the next. These values are used by the model to estimate the ratios of males to females and females to calves in the population."))),
              height = 400
            )),
          navset_card_tab(
            title = h4(i18n$t("Demographic rate estimates")),
            nav_panel(
              i18n$t("Survival"),
              card_image(file = file.path(inst_dir, "www",
                                          paste0("survBbouMulti", "_", input$selected_language,".png")),
                         fill = FALSE, width = 600),
              height = 400
            ),
            nav_panel(
              i18n$t("Recruitment"),
              card_image(file = file.path(inst_dir, "www",
                                          paste0("recBbouMulti", "_", input$selected_language,".png")),
                         fill = FALSE, width = 600),
              height = 400
            )
          ),
          card(
            h4(i18n$t("Data summary"), id = "intro-data-summary"),
            tableOutput("data_summary"),
            p(em(i18n$t("Note that results will not be shown for populations with only one year of recruitment or survival data because one year of data is insufficient for making reliable predictions.")))
          )
        )
      )
    })

    output$results <- renderUI({
      r_m_plot_width <- min(100+(350*(n_distinct(pop_mod()$summary$PopulationName))),
                            max(400, pop_cont_w()))
      ret <- page_fillable(
        id = "results_page",
        layout_columns(
          col_widths = c(12, 6, 3, 3, 12),

          navset_tab(
            nav_panel(i18n$t("Female population"),
                      plotOutput("pop_plot"),
                      p(style = 'padding-left: 25px',
                        i18n$t("Projected adult female population size over time. The darker line shows the outcome if we ignore uncertainty about demographic rates and variation among years. The paler lines show a variety of plausible outcomes given uncertainty about demographic rates and variation among years. Only the female population is shown because it is assumed that the number of females is what limits population growth. The population is considered stable if the line is flat or sloped upwards and is declining if the line slopes downward."))),
            # nav_panel(i18n$t("Female population change"),
            #           plotOutput("pop_change"))
          ),
          card(id = "pop_table_card", tableOutput("pop_table")),
          card(
            full_screen = TRUE,
            card_header(i18n$t("Glossary")),
            includeMarkdown(file.path(inst_dir, "app_text",
                                       paste0("glossary_", input$selected_language, ".md"))),
            height = "150px"
          ),
          card(
            full_screen = TRUE,
            card_header(i18n$t("Frequently asked questions")),
            includeMarkdown(file.path(inst_dir, "app_text",
                                      paste0("faq_", input$selected_language, ".md"))),
            height = "150px"
          ),
          layout_column_wrap(
            width = paste0(min(pop_cont_w(), r_m_plot_width+50), "px"),
            fixed_width = TRUE,
            card(
              plotOutput("r_m_plot", fill = FALSE,
                         width = r_m_plot_width-50),
              p(style = 'padding-left: 25px',
                i18n$t("The mean % female mortality and female replacement rate in each scenario. The error bars show the minimum and maximum expected values given the uncertainty in the population parameters. A population is stable or increasing when the female replacement rate is equal to or greater than % female mortality.")),

            )
          )
        )
      )
      ret
    })
    output$documentation <- renderUI({
      file_name_lang <- paste0("use_app_", input$selected_language, ".html")
      vig_file <- system.file(file.path("doc", file_name_lang),
                                     package = "CaribouDemographyBasicApp")
      if(vig_file == ""){
        vig_file <- file.path("vignettes", file_name_lang)
        if(!file.exists(vig_file))
        rmarkdown::render(file.path("vignettes", paste0("use_app_", input$selected_language, ".Rmd")),
                          output_file = here::here(vig_file),
                          output_options = list(self_contained = TRUE, toc = TRUE))
      }

      # keep only body
      vig_html_in <- readLines(vig_file)
      start <- stringr::str_which(vig_html_in, "</head>") + 1
      end <- stringr::str_which(vig_html_in, "</body>")
      drop <- stringr::str_which(vig_html_in, "<h1 class=\"title toc-ignore\">.*</h1>")
      use <- c(start:(drop-1), (drop+1):end)
      writeLines(vig_html_in[use], con = file.path(inst_dir, "www", file_name_lang))
      # delete the file so it is remade next time with updates
      file.remove(vig_file)
      div(
        includeHTML(file.path(inst_dir, "www", file_name_lang))
      )
      # tags$iframe(readLines(file.path(inst_dir, "www", "use_app.html")), width = "100%")

    })

    output$data_summary <- renderTable({
      dat_sum_nms <- c(PopulationName = i18n$t("Population name"),
                       N0 = i18n$t("Initial female population"),
                       Year = i18n$t("Initial population year"),
                       # i18n$t("Total number of collars by year"),
                       nSurvYears = i18n$t("Years of survival data"),
                       # i18n$t("Total number of females in aerial surveys"),
                       nRecruitYears = i18n$t("Years of recruitment data"),
                       Anthro = i18n$t("Anthropogenic disturbance"),
                       Fire_excl_anthro = i18n$t("Fire disturbance"))
      all_pops() %>%
        select(any_of(names(dat_sum_nms))) %>%
        set_names(dat_sum_nms[intersect(names(dat_sum_nms),
                                        colnames(all_pops()))])

    }, striped = TRUE, hover = TRUE, bordered = TRUE, digits = 0)

    # outputOptions(output, "pop_plot", suspendWhenHidden = FALSE)
    # outputOptions(output, "r_m_plot", suspendWhenHidden = FALSE)
    # Update data #---------------------------------------------------------------
    observeEvent(
      input$update_data,
      {
        showModal(modalDialog(
          fluidPage(
            h3(i18n$t("Update survey data")),
            p(i18n$t("Provide a URL linking to a Google Drive spreadsheet")),
            textInput("survey_url",
                      i18n$t("Google Drive spreadsheet URL:"),
                      value = def_survey_url),
            accordion(
              accordion_panel(
                title = i18n$t("Instructions to create a new data sheet"),
                p(i18n$t("You can supply a URL for your own Google Sheet to use your own data in the app.")),
                tags$ul(
                  tags$li(i18n$t("In your Google Drive account click 'New' and select 'Google Sheets'")),
                  tags$li(i18n$t("Fill the spreadsheet with your data. It must have the same sheets, and column names as the")," ",
                          a(i18n$t("example sheet."), href = "https://docs.google.com/spreadsheets/d/1i53nQrJXgrq3B6jO0ATHhSIbibtLq5TmmFL-PxGQNm8/edit?usp=sharing", target="_blank"), " ",
                          i18n$t("See the")," ",
                          a(i18n$t("bboutools website"), href = "https://LandSciTech.github.io/bboutools/articles/bboutools.html#providing-data", target="_blank"), " ",
                          i18n$t("for more information on how to format the data.")),
                  tags$li(i18n$t("Note: The data must be in a Google Sheet not an Excel file stored on Google Drive. To use an uploaded Excel file click 'File', then 'Save as Google Sheets'.")),
                  tags$li(i18n$t("If access to the Google Sheet is restricted it will be necessary to grant access to the app.")),
                  tags$li(i18n$t("The simpler option is to click 'Share' and under General Access select 'Anyone with the link` and choose the role 'Viewer'.")),
                  tags$li(i18n$t("Then click 'Copy link'. Paste the link into the text box above and click `Update`"))
                )
              )
            )
          ),
          footer = tagList(
            modalButton(i18n$t("Cancel")),
            actionButton("update_data_submit", i18n$t("Update"))
          ),
          size = "l"
        ))
      }
    )

    do_update <- reactiveVal(FALSE)

    observeEvent(
      input$update_data_submit, {
        # this lets Google sheets work for a public sheet without authentication
        googlesheets4::gs4_deauth()

        sh_name <- tryCatch(
          googlesheets4::gs4_get(input$survey_url)$name,
          error = function(e) e
        )

        if(!inherits(sh_name, "error")){
          do_update(TRUE)
        } else if(sh_name$message == "Client error: (403) PERMISSION_DENIED"){
          showModal(modalDialog(
            i18n$t("The url provided is for a protected Google sheet."),
            i18n$t("Click the Authenticate button below and follow the instructions to give this app permission to access files in your Google drive."),
            i18n$t('Alternatively, change the settings on the Google sheet so "Anyone with the link can view"'),
            footer = tagList(
              modalButton(i18n$t("Cancel")),
              actionButton("auth_gs", i18n$t("Authenticate"))
            ),
            size = "l"))
        } else {
          stop("Unrecognized error accessing spreadsheet")
        }


      }
    )

    observeEvent(input$auth_gs, {
      #Authenticate Google Sheets
      googlesheets4::gs4_auth(email = TRUE)
      do_update(TRUE)
    })

    observeEvent(
      do_update(), {
        req(do_update())

        showModal(modalDialog(
          i18n$t("Please wait while the data is processed. This may take several minutes."),
          i18n$t("See the progress bar in the bottom right."),
          footer = NULL,
          size = "m"))

        withProgress({
          tryCatch(
            expr = {
              pop_file_in <- update_data(input$survey_url,
                                         lang = input$selected_language,
                                         shiny_progress = TRUE,
                                         i18n = i18n,
                                         save_dir = data_dir)
            },
            error = function(e) {
              showNotification(
                paste0("The following error occurred while updating the data: ",
                       conditionMessage(e)),
                duration = NULL, type = "error"
              )
              shiny::removeModal()
              do_update(FALSE)
              # fail without turning off the app
              req(FALSE)
            }
          )

          })

        # update the reactive value
        all_pops_in(pop_file_in)

        # update the figures in www
        file.copy(from = file.path(data_dir, "www"), to = inst_dir,
                  recursive = TRUE)

        shiny::removeModal()
        nav_select(id = "body", selected = "input_data_tab")
        do_update(FALSE)
      }
    )

# Download data -----------------------------------------------------------

    output$download_data <- downloadHandler(
      filename = function() {
        paste0("caribou-app-data-", Sys.Date(), ".csv")
      },
      content = function(file) {
        all_pops_in() |> filter(!stringr::str_detect(MetricTypeID, "[d,D]escription")) |>
          write.csv(file)
      }
    )


    session$onSessionEnded(function() {
      stopApp()
    })
  }

  # Run the application
  shinyApp(ui = ui, server = server, options = list(launch.browser = TRUE))
}

