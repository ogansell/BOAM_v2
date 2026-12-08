
# UI ----------------------------------------------------------------------
ui <- fluidPage(
  theme = custom_theme,
  useShinyjs(),
  tags$head(

    tags$link(href = "https://fonts.googleapis.com/css2?family=Lato&display=swap", rel = "stylesheet"),
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(src = "app-hover-behaviour.js"), #THIS CONTAINS HOVEROVER INFORMATION
    tags$style(HTML("body { font-family: 'Lato', sans-serif; }")),

    # Scripts ----------------------------------------------------------------------

    tags$script(HTML("
    document.addEventListener('DOMContentLoaded', function(){
    var btn = document.getElementById('draft_import_btn');
    var file = document.querySelector('input[type=file][id$=\"draft_import_file\"]');
    if(btn && file){ btn.addEventListener('click', function(){ file.click(); }); }
    var xlsxBtn = document.getElementById('xlsx_upload_btn');
    var xlsxFile = document.querySelector('input[type=file][id$=\"xlsx_upload_file\"]');
    if(xlsxBtn && xlsxFile){ xlsxBtn.addEventListener('click', function(){ xlsxFile.click(); }); }
  });
                ")),
    tags$style(HTML("
    .invalid-input {
      border: 2px solid red !important;
      box-shadow: none !important;
    }
  ")),

    # Keepalive: send a periodic event to reset shinyapps.io's idle timer
    tags$script(HTML("
    setInterval(function() {
      Shiny.setInputValue('keepalive_ping', Date.now(), {priority: 'event'});
    }, 4 * 60 * 1000);
  "))

  ),

  tags$script(HTML("
  Shiny.addCustomMessageHandler('clearAllInvalidInputs', function(ids) {
    ids.forEach(function(id) {
      $('#' + id).removeClass('invalid-input');
    });
  });
")),

  tags$script(HTML("
  Shiny.addCustomMessageHandler('addInvalidClass', function(id) {
    $('#' + id).addClass('invalid-input');
  });
  Shiny.addCustomMessageHandler('removeInvalidClass', function(id) {
    $('#' + id).removeClass('invalid-input');
  });
")),

  # Autosave: persist a draft to browser localStorage after each completed
  # attribute, and offer to restore it if found on the next page load.
  tags$script(HTML("
  (function(){
    var AUTOSAVE_KEY = 'boam_autosave_draft';

    Shiny.addCustomMessageHandler('autosaveDraft', function(payload) {
      try {
        localStorage.setItem(AUTOSAVE_KEY, JSON.stringify({
          data: payload,
          ts: new Date().toLocaleString()
        }));
      } catch (e) {}
    });

    Shiny.addCustomMessageHandler('clearAutosave', function(msg) {
      try { localStorage.removeItem(AUTOSAVE_KEY); } catch (e) {}
    });

    function checkAutosave() {
      try {
        var raw = localStorage.getItem(AUTOSAVE_KEY);
        if (raw) {
          Shiny.setInputValue('autosave_check', JSON.parse(raw), {priority: 'event'});
        }
      } catch (e) {}
    }

    // On a local/fast connection 'shiny:connected' can fire before this
    // script runs and registers the listener, so poll for the socket
    // becoming ready as a fallback.
    $(document).on('shiny:connected', checkAutosave);
    (function pollConnected() {
      if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.$socket && Shiny.shinyapp.$socket.readyState === 1) {
        checkAutosave();
      } else {
        setTimeout(pollConnected, 50);
      }
    })();
  })();
")),

  tags$script(HTML(sprintf("
    // sandbox-style config (seconds). We set both to the same so warn == show.
    window.APP_CFG = { IDLE_LIMIT_SEC: %d, IDLE_WARN_AT_SEC: %d };
  ", IDLE_MODAL_MIN*60, IDLE_MODAL_MIN*60)))
  ,

  tags$script(HTML("
  (function(){
    var LIMIT   = (window.APP_CFG && window.APP_CFG.IDLE_LIMIT_SEC)   || 60;
    var WARN_AT = (window.APP_CFG && window.APP_CFG.IDLE_WARN_AT_SEC) || LIMIT;
    var remaining = LIMIT, warned = false;

    function activityReset(e){
      if (e && e.isTrusted === false) return;      // ignore synthetic events
      // ignore clicks on Save Draft so you can still see the modal if you want
      if (e && e.type === 'click') {
        var t = e.target;
        if (t && t.closest && t.closest('#draft_export')) return;
      }
       remaining = LIMIT;
      // only dismiss the idle modal if we had shown it
      if (warned && window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue('dismiss_idle', { ts: Date.now() }, {priority:'event'});
      }
      warned = false;
    }

    document.addEventListener('DOMContentLoaded', function(){
      // countdown tick
      setInterval(function(){
        remaining = Math.max(0, remaining - 1);

        // show warning once we cross WARN_AT (== LIMIT in our config)
       if (remaining === 0 && !warned) {
  warned = true;
  if (window.Shiny && Shiny.setInputValue) {
    Shiny.setInputValue('idle_warn', { ts: Date.now() }, {priority:'event'});
  }
}
        // optional: when it hits 0, keep sending the warn once per minute
        if (remaining === 0) {
          // keep the timer at 0 until there is activity
          remaining = 0;
        }
      }, 1000);

      // real user activity that clears the warning and resets the timer
      ['keydown','click','touchstart','pointerdown'].forEach(function(ev){
        window.addEventListener(ev, activityReset, {passive:true});
      });
      document.addEventListener('shiny:inputchanged', activityReset);
    });
  })();
")),

  # hidden file input (kept outside the header, stays invisible)
  tags$div(style = "display:none;",
           fileInput("draft_import_file", "Choose JSON", accept = ".json"),
           fileInput("xlsx_upload_file", "Choose Excel", accept = ".xlsx")
  ),

  div(
    id = "sticky_header",
    div(class = "top-stripe"),
    div(
      id = "header_bar",
      class = "title-bar",
      div(id = "header_text", "Biodiversity Offsetting", style = "flex: 1"),
      div(
        style = "display:flex; gap:20px; align-items:center; margin-right:8px;",
        downloadButton("draft_export", "Save Draft", class = "btn btn-dark-green"),
        actionButton("draft_import_btn", "Load Draft", class = "btn-dark-green", icon = icon("upload")),
        actionButton("new_report_btn", "New", class = "btn btn-dark-green", icon = icon("file"))
      ),
      img(id = "header_logo", src = "Logo.png", height = "70px", width = "70px", style = "margin-left: auto;")
    )
  )
  ,

  div(class = "container-fluid",
      tabsetPanel(id = "main_tabs", selected = "About this model",

                  # * About UI ------------------------------------------------------
                  tabPanel(
                    "About this model",
                    div(
                      class = "form-section",

                      HTML("
                        <p>This model evaluates offset proposals for ecological equivalence and net gain across biodiversity type,
                        amount, and time, based on user inputs, and can be used to simulate numerous biodiversity offset scenarios to compare predicted outcomes.</p>

                        <p>This model (BOAM-2G) is based on the biodiversity offset accounting model (BOAM, Maseyk 2016^)
                        and retains the hierarchical, relatively disaggregated structure (Figure 1) and use of 
                        Net Present Biodiversity Value (NPBV) to indicate predicated outcomes from offset proposals, 
                        coupled with prediction intervals to describe certainty associated with the model outputs.</p>

                        <p>The NPBV does not quantify predicted net gain outcomes. Outputs from this model should be further interpreted to meaningful 
                        ecological 'on-the-ground' measures to support quantified (e.g., 10%) net gain claims.</p>
                      "),

                      tags$img(
                        src = "custom/Screenshot 2025-10-14 at 6.40.52 PM.png",
                        style = "max-width: 100%; height: auto; margin-top: 15px;"
                      ),

                      tags$br(), tags$br(),

                      tags$h4("How uncertainty is calculated in this model"),

                      tags$p("The original BOAM model is deterministic and uses single point values to describe biodiversity values at the impact and offset sites. 
                      This revised model makes uncertainty explicit by using a Monte Carlo simulation framework to propagate
                             uncertainty through all stages of the offset calculation."),

                      tags$p("For each biodiversity attribute, the model takes the user’s inputs describing central tendency and uncertainty
                      (for example, a mean and a measure of spread such as standard deviation, sample size,
                      or an expert-elicited range) and generates 10,000 plausible values from an appropriate
                      statistical distribution constrained by ecological bounds. This is done independently for all four measurement points:
                             prior to impact, post impact, prior to offset, and post offset."),

                      tags$p("These simulated values are then carried through the full NPBV calculation - including benchmark scaling,
                             area weighting, confidence adjustment, and time discounting - producing 10,000 plausible NPBV outcomes for each attribute.
                             In this way, uncertainty in the inputs is consistently propagated through the entire model,
                             rather than being applied only to the final result."),

                      tags$p("From the resulting distribution of 10,000 outcomes,
                             the model reports three summary statistics:"),
                      tags$ul(
                        tags$li(tags$strong("Mean"), " — the central estimate of the NPBV."),
                        tags$li(tags$strong("5th percentile (P5)"), " — a pessimistic but plausible scenario,
                                representing the lower boundary below which only 5% of simulated outcomes fall."),
                        tags$li(tags$strong("95th percentile (P95)"), " — an optimistic but plausible scenario,
                                representing the upper boundary above which only 5% of simulated outcomes fall.")
                      ),

                      tags$p("Together, the P5 and P95 bounds define a 90% prediction interval - the range within which the
                             true NPBV is expected to fall with 90% probability, given the input assumptions.
                             Unlike traditional confidence intervals, these bounds are not constrained to be symmetric,
                             honestly reflecting the true shape of the underlying uncertainty in the model inputs and transformations."),

                      tags$p("At the component level, the model aggregates the attribute-level simulation results using equal weighting,
                             consistent with the BOAM framework’s disaggregated currency and its emphasis on like-for-like exchanges,
                             transparency, and the avoidance of implicit value weighting. For each of the 10,000 simulation runs,
                             the attribute-level NPBV values within a component are averaged to produce a single component-level NPBV.
                             The component-level mean, P5, and P95 are then derived from the resulting distribution of 10,000 component scores."),

                      tags$p("A negative P5 at either the attribute or component level indicates that there is a meaningful probability (at least 5%)
                             that the proposed offset will fail to achieve no net loss for that element of biodiversity, given the stated assumptions.
                             These cases are highlighted in red throughout the model outputs to clearly signal residual risk,
                             even where the mean outcome may be neutral or positive. Similarly, a positive mean NPBV with a 90% prediction interval that
                             includes zero indicates that the proposed offset may only achieve no net loss, thereby failing to guarantee a net gain outcome."),

                      tags$h4("What is a Benchmark Value?"),

                      tags$p("The Benchmark Value represents the highest possible condition for a given Biodiversity
                             Attribute — a reference point against which the measured values at the Impact and Offset
                             sites are scaled. It must be expressed in the same measurement unit used to describe that
                             attribute (e.g. if the attribute is measured as a percentage cover, the benchmark is the
                             percentage cover value representing the best attainable condition for that attribute)."),

                      tags$p("Each Mean, P5, and P95 measurement entered for an attribute is divided by its Benchmark
                             Value before being carried into the NPBV calculation (see ", tags$em("Impact Score"),
                             " and ", tags$em("Offset Score"), " in the formula above). This converts the raw
                             measurement into a proportion of the best possible condition, so that attributes measured
                             on different scales or in different units can still be combined and compared on a common,
                             disaggregated currency. Benchmark Values should be set using the best available ecological
                             reference condition for the attribute (e.g. from reference sites, published condition
                             metrics, or expert judgement), and documented in the supporting information for the
                             assessment."),

                      tags$h4("Choosing a distribution: which one fits your data?"),

                      tags$p("The model offers a few different ways of describing the uncertainty in a measurement,
                             depending on how that measurement was collected. Choosing the option that matches
                             how the data was gathered helps the model represent uncertainty realistically."),

                      tags$ul(
                        tags$li(
                          tags$strong("Normal — for measurements with a typical value and a spread either side. "),
                          "Use this when your value is a continuous measurement (e.g. percentage cover, an index score,
                           a density estimate) and you have a sense of both the average and how much it tends to vary —
                           for example, from repeat plots or survey rounds. You provide the average (mean) and a measure
                           of how spread out the values are (standard deviation)."
                        ),
                        tags$li(
                          tags$strong("Poisson — for counts of things. "),
                          "Use this when your data is a count — number of individuals, nests, burrows, sightings,
                           or similar — collected across a number of survey plots, transects, or visits. You provide
                           the average count and the number of plots/visits the count is based on. The model uses this
                           to work out how reliable that average count is likely to be: counts based on more plots are
                           treated as more certain than counts based on just a few."
                        ),
                        tags$li(
                          tags$strong("Negative Binomial — for counts that are more variable than usual. "),
                          "Some count data is 'patchy' — most plots have few or none, but occasionally a plot has a lot
                           more (e.g. species that occur in clumps or colonies). If your counts vary more than you'd
                           expect from a simple average (the variance is clearly bigger than the mean), this option
                           better reflects that extra variability. You provide the average count and the observed
                           variance across your sample."
                        ),
                        tags$li(
                          tags$strong("Expert elicited — for values based on professional judgement rather than direct measurement. "),
                          "Use this when there isn't enough direct survey data to calculate a mean and spread, and the
                           value instead relies on the judgement of an experienced ecologist or other expert. Rather
                           than a mean and standard deviation, you provide three values: a realistic low estimate,
                           a most likely (central) estimate, and a realistic high estimate, along with how confident
                           the expert is that the true value falls between the low and high estimates (e.g. 90%
                           confident). The model converts these into an equivalent average and spread, and always
                           treats expert-elicited values as following a typical bell-curve pattern of uncertainty."
                        )
                      ),

                      tags$p("If you're unsure which option applies, ask: ", tags$em("was this a direct count from survey
                             plots, a continuous measurement with known variability, or a best estimate from an expert
                             because direct data wasn't available?"), " That will usually point to the right choice."),

                      tags$p(tags$strong("A note on Expert elicited values and the Statistical Distribution selector: "),
                             "the Statistical Distribution chosen for an attribute (Normal, Poisson, or Negative
                             Binomial) only applies to measurement points entered as a mean/SD, Poisson count, or
                             Negative Binomial count. Any individual measurement point entered as ", tags$strong("Expert
                             elicited"), " is always simulated as Normal, regardless of that selection — it does not
                             override or change the attribute's chosen distribution for its other measurement points,
                             and the attribute's distribution choice does not change how an expert-elicited point is
                             simulated either. This is because the expert-elicited mean and SD are derived directly
                             from the low/median/high estimates assuming they are symmetric quantiles of a Normal
                             distribution; simulating that derived mean/SD under a different distribution shape would
                             misrepresent the expert's stated uncertainty rather than preserve it."),

                      tags$h4("For further information and assistance:"),
                      
                      tags$p("For further information on BOAM-2G see:
                            [ms in development – to add reference when available]"),
                      
                      tags$p("^For further information on the biodiversity offsetting accounting model see:
                             Maseyk FJF, Barea LP, Stephens RTT, Possingham HP, Dutson G, Maron M 2016. 
                             A disaggregated biodiversity offset accounting model to improve estimation of 
                             ecological equivalency and no net loss. Biological Conservation 204:322–332.")
                    )
                  ),

                  # * How to use this model UI ------------------------------------------------------
                  tabPanel(
                    "How to use this model",
                    div(
                      class = "form-section",
                      style = "max-width: 900px; margin: 0 auto;",
                      
                      # ── Important First Steps ──────────────────────────────────────────────
                      h4("Important First Steps"),
                      tags$ol(
                        tags$li("Read the ", tags$strong("About"), " tab."),
                        tags$li("Read the ", tags$strong("BOAM-2G Model Principles"), " tab."),
                        tags$li("Choose your method for data entry (Options A or B below).")
                      ),
                      
                      tags$hr(),
                      
                      # ── Option A: Manual Entry ─────────────────────────────────────────────
                      h4("Option A \u2014 Manual Data Entry"),
                      tags$ol(
                        tags$li("Complete the ", tags$strong("Project Details"), " tab."),
                        tags$li("Move to the ", tags$strong("Project Calculations"), " tab."),
                        tags$li("Enter Biodiversity Type."),
                        tags$li("Enter a Biodiversity Component."),
                        tags$li("Enter a Biodiversity Attribute."),
                        tags$li("Enter Measurement Unit, Benchmark Value, and Statistical Distribution."),
                        tags$li("Enter all Impact Site data for fields marked with an asterisk (*) first. Supporting information can be added later but is required for a complete output report."),
                        tags$li("Enter all Offset Site data for fields marked with an asterisk (*) first. Supporting information can be added later but is required for a complete output report."),
                        tags$li("Click ", tags$strong("Run Simulations"), "."),
                        tags$li("Click ", tags$strong("Save to Report & Reset"), "."),
                        tags$li("Repeat steps 5\u201310 for all additional Biodiversity Attributes within each Biodiversity Component."),
                        tags$li("Repeat steps 4\u201310 for all additional Biodiversity Components within each Biodiversity Type."),
                        tags$li("Repeat steps 3\u201310 for all additional Biodiversity Types targeted within the proposed offset."),
                        tags$li("Move to the ", tags$strong("Export Report"), " tab and click ", tags$strong("Download Summary"), " or ", tags$strong("Download Full Report"), ".")
                      ),
                      
                      div(class = "alert alert-info",
                          tags$strong("Tip: "), "Use ", tags$strong("Save Draft"), " regularly to ensure work is not lost. Drafts can be reloaded into a fresh session via ", tags$strong("Load Draft"), "."
                      ),
                      
                      tags$hr(),
                      
                      # ── Option B: Excel Upload ─────────────────────────────────────────────
                      h4("Option B \u2014 Bulk Data Entry via Excel Upload"),
                      tags$ol(
                        tags$li("Complete the ", tags$strong("Project Details"), " tab."),
                        tags$li("Move to the ", tags$strong("Project Calculations"), " tab."),
                        tags$li("Click ", tags$strong("Download Template"), " and complete the spreadsheet."),
                        tags$li("Click ", tags$strong("Upload Data"), " \u2014 simulations will run automatically."),
                        tags$li("Click ", tags$strong("Save to Report & Reset"), "."),
                        tags$li("Move to the ", tags$strong("Export Report"), " tab and click ", tags$strong("Download Summary"), " or ", tags$strong("Download Full Report"), ".")
                      ),
                      
                      div(class = "alert alert-info",
                          tags$strong("Tip: "), "Use ", tags$strong("Save Draft"), " regularly to ensure work is not lost. Drafts can be reloaded into a fresh session via ", tags$strong("Load Draft"), "."
                      ),
                      
                      tags$hr()
                    )
                  ),
                  # * BOAM-2G Model Principles ──────────────────────────────────────────
                  tabPanel(
                    "BOAM-2G Model Principles",
                    div(
                      class = "form-section",
                      style = "max-width: 900px; margin: 0 auto;",
                      p("The purpose of these principles is to reinforce the protocols and standards that accompany the 
                        Biodiversity Offsets Accounting Model and to further inform good practice use of BOAM-2G.
                        Deviating from these principles risks inappropriate use of the model and undermining the credibility of any offset proposal."),
                      tags$table(
                        class = "table table-bordered",
                        style = "margin-top: 12px;",
                        tags$thead(tags$tr(
                          tags$th(style = "width:15%;", "Principle"),
                          tags$th(style = "width:42%;", "Requirement"),
                          tags$th(style = "width:43%;", "Explanation")
                        )),
                        tags$tbody(
                          tags$tr(
                            tags$td(tags$strong("Principle 1")),
                            tags$td("The model must be used by a suitably qualified ecologist with experience in biodiversity offsetting and use of models. Contributors to expert elicitation processes must also be suitably qualified and experienced in the relevant ecological discipline."),
                            tags$td("Designing a biodiversity offset is complex and requires a solid grounding in ecology, restoration, conservation techniques, and statistics. It is common for a group of ecologists covering different disciplines to be involved in the same offset design.")
                          ),
                          tags$tr(
                            tags$td(tags$strong("Principle 2")),
                            tags$td(
                              "The following constraints and data standards must be adhered to:",
                              tags$ol(
                                tags$li("Selected biodiversity attributes are inclusive of a meaningful range of biodiversity components representing biodiversity types."),
                                tags$li("Biodiversity attributes capture important biological states (e.g., different stages and/or ages of species)."),
                                tags$li("Parameters and values are empirically informed wherever possible; unverifiable parameters are avoided."),
                                tags$li("The currency is disaggregated, reducing trade-offs between dissimilar biodiversity."),
                                tags$li("Currency limitations are understood and rules addressing concealed loss are set outside the model."),
                                tags$li("Where empirical data are lacking, uncertainty is explicitly quantified.")
                              )
                            ),
                            tags$td("Area-by-condition currencies assume area and condition are equitable and exchangeable, with no theoretical basis for this. This model addresses the surrogacy issue by applying the area multiplier separately to the condition measure. See also Principle 5.")
                          ),
                          tags$tr(
                            tags$td(tags$strong("Principle 3")),
                            tags$td("Model outputs are not a standalone answer. They must be used alongside internationally recognised offsetting principles, the mitigation hierarchy, and social, cultural, and ecological considerations including mana whenua engagement and incorporation of m\u0101tauranga."),
                            tags$td("The model evaluates ecological equivalence of biodiversity exchanges intended to deliver net gain. Demonstrating an acceptably high likelihood of achieving this is central to the offset design, but the outputs do not on their own complete the offset design.")
                          ),
                          tags$tr(
                            tags$td(tags$strong("Principle 4")),
                            tags$td("The level of certainty associated with a proposed offset action must exceed 50%. Adaptive management must only be used to refine techniques above this threshold, not to test whether an action will work. Certainty must be demonstrated through evidence-based methods and documented in the offset proposal."),
                            tags$td("Experimental methods aimed at generating biodiversity gains are not appropriate for delivering an offset. The required certainty level must be justified within the supporting documentation in the model output report.")
                          ),
                          tags$tr(
                            tags$td(tags$strong("Principle 5")),
                            tags$td("Incorporating consideration of extent as well as enhancing condition into offset proposals should be pursued wherever possible."),
                            tags$td("This model uses an area-by-condition approach despite no theoretical basis for area and condition being equitable and exchangeable. This limitation must be addressed outside the model. Without replacement of area (as well as condition), downward trajectories for indigenous representation in the landscape will not be reversed.")
                          )
                        )
                      )
                    )
                  ),

                  # * Project Details UI ------------------------------------------------------

                  tabPanel("Project Details",
                           div(class = "form-section",
                               fluidRow(
                                 column(12, textInput("project_name", label = "Project Name", placeholder = "Enter project name", width = "100%")),
                                 column(8, textInput("prepared_by", "Prepared By", placeholder = "Enter your name", width = "100%")),
                                 column(4, dateInput("date", "Date", Sys.Date(), format = "dd-mm-yyyy", width = "100%"))
                               )
                           ),
                           div(class = "form-section",
                               textAreaInput("proposal_overview", "Summary of Proposal Overview", placeholder = "Describe the proposed development activity and the ecological and biodiversity features to be impacted. [500 words]", rows = 6, width = "100%"),
                               tags$br(),
                               textAreaInput("ecological_context", "Ecological Context and Impact Summary", placeholder = "Summarise the context of the ecological and biodiversity features impacted by the proposed development. [500 words]", rows = 6, width = "100%"),
                               tags$br(),
                               textAreaInput("biodiversity_impacts", "Biodiversity Impacts Addressed Outside of the Model", placeholder = "Summarise any additional ecological values at the site that may be affected by the activity but are not included in this model. [500 words]", rows = 6, width = "100%"),
                               tags$br(),
                               textAreaInput("offset_package", "Summary Description of Proposed Offset Package", placeholder = "Describe the proposed offset package. [500 words]", rows = 6, width = "100%")
                           ),
                           div(style = "text-align: center;",
                               actionButton("go_to_inputs", "Proceed to Project Calculations >", class = "btn btn-dark-green", style = "margin-bottom: 20px;")
                           )
                  ),

                  # * Project Calculations UI ------------------------------------------------------

                  tabPanel("Project Calculations",

                           # __Required field legend ------------------------------------------------
                           tags$p(style = "font-size: 0.85em; color: #555; margin: 6px 0 0;",
                                  tags$span(" *", style = "color:#c62828; font-weight:bold;"),
                                  " indicates a required field"),

                           # __Excel Upload / Template ------------------------------------------------
                           div(
                             style = "margin: 10px 0; padding: 12px; background: #f0f7f4; border: 1px solid #c8e6c9; border-radius: 6px;",
                             tags$p(style = "font-weight: 600; margin-bottom: 8px;",
                                    icon("file-excel"), " Bulk Data Entry via Excel"),
                             tags$p(style = "font-size: 0.85em; color: #555; margin-bottom: 10px;",
                                    "Download the template, fill in your data, and upload to populate all attributes at once. This will replace any existing data."),
                             div(style = "display: flex; gap: 12px; align-items: center;",
                                 downloadButton("xlsx_template_download", "Download Template",
                                                class = "btn btn-dark-green", icon = icon("download")),
                                 actionButton("xlsx_upload_btn", "Upload Data",
                                              class = "btn btn-dark-green", icon = icon("upload"))
                             ),
                             # Validation results area (initially hidden)
                             uiOutput("xlsx_validation_ui")
                           ),

                           # __Biodiversity ----------------------------------------------------------
                           div(class = "colored-box red-box form-section-box",
                               div(class = "box-header", "Biodiversity"),
                               div(class = "compact-grid",
                                   div(class = "input-block", req_label("Biodiversity Type", `for` = "biodiversity_type"), textInput("biodiversity_type", label = NULL, value = "")),
                                   div(class = "input-block", req_label("Biodiversity Component", `for` = "biodiversity_component"), textInput("biodiversity_component", label = NULL, value = "")),
                                   div(class = "input-block", req_label("Biodiversity Attribute", `for` = "biodiversity_attribute"), textInput("biodiversity_attribute", label = NULL, value = "")),
                                   div(class = "input-block", req_label("Measurement Unit", `for` = "measurement_unit"), textInput("measurement_unit", label = NULL, value = "")),
                                   div(class = "input-block", req_label("Benchmark Value"), numericInput("benchmark_value", label = NULL, value = NULL, width = "100%")),
                                   div(class = "input-block", req_label("Statistical Distribution"), selectInput("distribution", label = NULL, choices = c("","Normal", "Poisson", "Negative Binomial"), selected = NULL, width = "100%")),
                                   # Distribution hint panel
                                   conditionalPanel(
                                     condition = "input.distribution == 'Poisson'",
                                     div(style = "grid-column: 1 / -1; background:#e8f4fd; border-left:4px solid #1a73e8; padding:8px 12px; border-radius:4px; font-size:0.875em;",
                                         HTML("<strong>Poisson distribution selected.</strong> Enter the expected count (mean &lambda;) and sample size (<em>n</em>) for each measurement period. Standard deviation is derived via Method of Moments: <strong>SD = &radic;&lambda; / &radic;n</strong>. All simulations use <em>rpois(&lambda;)</em> internally.")
                                     )
                                   ),
                                   conditionalPanel(
                                     condition = "input.distribution == 'Negative Binomial'",
                                     div(style = "grid-column: 1 / -1; background:#f3e8fd; border-left:4px solid #7b1fa2; padding:8px 12px; border-radius:4px; font-size:0.875em;",
                                         HTML("<strong>Negative Binomial distribution selected.</strong> Enter the expected mean (&mu;) and observed variance (s&sup2;) for each measurement period. The dispersion parameter k is derived automatically via Method of Moments: <strong>k = &mu;&sup2; / (s&sup2; &minus; &mu;)</strong>. Variance must be greater than the mean &mdash; if not, use a Poisson or Normal distribution instead.")
                                     )
                                   )
                                   # # Remove number of simulations as it's baked in
                                   # div(class = "input-block", tags$label("Number of Simulations", `for` = "num_simulations"), numericInput("num_simulations", label = NULL, value = NULL, min = 10, step = 10))
                               )
                           ),

                           div(class = "two-col-panels",
                               # __Impact -----------------------------------------
                               div(class = "colored-box blue-box form-section-box",
                                   div(class = "box-header", "Impact Site"),
                                   div(class = "compact-grid",

                                       # Impact Area (always start on a new row)
                                       div(class = "input-block row-start",  # Impact Area
                                           req_label("Impact Area"),
                                           numericInput("impact_area", label = NULL, value = "", width = "100%")
                                       ),
                                       # Impact Area Unit
                                       div(class = "input-block",
                                           req_label("Impact Area Measurement Unit"),
                                           selectInput("impact_area_unit", label = NULL, choices = c("","km","m","ha","m²"), width = "100%")
                                       ),

                                       # ── Prior Impact measurement ───────────────────────────────────────────
                                       div(class = "input-block row-start",
                                           req_label("Prior Impact — Data Type"),
                                           selectInput("prior_impact_data_type", label = NULL,
                                                       choices = c("","Empirical","Modelled","Expert elicited","Proxy value"),
                                                       width = "100%")
                                       ),
                                       # Non-expert justification panels
                                       conditionalPanel(
                                         condition = "input.prior_impact_data_type == 'Empirical'",
                                         div(class="input-block", textAreaInput("prior_impact_empirical_details","Provide sample size & duration:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.prior_impact_data_type == 'Modelled'",
                                         div(class="input-block", textAreaInput("prior_impact_modelled_details","Describe the model:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.prior_impact_data_type == 'Proxy value'",
                                         div(class="input-block", textAreaInput("prior_impact_proxy_details","Give reference and/or describe:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       # Direct numeric inputs (hidden when Expert elicited)
                                       conditionalPanel(
                                         condition = "input.prior_impact_data_type != 'Expert elicited'",
                                         div(class = "input-block row-start",
                                             req_label("Mean Attribute Measure Prior To Impact"),
                                             numericInput("mx_prior_impact_mean", label = NULL, value = "", width = "100%")
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Normal' || input.distribution == ''",
                                           div(class = "input-block",
                                               req_label("SD Prior Impact"),
                                               numericInput("mx_prior_impact_sd", label = NULL, value = "", width = "100%"))
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Poisson'",
                                           div(class = "input-block",
                                               req_label(HTML("Sample Size Prior to Impact <small><em>(n — MoM: SD=&radic;&lambda;/&radic;n)</em></small>")),
                                               numericInput("impact_sample_size_prior", label = NULL, value = "", min = 1, step = 1, width = "100%"))
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Negative Binomial'",
                                           div(class = "input-block",
                                               req_label(HTML("Variance Prior to Impact <small><em>(must be &gt; mean; k derived as &mu;&sup2;/(s&sup2;&minus;&mu;))</em></small>")),
                                               numericInput("mx_prior_impact_var", label = NULL, value = "", min = 0, step = 0.1, width = "100%"))
                                         )
                                       ),
                                       # SHELF expert elicitation panel — Prior Impact
                                       conditionalPanel(
                                         condition = "input.prior_impact_data_type == 'Expert elicited'",
                                         div(style="grid-column:1/-1;background:#fff8e1;border-left:4px solid #f9a825;padding:10px 14px 8px;border-radius:4px;margin:4px 0;",
                                           tags$p(style="font-weight:600;margin-bottom:4px;font-size:0.9em;",
                                                  HTML("&#128101; SHELF Elicitation &mdash; <em>Prior to Impact</em>")),
                                           tags$p(style="font-size:0.82em;color:#555;margin-bottom:8px;",
                                                  "Enter the expert plausible range as percentiles. A distribution is fitted automatically to these percentiles and the plausible bounds below."),
                                           fluidRow(
                                             column(4, numericInput("prior_impact_p_low",  HTML("P_low <small>(e.g. P5 or P25)</small>"),  value=NULL, width="100%")),
                                             column(4, numericInput("prior_impact_p50",    HTML("Median <small>(P50)</small>"),             value=NULL, width="100%")),
                                             column(4, numericInput("prior_impact_p_high", HTML("P_high <small>(e.g. P95 or P75)</small>"), value=NULL, width="100%"))
                                           ),
                                           fluidRow(
                                             column(6, selectInput("prior_impact_ci_level",
                                                                   HTML("Credible interval <small>(% spanned by low–high)</small>"),
                                                                   choices=c("90% (P5–P95)"="0.90","80% (P10–P90)"="0.80","50% (P25–P75)"="0.50"),
                                                                   selected="0.90", width="100%")),
                                             column(6, textAreaInput("prior_impact_expert_affiliations","Expert(s) and affiliations:",
                                                                     placeholder="List names & organisations", width="100%", rows=2))
                                           ),
                                           fluidRow(
                                             column(4, numericInput("prior_impact_shelf_lower", HTML("Plausible minimum <small>(hard floor, e.g. 0)</small>"), value=0, width="100%")),
                                             column(4, numericInput("prior_impact_shelf_upper", HTML("Plausible maximum <small>(optional)</small>"), value=NULL, width="100%")),
                                             column(4, selectInput("prior_impact_shelf_dist", HTML("Fitted distribution <small>(override)</small>"),
                                                                   choices=c("Best fitting"="","Normal"="Normal","Log-normal"="Log-normal","Gamma"="Gamma","Beta"="Beta"),
                                                                   selected="", width="100%"))
                                           ),
                                           div(style="margin-top:4px;", uiOutput("prior_impact_shelf_derived"))
                                         )
                                       ),

                                       # ── Post Impact measurement ────────────────────────────────────────────
                                       div(class = "input-block row-start",
                                           req_label("Post Impact — Data Type"),
                                           selectInput("post_impact_data_type", label = NULL,
                                                       choices = c("","Empirical","Modelled","Expert elicited","Proxy value"),
                                                       width = "100%")
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_impact_data_type == 'Empirical'",
                                         div(class="input-block", textAreaInput("post_impact_empirical_details","Provide sample size & duration:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_impact_data_type == 'Modelled'",
                                         div(class="input-block", textAreaInput("post_impact_modelled_details","Describe the model:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_impact_data_type == 'Proxy value'",
                                         div(class="input-block", textAreaInput("post_impact_proxy_details","Give reference and/or describe:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_impact_data_type != 'Expert elicited'",
                                         div(class = "input-block row-start",
                                             req_label("Mean Attribute Measure Post Impact"),
                                             numericInput("mx_post_impact_mean", label = NULL, value = "", width = "100%")
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Normal' || input.distribution == ''",
                                           div(class = "input-block",
                                               req_label("SD Post Impact"),
                                               numericInput("mx_post_impact_sd", label = NULL, value = "", width = "100%"))
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Poisson'",
                                           div(class = "input-block",
                                               req_label(HTML("Sample Size Post Impact <small><em>(n)</em></small>")),
                                               numericInput("impact_sample_size_post", label = NULL, value = "", min = 1, step = 1, width = "100%"))
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Negative Binomial'",
                                           div(class = "input-block",
                                               req_label(HTML("Variance Post Impact <small><em>(must be &gt; mean; k derived as &mu;&sup2;/(s&sup2;&minus;&mu;))</em></small>")),
                                               numericInput("mx_post_impact_var", label = NULL, value = "", min = 0, step = 0.1, width = "100%"))
                                         )
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_impact_data_type == 'Expert elicited'",
                                         div(style="grid-column:1/-1;background:#fff8e1;border-left:4px solid #f9a825;padding:10px 14px 8px;border-radius:4px;margin:4px 0;",
                                           tags$p(style="font-weight:600;margin-bottom:4px;font-size:0.9em;",
                                                  HTML("&#128101; SHELF Elicitation &mdash; <em>Post Impact</em>")),
                                           tags$p(style="font-size:0.82em;color:#555;margin-bottom:8px;",
                                                  "Enter the expert plausible range as percentiles. A distribution is fitted automatically to these percentiles and the plausible bounds below."),
                                           fluidRow(
                                             column(4, numericInput("post_impact_p_low",  HTML("P_low <small>(e.g. P5 or P25)</small>"),  value=NULL, width="100%")),
                                             column(4, numericInput("post_impact_p50",    HTML("Median <small>(P50)</small>"),             value=NULL, width="100%")),
                                             column(4, numericInput("post_impact_p_high", HTML("P_high <small>(e.g. P95 or P75)</small>"), value=NULL, width="100%"))
                                           ),
                                           fluidRow(
                                             column(6, selectInput("post_impact_ci_level",
                                                                   HTML("Credible interval <small>(% spanned by low–high)</small>"),
                                                                   choices=c("90% (P5–P95)"="0.90","80% (P10–P90)"="0.80","50% (P25–P75)"="0.50"),
                                                                   selected="0.90", width="100%")),
                                             column(6, textAreaInput("post_impact_expert_affiliations","Expert(s) and affiliations:",
                                                                     placeholder="List names & organisations", width="100%", rows=2))
                                           ),
                                           fluidRow(
                                             column(4, numericInput("post_impact_shelf_lower", HTML("Plausible minimum <small>(hard floor, e.g. 0)</small>"), value=0, width="100%")),
                                             column(4, numericInput("post_impact_shelf_upper", HTML("Plausible maximum <small>(optional)</small>"), value=NULL, width="100%")),
                                             column(4, selectInput("post_impact_shelf_dist", HTML("Fitted distribution <small>(override)</small>"),
                                                                   choices=c("Best fitting"="","Normal"="Normal","Log-normal"="Log-normal","Gamma"="Gamma","Beta"="Beta"),
                                                                   selected="", width="100%"))
                                           ),
                                           div(style="margin-top:4px;", uiOutput("post_impact_shelf_derived"))
                                         )
                                       )
                                   )
                               ),

                               # __Offset -----------------------------------------
                               div(class = "colored-box purple-box form-section-box",
                                   div(class = "box-header", "Offset Site"),
                                   div(class = "compact-grid offset-grid",
                                       div(class = "input-block", req_label("Offset Area"), numericInput("offset_area", label = NULL, value = "", width = "100%")),
                                       div(class = "input-block", req_label("Offset Area Unit"), selectInput("offset_area_unit", label = NULL, choices = c("","km","m", "ha", "m²"), width = "100%")),
                                       # ── Prior Offset measurement ───────────────────────────────────────────
                                       div(class = "input-block row-start",
                                           req_label("Prior Offset — Data Type"),
                                           selectInput("prior_offset_data_type", label = NULL,
                                                       choices = c("","Empirical","Modelled","Expert elicited","Proxy value"),
                                                       width = "100%")
                                       ),
                                       conditionalPanel(
                                         condition = "input.prior_offset_data_type == 'Empirical'",
                                         div(class="input-block", textAreaInput("prior_offset_empirical_details","Provide sample size & duration:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.prior_offset_data_type == 'Modelled'",
                                         div(class="input-block", textAreaInput("prior_offset_modelled_details","Describe the model:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.prior_offset_data_type == 'Proxy value'",
                                         div(class="input-block", textAreaInput("prior_offset_proxy_details","Give reference and/or describe:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.prior_offset_data_type != 'Expert elicited'",
                                         div(class = "input-block row-start",
                                             req_label("Mean Attribute Measure Prior To Offset"),
                                             numericInput("mx_prior_offset_mean", label = NULL, value = "", width = "100%")
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Normal' || input.distribution == ''",
                                           div(class = "input-block",
                                               req_label("SD Prior Offset"),
                                               numericInput("mx_prior_offset_sd", label = NULL, value = "", width = "100%"))
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Poisson'",
                                           div(class = "input-block",
                                               req_label(HTML("Sample Size Prior to Offset <small><em>(n — MoM: SD=&radic;&lambda;/&radic;n)</em></small>")),
                                               numericInput("offset_sample_size_prior", label = NULL, value = "", min = 1, step = 1, width = "100%"))
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Negative Binomial'",
                                           div(class = "input-block",
                                               req_label(HTML("Variance Prior to Offset <small><em>(must be &gt; mean; k derived as &mu;&sup2;/(s&sup2;&minus;&mu;))</em></small>")),
                                               numericInput("mx_prior_offset_var", label = NULL, value = "", min = 0, step = 0.1, width = "100%"))
                                         )
                                       ),
                                       conditionalPanel(
                                         condition = "input.prior_offset_data_type == 'Expert elicited'",
                                         div(style="grid-column:1/-1;background:#fff8e1;border-left:4px solid #f9a825;padding:10px 14px 8px;border-radius:4px;margin:4px 0;",
                                           tags$p(style="font-weight:600;margin-bottom:4px;font-size:0.9em;",
                                                  HTML("&#128101; SHELF Elicitation &mdash; <em>Prior to Offset</em>")),
                                           tags$p(style="font-size:0.82em;color:#555;margin-bottom:8px;",
                                                  "Enter the expert plausible range as percentiles. A distribution is fitted automatically to these percentiles and the plausible bounds below."),
                                           fluidRow(
                                             column(4, numericInput("prior_offset_p_low",  HTML("P_low <small>(e.g. P5 or P25)</small>"),  value=NULL, width="100%")),
                                             column(4, numericInput("prior_offset_p50",    HTML("Median <small>(P50)</small>"),             value=NULL, width="100%")),
                                             column(4, numericInput("prior_offset_p_high", HTML("P_high <small>(e.g. P95 or P75)</small>"), value=NULL, width="100%"))
                                           ),
                                           fluidRow(
                                             column(6, selectInput("prior_offset_ci_level",
                                                                   HTML("Credible interval <small>(% spanned by low–high)</small>"),
                                                                   choices=c("90% (P5–P95)"="0.90","80% (P10–P90)"="0.80","50% (P25–P75)"="0.50"),
                                                                   selected="0.90", width="100%")),
                                             column(6, textAreaInput("prior_offset_expert_affiliations","Expert(s) and affiliations:",
                                                                     placeholder="List names & organisations", width="100%", rows=2))
                                           ),
                                           fluidRow(
                                             column(4, numericInput("prior_offset_shelf_lower", HTML("Plausible minimum <small>(hard floor, e.g. 0)</small>"), value=0, width="100%")),
                                             column(4, numericInput("prior_offset_shelf_upper", HTML("Plausible maximum <small>(optional)</small>"), value=NULL, width="100%")),
                                             column(4, selectInput("prior_offset_shelf_dist", HTML("Fitted distribution <small>(override)</small>"),
                                                                   choices=c("Best fitting"="","Normal"="Normal","Log-normal"="Log-normal","Gamma"="Gamma","Beta"="Beta"),
                                                                   selected="", width="100%"))
                                           ),
                                           div(style="margin-top:4px;", uiOutput("prior_offset_shelf_derived"))
                                         )
                                       ),

                                       # ── Post Offset measurement ────────────────────────────────────────────
                                       div(class = "input-block row-start",
                                           req_label("Post Offset — Data Type"),
                                           selectInput("post_offset_data_type", label = NULL,
                                                       choices = c("","Empirical","Modelled","Expert elicited","Proxy value"),
                                                       width = "100%")
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_offset_data_type == 'Empirical'",
                                         div(class="input-block", textAreaInput("post_offset_empirical_details","Provide sample size & duration:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_offset_data_type == 'Modelled'",
                                         div(class="input-block", textAreaInput("post_offset_modelled_details","Describe the model:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_offset_data_type == 'Proxy value'",
                                         div(class="input-block", textAreaInput("post_offset_proxy_details","Give reference and/or describe:","",placeholder="250 words",width="100%",rows=3))
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_offset_data_type != 'Expert elicited'",
                                         div(class = "input-block row-start",
                                             req_label("Mean Attribute Measure Post Offset"),
                                             numericInput("mx_post_offset_mean", label = NULL, value = "", width = "100%")
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Normal' || input.distribution == ''",
                                           div(class = "input-block",
                                               req_label("SD Post Offset"),
                                               numericInput("mx_post_offset_sd", label = NULL, value = "", width = "100%"))
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Poisson'",
                                           div(class = "input-block",
                                               req_label(HTML("Sample Size Post Offset <small><em>(n)</em></small>")),
                                               numericInput("offset_sample_size_post", label = NULL, value = "", min = 1, step = 1, width = "100%"))
                                         ),
                                         conditionalPanel(
                                           condition = "input.distribution == 'Negative Binomial'",
                                           div(class = "input-block",
                                               req_label(HTML("Variance Post Offset <small><em>(must be &gt; mean; k derived as &mu;&sup2;/(s&sup2;&minus;&mu;))</em></small>")),
                                               numericInput("mx_post_offset_var", label = NULL, value = "", min = 0, step = 0.1, width = "100%"))
                                         )
                                       ),
                                       conditionalPanel(
                                         condition = "input.post_offset_data_type == 'Expert elicited'",
                                         div(style="grid-column:1/-1;background:#fff8e1;border-left:4px solid #f9a825;padding:10px 14px 8px;border-radius:4px;margin:4px 0;",
                                           tags$p(style="font-weight:600;margin-bottom:4px;font-size:0.9em;",
                                                  HTML("&#128101; SHELF Elicitation &mdash; <em>Post Offset</em>")),
                                           tags$p(style="font-size:0.82em;color:#555;margin-bottom:8px;",
                                                  "Enter the expert plausible range as percentiles. A distribution is fitted automatically to these percentiles and the plausible bounds below."),
                                           fluidRow(
                                             column(4, numericInput("post_offset_p_low",  HTML("P_low <small>(e.g. P5 or P25)</small>"),  value=NULL, width="100%")),
                                             column(4, numericInput("post_offset_p50",    HTML("Median <small>(P50)</small>"),             value=NULL, width="100%")),
                                             column(4, numericInput("post_offset_p_high", HTML("P_high <small>(e.g. P95 or P75)</small>"), value=NULL, width="100%"))
                                           ),
                                           fluidRow(
                                             column(6, selectInput("post_offset_ci_level",
                                                                   HTML("Credible interval <small>(% spanned by low–high)</small>"),
                                                                   choices=c("90% (P5–P95)"="0.90","80% (P10–P90)"="0.80","50% (P25–P75)"="0.50"),
                                                                   selected="0.90", width="100%")),
                                             column(6, textAreaInput("post_offset_expert_affiliations","Expert(s) and affiliations:",
                                                                     placeholder="List names & organisations", width="100%", rows=2))
                                           ),
                                           fluidRow(
                                             column(4, numericInput("post_offset_shelf_lower", HTML("Plausible minimum <small>(hard floor, e.g. 0)</small>"), value=0, width="100%")),
                                             column(4, numericInput("post_offset_shelf_upper", HTML("Plausible maximum <small>(optional)</small>"), value=NULL, width="100%")),
                                             column(4, selectInput("post_offset_shelf_dist", HTML("Fitted distribution <small>(override)</small>"),
                                                                   choices=c("Best fitting"="","Normal"="Normal","Log-normal"="Log-normal","Gamma"="Gamma","Beta"="Beta"),
                                                                   selected="", width="100%"))
                                           ),
                                           div(style="margin-top:4px;", uiOutput("post_offset_shelf_derived"))
                                         )
                                       ),
                                       # Pairs that should share a row in 3-col mode
                                       div(class = "input-block conf-level",
                                           req_label("Confidence in Proposed Offset Action", `for` = "selected_confidence"),
                                           selectInput("selected_confidence", label = NULL, choices = confidence_levels$levels, selected = "")
                                       ),
                                       div(class = "input-block conf-justify",
                                           textAreaInput("offset_confidence_justify", "Justify Confidence in Proposed Offset Action:", placeholder = "250 words", "", width = "100%", rows = 3)
                                       ),

                                       div(class = "input-block end-time",
                                           req_label("Time till End (Years)"),
                                           numericInput("time_till_end", label = NULL, value = "", width = "100%")
                                       ),
                                       div(class = "input-block end-time-justify",
                                           textAreaInput("offset_time_till_end_justify", "Justify time till end:", placeholder = "250 words", "", width = "100%", rows = 3)
                                       ),

                                       div(class = "input-block discount-rate",
                                           req_label("Discount Rate (%)"),
                                           numericInput("discount_rate", label = NULL, value = "", width = "100%", step = 0.1)
                                       ),
                                       div(class = "input-block discount-justify",
                                           textAreaInput("offset_discount_rate_justify", "Justify discount rate:", placeholder = "250 words", "", width = "100%", rows = 3)
                                       )
                                   ))
                           ),

                           # __Action buttons + compact summaries -----------------------------------
                           div(style = "text-align: center;",
                               actionButton("calculate", "Run Simulations", class = "btn btn-dark-green")
                           ),
                           tags$br(),
                           div(class = "summaries-row",
                               uiOutput("impact_summary"),
                               uiOutput("offset_summary"),
                               uiOutput("npbv_summary")
                           ),
                           tags$br(),
                           div(style = "text-align: center;",
                               div(style = "text-align: center;", uiOutput("cancel_edit_ui")),
                               actionButton("save_and_reset", "Save to Report & Reset", class = "btn btn-dark-green", style = "margin-left: 10px;", disabled = "disabled")
                           ),
                           tags$br(), tags$br(),
                           conditionalPanel(
                             condition = "output.saved_rows > 0",
                             div(class = "section-header", "Saved Results"),
                             DTOutput("saved_table"),
                             tags$br(),
                             div(style = "text-align: center;",
                                 actionButton("go_to_export", "Proceed to Export Report >", class = "btn btn-dark-green", style = "margin-bottom: 20px;")
                             )
                           )

                           # conditionalPanel(
                           #   condition = "output.saved_rows > 0",
                           #   div(class = "section-header", "Summary Table"),
                           #   DTOutput("summary_table"),
                           #   tags$br(),
                           #   div(style = "text-align: center;",
                           #       actionButton("go_to_export", "Proceed to Export Report >", class = "btn btn-dark-green", style = "margin-bottom: 20px;")
                           #   )
                           # )

                  ),

                  # * Export Report UI ------------------------------------------------------


                  tabPanel("Export Report",
                           div(class = "form-section",
                               tags$br(), tags$br(),
                               downloadButton("download_report_pdf", "Download Summary Report as pdf", class = "btn btn-dark-green"),
                               tags$br(), tags$br(), tags$br(),
                               downloadButton("download_long_report_pdf", "Download Full Report as pdf", class = "btn btn-dark-green"),
                               tags$br(), tags$br(), tags$br(),
                               downloadButton("download_summary_csv", "Download Component Summary as csv", class = "btn btn-dark-green"),
                               tags$br(), tags$br(), tags$br(),
                               downloadButton("download_attribute_csv", "Download Attribute Detail as csv", class = "btn btn-dark-green"),
                               tags$br(), tags$br(), tags$br()
                           )
                  )
      )
  )
)
