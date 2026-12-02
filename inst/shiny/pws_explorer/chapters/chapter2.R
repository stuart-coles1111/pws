# Module 2 — existing distributions + geometric Target Challenge
# Self-contained addition. Dependencies are the same as the existing module:
# shiny, bslib, ggplot2, and the PWS Explorer chapter_page_ui helper.
# The script registers one namespaced browser game handler.

PWS2_GEOM_CSS <- "
.pws2-geom { width:100%; min-width:0; }
.pws2-geom .pws2-row { display:flex; flex-wrap:wrap; gap:9px; align-items:center; margin:9px 0 12px; }
.pws2-geom .pws2-metrics { display:flex; flex-wrap:wrap; gap:12px; margin:14px 0; }
.pws2-geom .pws2-metric { background:#F4F7FA; border:1px solid #E1E9EF; padding:10px 14px; border-radius:10px; min-width:130px; flex:1; }
.pws2-geom .pws2-metric span { display:block; font-size:12px; color:#576B7D; }
.pws2-geom .pws2-metric strong { display:block; font-size:20px; color:#173653; }
.pws2-field { height:320px; border-radius:11px; position:relative; overflow:hidden; background:radial-gradient(circle at 50% 48%,#E6F4F3,#DCECF4 57%,#C9DCE9); border:2px solid #8DAABD; touch-action:manipulation; user-select:none; }
.pws2-field::before { content:\"\"; position:absolute; inset:12px; border:1px dashed #AEC2CF; border-radius:7px; pointer-events:none; }
.pws2-target { position:absolute; width:48px; height:48px; display:none; cursor:pointer; padding:0; border-radius:50%; border:4px solid white; box-shadow:0 5px 16px #324B6570; z-index:4; }
.pws2-target:focus-visible { outline:4px solid #1C739F; outline-offset:3px; }
.pws2-stage { position:absolute; left:5%; top:48%; width:90%; text-align:center; transform:translateY(-50%); pointer-events:none; font-size:17px; color:#46647C; font-weight:600; }
.pws2-note { color:#53677C; font-size:13px; }
.pws2-estimate { margin:12px 0; padding:13px 15px; border-left:4px solid #368775; background:#F0F8F5; border-radius:8px; }
.pws2-estimate p { margin:5px 0 0; }
.pws2-bootstrap { margin:12px 0 18px; padding:16px; width:100%; min-width:0; height:auto; max-height:none; overflow:visible; background:#F8FAFC; border:1px solid #D7E2EA; border-radius:12px; }
.pws2-bootstrap h5 { margin:0 0 12px; font-weight:700; color:#2c3e50; }
.pws2-bootstrap .shiny-plot-output { width:100% !important; max-width:100%; }
"

PWS2_GEOM_JS <- "
(function() {
  if (window.__pws2GeomInstalled) return;
  window.__pws2GeomInstalled = true;
  var active = {};
  var hue = [
    [\"#D65754\", \"#F8C857\"], [\"#3D7EAC\", \"#E6C157\"],
    [\"#9062B0\", \"#F1C46B\"], [\"#238E7B\", \"#ECD35E\"],
    [\"#C9683E\", \"#F6CB62\"], [\"#6C78AD\", \"#F1C969\"]
  ];
  function colourGradient(i) {
    var pair = hue[(i + hue.length) % hue.length];
    return \"radial-gradient(circle, \" + pair[1] + \" 0 20%, \" + pair[0] +
      \" 21% 40%, #F7F1DC 41% 60%, \" + pair[0] + \" 61% 100%)\";
  }
  function finishGame(m, success) {
    var a = active[m.field_id];
    if (!a || a.token !== m.token) return;
    if (a.timer) clearTimeout(a.timer);
    if (a.cooldown) clearTimeout(a.cooldown);
    a.target.style.display = \"none\";
    a.target.onclick = null;
    a.status.textContent = success ?
      (\"Success after \" + a.attempts + (a.attempts === 1 ? \" attempt\" : \" attempts\")) :
      \"Round cancelled — no score recorded\";
    delete active[m.field_id];
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue(m.result_id,
        {attempts:a.attempts, completed:!!success, token:a.token, nonce:Math.random()},
        {priority:\"event\"});
    }
  }
  function start(m) {
    var field=document.getElementById(m.field_id);
    var target=document.getElementById(m.target_id);
    var status=document.getElementById(m.status_id);
    if (!field || !target || !status || active[m.field_id]) return;
    var a={target:target,status:status,attempts:0,timer:null,cooldown:null,
           token:m.token,resolved:false, visible:false};
    active[m.field_id]=a;
    var width=Math.max(24, Number(m.target_px)||48);
    var ms=Math.max(160,Number(m.duration_ms)||750);
    target.style.width=width+\"px\";
    target.style.height=width+\"px\";
    target.style.background=colourGradient(Number(m.colour_index)||0);
    function next() {
      if (!active[m.field_id] || active[m.field_id].token!==m.token) return;
      a.attempts++;
      a.resolved=false;
      var margin=12;
      var right=Math.max(margin,field.clientWidth-width-margin);
      var bottom=Math.max(margin,field.clientHeight-width-margin);
      target.style.left=(margin+Math.random()*Math.max(0,right-margin))+\"px\";
      target.style.top=(margin+Math.random()*Math.max(0,bottom-margin))+\"px\";
      target.style.display=\"block\";
      status.textContent=\"Attempt \" + a.attempts;
      a.timer=setTimeout(function(){shot(false);},ms);
    }
    function shot(hit) {
      if (a.resolved || !active[m.field_id]) return;
      a.resolved=true;
      if (a.timer) clearTimeout(a.timer);
      if (hit) {
        // A successful hit changes the target colour before it disappears.
        target.style.background=colourGradient((Number(m.colour_index)||0)+1);
        status.textContent=\"Hit! \" + a.attempts + (a.attempts===1 ? \" attempt\" : \" attempts\");
        a.cooldown=setTimeout(function(){finishGame(m,true);},320);
      } else {
        target.style.display=\"none\";
        status.textContent=\"Miss — \" + a.attempts + (a.attempts===1 ? \" attempt\" : \" attempts\") + \" so far\";
        a.cooldown=setTimeout(next,180);
      }
    }
    target.onclick=function(e){e.preventDefault();shot(true);};
    next();
  }
  function cancel(m) {
    if (!active[m.field_id]) return;
    var a=active[m.field_id];
    finishGame({field_id:m.field_id,result_id:m.result_id,token:a.token},false);
  }
  function controlButtons(m) {
    var practice=document.getElementById(m.practice_id);
    var start=document.getElementById(m.start_id);
    var cancelBtn=document.getElementById(m.cancel_id);
    var estimateBtn=document.getElementById(m.estimate_id);
    var bootstrapBtn=document.getElementById(m.bootstrap_id);
    var playField=document.getElementById(m.field_id);
    // Hide the play field after the final recorded round so the estimate,
    // bootstrap results and scores can be seen without the empty field.
    // Keep the node mounted for a fresh experiment after Restart.
    if (playField) playField.style.display = (m.n >= m.max && !m.busy) ? \"none\" : \"\";
    if (practice) practice.style.display = (!m.busy && m.n===0) ? \"\" : \"none\";
    if (start) {
      start.style.display = (!m.busy && m.n<m.max) ? \"\" : \"none\";
      start.textContent = \"Play round \" + (m.n + 1);
    }
    if (cancelBtn) cancelBtn.style.display = m.busy ? \"\" : \"none\";
    if (estimateBtn) estimateBtn.style.display = (!m.busy && m.n===m.max && !m.estimated) ? \"\" : \"none\";
    if (bootstrapBtn) bootstrapBtn.style.display = (!m.busy && m.estimated && m.show_bootstrap) ? \"\" : \"none\";
  }
  function lockSettings(m) {
    var wrapper=document.getElementById(m.settings_id);
    if (!wrapper) return;
    var controls=wrapper.querySelectorAll(\"select,input\");
    controls.forEach(function(el){
      el.disabled=!!m.locked;
      if (el.selectize) {
        if (m.locked) el.selectize.disable(); else el.selectize.enable();
      }
    });
  }
  function reset(m) {
    var a=active[m.field_id];
    if (a) cancel({field_id:m.field_id,result_id:m.result_id});
    var t=document.getElementById(m.target_id);
    var s=document.getElementById(m.status_id);
    var playField=document.getElementById(m.field_id);
    if (t) t.style.display=\"none\";
    if (playField) playField.style.display=\"\";
    if (s) s.textContent=\"Choose Practice or Start recorded round\";
  }
  function install() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) {
      setTimeout(install,100); return;
    }
    Shiny.addCustomMessageHandler(\"pws2_geom_start\",start);
    Shiny.addCustomMessageHandler(\"pws2_geom_cancel\",cancel);
    Shiny.addCustomMessageHandler(\"pws2_geom_reset\",reset);
    Shiny.addCustomMessageHandler(\"pws2_geom_lock\",lockSettings);
    Shiny.addCustomMessageHandler(\"pws2_geom_buttons\",controlButtons);
  }
  install();
})();
"

# =========================================================
# Chapter 2 UI
# =========================================================

chapter2_ui <- function(id){

    ns <- NS(id)

    sidebar_controls <- sidebar(

        h4("Understanding Probability Distributions"),

        p("Explore the Binomial, Poisson, Geometric and Normal distributions"),

        hr(),

        # -----------------------------------------------------
        # DISTRIBUTION SELECTOR
        # -----------------------------------------------------

        selectInput(
            ns("dist"),
            "Distribution",
            choices = c("Binomial", "Poisson", "Geometric", "Normal")
        ),

        hr(),

        # =====================================================
        # BINOMIAL
        # =====================================================

        conditionalPanel(
            condition = sprintf("input['%s'] == 'Binomial'", ns("dist")),

            sliderInput(ns("n"), "m (trials)", min = 1, max = 100, value = 10, step = 1),
            sliderInput(ns("p"), "p (success probability)", min = 0, max = 1, value = 0.5, step = 0.01),
            sliderInput(
                ns("x_bin"),
                "x (successes)",
                min = 0,
                max = 10,  # initial value, updated reactively
                value = 5,
                step = 1
            ),
            checkboxInput(
                ns("show_binomial_normal"),
                "Overlay Normal approximation",
                FALSE
            )
            ),

        # =====================================================
        # POISSON
        # =====================================================

        conditionalPanel(
            condition = sprintf("input['%s'] == 'Poisson'", ns("dist")),

            sliderInput(
                ns("lambda"),
                "λ (rate)",
                min = 0,
                max = 50,  # initial value, updated reactively
                value = 10,
                step = 0.1
            ),
            sliderInput(
                ns("x_pois"),
                "x (events)",
                min = 0,
                max = 25,  # initial value, updated reactively
                value = 10,
                step = 1
            ),
            checkboxInput(
                ns("show_poisson_normal"),
                "Overlay Normal approximation",
                FALSE
            )
        ),

        # =====================================================
        # GEOMETRIC: probability exploration or Target Challenge
        # =====================================================
        conditionalPanel(
            condition = sprintf("input['%s'] == 'Geometric'", ns("dist")),
            radioButtons(
                ns("geom_view"), "Explore",
                choices = c("Geometric distribution" = "distribution",
                            "Play Target Challenge" = "game"),
                selected = "distribution"
            ),
            conditionalPanel(
                condition = sprintf("input['%s'] == 'distribution'", ns("geom_view")),
                sliderInput(ns("geom_p"), "p (probability of a hit)",
                            min = 0.05, max = 1, value = 0.3, step = 0.05),
                sliderInput(ns("geom_x"), "x (attempts until first hit)",
                            min = 1, max = 30, value = 3, step = 1)
            ),
            conditionalPanel(
                condition = sprintf("input['%s'] == 'game'", ns("geom_view")),
                tags$div(
                    id = ns("geom_settings_wrap"),
                    numericInput(ns("geom_nrounds"), "Number of recorded rounds",
                                 value = 10, min = 5, max = 40, step = 1),
                    selectInput(ns("geom_difficulty"), "Difficulty",
                                choices = c("Easy" = "easy",
                                            "Standard" = "standard",
                                            "Hard" = "hard"),
                                selected = "standard")
                ),
                uiOutput(ns("geom_settings_status")),
                hr(),
                checkboxInput(ns("geom_show_bootstrap"),
                              "Show bootstrap inference (Appendix B)", FALSE),
                conditionalPanel(
                    condition = sprintf("input['%s'] == true", ns("geom_show_bootstrap")),
                    numericInput(ns("geom_B"), "Bootstrap samples",
                                 value = 5000, min = 500, max = 20000, step = 500)
                ),
                hr(),
                actionButton(ns("geom_reset"), "Restart experiment",
                             class = "btn-danger",
                             style = "background-color:#C96B68;border-color:#C96B68;")
            )
        ),

        # =====================================================
        # NORMAL
        # =====================================================

        conditionalPanel(
            condition = sprintf("input['%s'] == 'Normal'", ns("dist")),

            sliderInput(
                ns("mean"),
                "μ (mean)",
                min = -20,
                max = 20,
                value = 1,
                step = 0.1
            ),

            sliderInput(
                ns("sd"),
                "σ (standard deviation)",
                min = 0.1,
                max = 10,
                value = 3,
                step = 0.1
            ),

            sliderInput(
                ns("interval"),
                "Interval for X",
                min = -10,
                max = 10,
                value = c(-1, 2),
                step = 0.1
            )
        )
    )

    # =========================================================
    # OVERVIEW PANEL
    # =========================================================
    overview_panel <- div(

        card(

            style = "
        border-radius: 16px;
        border: none;
        box-shadow: 4px 12px 12px rgba(0,0,0,0.08);
        padding: 10px;
    ",

            card_header(
                div(
                    "🌗 Exploring Probability Distributions",
                    style = "
                font-size: 1.4rem;
                font-weight: 700;
                color: #2c3e50;
            "
                )
            ),

            p(
                strong("Main idea: "),
                "This module extends the statistical toolkit by allowing exploration of, ",
                "and calculation from, the standard probability distributions introduced ",
                "in *Playing With Statistics*."
            ),

            hr(),

            h5("The available distributions"),

            tags$ul(

                tags$li(
                    strong("Binomial distribution: "),
                    "the number of successes in a fixed number of independent trials, ",
                    "where each trial has the same probability of success."
                ),

                tags$li(
                    strong("Poisson distribution: "),
                    "the number of events occurring in a fixed interval of time or space."
                ),

                tags$li(
                    strong("Geometric distribution: "),
                    "the number of independent attempts needed to achieve the first success, ",
                    "when each attempt has the same success probability."
                ),
                tags$li(
                    strong("Normal distribution: "),
                    "a continuous distribution used to model measurements that vary around ",
                    "an average value."
                )

            ),

            p(
                "Each of these distributions is discussed in detail in Chapter 2 ",
                "of *Playing With Statistics*."
            ),

            hr(),

            h5("Your options"),

            p(
                "You choose the distribution you wish to explore. Depending on your choice, ",
                "you then select the relevant distribution parameters:"
            ),

            tags$ul(

                tags$li(
                    strong("Binomial distribution: "),
                    "m, the number of trials; p, the probability of success in each trial."
                ),

                tags$li(
                    strong("Poisson distribution: "),
                    "λ, the average rate of events over the fixed time interval."
                ),

                tags$li(
                    strong("Geometric distribution: "),
                    "p, the probability of success; x, the number of attempts until the first success."
                ),
                tags$li(
                    strong("Normal distribution: "),
                    "μ, the mean; σ, the standard deviation."
                )

            ),

            p(
                "For the Binomial, Poisson and Geometric distributions, you choose a particular value ",
                "of x and calculate its probability. For the Normal distribution, you specify ",
                "an interval [a,b] and calculate the probability that X lies within that range."
            ),

            p(
                "For the Binomial and Poisson distributions, you can optionally overlay a ",
                "Normal approximation with the same mean and standard deviation. This allows ",
                "you to investigate when a continuous model provides a good approximation ",
                "to a discrete distribution."
            ),

            hr(),

            h5("Exploring the distributions"),

            p(
                "The module can be used as a simple probability calculator. Choose a ",
                "distribution, select its parameters, and calculate probabilities for ",
                "particular values or intervals."
            ),

            p(
                "It can also be used for experimentation. Adjust the parameters and ",
                "observe how the shape and spread of each distribution change."
            ),

            tags$ul(

                tags$li(
                    "Adjust the parameters and observe how the distribution changes."
                ),

                tags$li(
                    "For Binomial and Poisson distributions, try overlaying a Normal ",
                    "distribution and compare the shapes."
                )

            ),

            hr(),

            h5("Target Challenge: a geometric example"),
            p(
                "Choose Geometric, then Play Target Challenge. In each round, a target appears ",
                "repeatedly until you hit it. Record the number of attempts needed for the first hit. ",
                "A missed target counts as an attempt, whether or not you clicked. "
            ),
            p(
                "Choose the number of rounds and difficulty before playing; practise if you wish, ",
                "then record the selected number of rounds. After the final round, press ",
                "Calculate estimate to obtain the sample mean. The target changes colour after ",
                "every success. Both settings remain fixed during the recorded experiment. ",
                "The game is an illustration of the geometric model, ",
                "but a player's hit probability may change with experience or fatigue."
            ),
            p(
                "The distribution explorer lets you choose a hypothetical value of p. ",
                "This is separate from the game: a player's success probability is not known in advance."
            ),
            h5("Optional inference (Appendix B)"),
            p(
                "After completing the recorded rounds and calculating the estimate, ",
                "tick 'Show bootstrap inference' to compare parametric and nonparametric ",
                "bootstrap procedures. ",
                "The parametric method generates new counts from a fitted geometric distribution. ",
                "The nonparametric method resamples whole round scores. Both report bootstrap ",
                "standard errors and 95% basic bootstrap confidence intervals. At small sample sizes ",
                "the intervals can be unreliable, particularly when scores are skewed."
            ),
            p(
                "If one round has an unusually large score, the nonparametric bootstrap ",
                "distribution may have several peaks because that score can appear ",
                "different numbers of times in a resampled dataset. A basic bootstrap confidence ",
                "interval may even extend below 1, although the expected number of attempts ",
                "cannot be less than 1."
            ),
            hr(),

            div(

                style = "
            background-color: #f8f9fa;
            border-left: 5px solid #7B9ACC;
            padding: 12px;
            border-radius: 8px;
        ",

                h5("Questions to investigate"),

                tags$ul(

                    tags$li(
                        "How does increasing the probability of success affect the shape ",
                        "of the Binomial distribution?"
                    ),

                    tags$li(
                        "How does changing the event rate affect the shape of the ",
                        "Poisson distribution?"
                    ),

                    tags$li(
                        "How do the mean and standard deviation affect a Normal distribution?"
                    ),

                    tags$li(
                        "In which situations does the Normal distribution provide a ",
                        "reasonable approximation to the Binomial or Poisson distributions?"
                    ),
                    tags$li(
                        "How does the geometric distribution change as p increases? ",
                        "Do recorded Target Challenge scores look consistent with a fixed p?"
                    )

                )
            )
        )
    )

    # =========================================================
    # CODE PANEL
    # =========================================================

    code_panel <- card(

        card_header("R code"),

        tags$pre(
            textOutput(ns("code"))
        )
    )

    # =====================================================
    # RESULTS PANEL
    # =====================================================

    results_panel <- tagList(
        conditionalPanel(
            condition = sprintf(
                "input['%s'] != 'Geometric' || input['%s'] == 'distribution'",
                ns("dist"), ns("geom_view")
            ),
            card(
                card_header("Distribution plot"),
                plotOutput(ns("plot"), height = 350)
            ),
            br(),
            card(
                card_header("Result"),
                div(style = "font-size:1.35rem;font-weight:600;color:#2c3e50;padding:4px 0;",
                    textOutput(ns("result")))
            )
        ),
        conditionalPanel(
            condition = sprintf(
                "input['%s'] == 'Geometric' && input['%s'] == 'game'",
                ns("dist"), ns("geom_view")
            ),
            card(
                style="height:auto;max-height:none;overflow:visible;",
                card_header("Target Challenge — attempts until the first hit"),
                tags$div(class="pws2-geom",
                    bslib::accordion(
                        open=FALSE,
                        bslib::accordion_panel(
                            "📖 Game rules",
                            tags$ol(
                                tags$li("Choose the number of recorded rounds and the difficulty in the sidebar before starting."),
                                tags$li("You may practise before recording scores. Practice rounds are not counted."),
                                tags$li("Start a recorded round. A target appears briefly. Click it before it disappears to score a hit."),
                                tags$li("Each appearance counts as one attempt, whether you hit or miss. The round ends at the first successful hit."),
                                tags$li("Complete all the recorded rounds, then press Calculate estimate. The settings cannot be changed during the experiment."),
                                tags$li("To try different settings, select Restart experiment. Bootstrap inference is an optional extension.")
                            )
                        )
                    ),
                    tags$div(class="pws2-row",
                        actionButton(ns("geom_practice"),"Practice",class="btn-default"),
                        actionButton(ns("geom_start"),"Play round 1",class="btn-primary"),
                        actionButton(ns("geom_cancel"),"Stop round",class="btn-default",style="display:none;"),
                        actionButton(ns("geom_estimate"),"Calculate estimate",class="btn-primary",
                                     style="display:none;background:#368775;border-color:#368775;"),
                        uiOutput(ns("geom_controls_note"))
                    ),
                    uiOutput(ns("geom_estimate_ui")),
                    # Keep inference near the estimate, rather than below the
                    # game, score table and score plot, where it could be clipped
                    # by a fixed-height parent layout in the PWS Explorer.
                    conditionalPanel(
                        condition=sprintf("input['%s'] == true", ns("geom_show_bootstrap")),
                        tags$div(class="pws2-bootstrap",
                            tags$h5("Bootstrap inference (Appendix B)"),
                            uiOutput(ns("geom_bootstrap_controls")),
                            actionButton(ns("geom_bootstrap"), "Calculate bootstrap estimates",
                                class="btn-primary",
                                style="display:none;background:#9B72B0;border-color:#9B72B0;"),
                            uiOutput(ns("geom_bootstrap_results_ui"))
                        )
                    ),
                    tags$div(class="pws2-field", id=ns("geom_field"),
                        tags$button(id=ns("geom_target"), type="button",
                                    class="pws2-target", `aria-label`="Hit the target"),
                        tags$div(class="pws2-stage", id=ns("geom_status"),
                                 `aria-live`="polite", "Choose Practice or Start recorded round")
                    ),
                    uiOutput(ns("geom_metrics")),
                    uiOutput(ns("geom_scores_ui"))
                )
            )
        )
    )

    # Define a local Learn panel: the supplied Module 2 code refers to
    # learn_panel without declaring it inside chapter2_ui().
    learn_panel <- card(
        card_header("Further investigation"),
        tags$ul(
            tags$li("Vary p in the Geometric distribution. How does the probability of an early success change?"),
            tags$li("Choose a number of rounds and a difficulty, practise if you wish, then complete all recorded rounds."),
            tags$li("Do attempts per success decrease as you gain experience?"),
            tags$li("Optionally show bootstrap inference. Compare the two distributions and their confidence intervals."),
            tags$li("How might an unusually large score affect the nonparametric bootstrap distribution?")
        )
    )

    # =========================================================
    # BUILD PAGE
    # =========================================================

    tagList(
        tags$head(
            tags$style(HTML(PWS2_GEOM_CSS)),
            tags$script(HTML(PWS2_GEOM_JS))
        ),
    chapter_page_ui(
        id = id,
        title = "🌗 Module 2: Probability",
        sidebar = sidebar_controls,
        overview = overview_panel,
        code = code_panel,
        results = results_panel,
        learn = learn_panel
        )
    )
}

# =========================================================
# Chapter 2 SERVER
# =========================================================


chapter2_server <- function(id){

    moduleServer(id, function(input, output, session){

        # =====================================================
        # helper
        # =====================================================

        fmt <- function(x){
            sprintf("%.3f", round(x, 3))
        }

        # =====================================================
        # Target Challenge state (separate from distribution inputs)
        # =====================================================
        ns <- session$ns
        game <- reactiveValues(scores=integer(), busy=FALSE,
                               practice_note="", estimate=NULL, bootstrap=NULL,
                               config=NULL, active=NULL)
        max_rounds <- 40L
        min_rounds <- 5L
        difficulty_choices <- list(
            easy=list(label="Easy", target_px=60L, duration_ms=960L),
            standard=list(label="Standard", target_px=56L, duration_ms=890L),
            hard=list(label="Hard", target_px=52L, duration_ms=820L)
        )
        proposed_settings <- function() {
            key <- input$geom_difficulty
            if (is.null(key) || !(key %in% names(difficulty_choices))) key <- "standard"
            n <- suppressWarnings(as.integer(input$geom_nrounds))
            if (length(n)!=1L || is.na(n)) n <- 10L
            n <- max(min_rounds, min(max_rounds, n))
            c(list(key=key, n_rounds=n), difficulty_choices[[key]])
        }
        current_settings <- function() {
            if (!is.null(game$config)) game$config else proposed_settings()
        }
        target_rounds <- function() current_settings()$n_rounds
        observe({
            session$sendCustomMessage("pws2_geom_lock", list(
                settings_id=ns("geom_settings_wrap"),
                locked=isTRUE(game$busy) || !is.null(game$config)
            ))
        })
        output$geom_settings_status <- renderUI({
            cfg <- current_settings()
            if (!is.null(game$config))
                tags$p(class="pws2-note", sprintf(
                    "%d rounds; %s difficulty. Settings fixed until Restart experiment.",
                    cfg$n_rounds, cfg$label))
            else
                tags$p(class="pws2-note", sprintf(
                    "%d rounds; %s: %d px target, %.2f seconds per attempt.",
                    cfg$n_rounds, cfg$label, cfg$target_px, cfg$duration_ms/1000))
        })
        # These buttons stay mounted in the DOM: recreating actionButtons
        # between rounds can reset their counts and lose later clicks.
        output$geom_controls_note <- renderUI({
            tags$span(class="pws2-note",game$practice_note)
        })
        observe({
            session$sendCustomMessage("pws2_geom_buttons", list(
                field_id=ns("geom_field"),
                practice_id=ns("geom_practice"),
                start_id=ns("geom_start"),
                cancel_id=ns("geom_cancel"),
                estimate_id=ns("geom_estimate"),
                bootstrap_id=ns("geom_bootstrap"),
                busy=isTRUE(game$busy), n=length(game$scores),
                max=target_rounds(), estimated=!is.null(game$estimate),
                show_bootstrap=isTRUE(input$geom_show_bootstrap)
            ))
        })
        begin_round <- function(practice) {
            if (isTRUE(game$busy)) return(invisible(NULL))
            if (length(game$scores)>=target_rounds()) return(invisible(NULL))
            if (practice && !is.null(game$config)) return(invisible(NULL))
            if (!identical(input$dist,"Geometric") || !identical(input$geom_view,"game"))
                return(invisible(NULL))
            if (!practice && is.null(game$config)) game$config <- proposed_settings()
            cfg <- current_settings()
            token <- sprintf("%s-%s",as.integer(Sys.time()),sample.int(1e8,1))
            game$active <- list(practice=isTRUE(practice),token=token)
            game$busy <- TRUE
            session$sendCustomMessage("pws2_geom_start", list(
                field_id=ns("geom_field"), target_id=ns("geom_target"),
                status_id=ns("geom_status"), result_id=ns("geom_round_result"),
                token=token, target_px=cfg$target_px,
                duration_ms=cfg$duration_ms,colour_index=length(game$scores)
            ))
        }
        observeEvent(input$geom_practice, {begin_round(TRUE)})
        observeEvent(input$geom_start, {begin_round(FALSE)})
        observeEvent(input$geom_cancel, {
            if (!isTRUE(game$busy)) return(invisible(NULL))
            session$sendCustomMessage("pws2_geom_cancel", list(
                field_id=ns("geom_field"),result_id=ns("geom_round_result")))
        })
        observeEvent(list(input$dist,input$geom_view), {
            if (isTRUE(game$busy) &&
                (!identical(input$dist,"Geometric") || !identical(input$geom_view,"game"))) {
                session$sendCustomMessage("pws2_geom_cancel", list(
                    field_id=ns("geom_field"),result_id=ns("geom_round_result")))
            }
        }, ignoreInit=TRUE)
        observeEvent(input$geom_round_result, {
            a <- game$active
            if (is.null(a) || !isTRUE(game$busy)) return(invisible(NULL))
            r <- input$geom_round_result
            if (is.null(r$token) || !identical(r$token,a$token)) return(invisible(NULL))
            count <- suppressWarnings(as.integer(r$attempts))
            done <- isTRUE(r$completed) && length(count)==1L && !is.na(count) && count>=1L
            game$busy <- FALSE
            game$active <- NULL
            if (!done) {
                game$practice_note <- "Round cancelled; no score recorded."
            } else if (a$practice) {
                game$practice_note <- sprintf("Practice: %d attempt%s (not recorded).",
                    count,if (count==1L) "" else "s")
            } else {
                game$scores <- c(game$scores,count)
                game$estimate <- NULL
                game$bootstrap <- NULL
                game$practice_note <- ""
            }
        })
        observeEvent(input$geom_reset, {
            if (isTRUE(game$busy)) return(invisible(NULL))
            game$scores <- integer()
            game$active <- NULL
            game$config <- NULL
            game$estimate <- NULL
            game$bootstrap <- NULL
            game$practice_note <- ""
            session$sendCustomMessage("pws2_geom_reset", list(
                field_id=ns("geom_field"),target_id=ns("geom_target"),
                status_id=ns("geom_status"),result_id=ns("geom_round_result")))
        })
        output$geom_metrics <- renderUI({
            n <- length(game$scores)
            tags$div(class="pws2-metrics",
                tags$div(class="pws2-metric", tags$span("Recorded rounds"),
                         tags$strong(sprintf("%d / %d",n,target_rounds())))
            )
        })
        observeEvent(input$geom_estimate, {
            if (isTRUE(game$busy) || length(game$scores)!=target_rounds() ||
                is.null(game$config) || !is.null(game$estimate))
                return(invisible(NULL))
            theta_hat <- mean(game$scores)
            game$estimate <- list(theta_hat=theta_hat, p_hat=1/theta_hat)
            game$bootstrap <- NULL
        })
        output$geom_estimate_ui <- renderUI({
            est <- game$estimate
            if (is.null(est)) return(NULL)
            tags$div(class="pws2-estimate",
                tags$strong("Estimate from the completed experiment"),
                tags$p(sprintf("Mean attempts per successful hit: %.2f", est$theta_hat)),
                tags$p(sprintf("Estimated probability of a hit per attempt: %.3f", est$p_hat))
            )
        })
        output$geom_scores_ui <- renderUI({
            if (!length(game$scores)) return(NULL)
            tagList(
                tags$h5("Recorded attempts per hit"),
                tableOutput(ns("geom_scores_table")),
                if(length(game$scores)>=3L) plotOutput(ns("geom_scores_plot"),height="190px")
            )
        })
        output$geom_scores_table <- renderTable({
            if (!length(game$scores)) return(NULL)
            data.frame(Round=seq_along(game$scores),
                       Attempts=game$scores,check.names=FALSE)
        }, striped=TRUE, spacing="xs", width="60%")
        output$geom_scores_plot <- renderPlot({
            req(length(game$scores)>=3L)
            d <- data.frame(round=seq_along(game$scores),attempts=game$scores)
            ggplot(d,aes(round,attempts)) +
                geom_line(colour="#6485A2",linewidth=0.6) +
                geom_point(colour="#23638E",size=2.3) +
                scale_x_continuous(breaks=seq_len(nrow(d))) +
                scale_y_continuous(breaks=function(rng) pretty(c(1,rng),n=5)) +
                labs(x="Recorded round", y="Attempts until hit") +
                theme_minimal(base_size=11) +
                theme(panel.grid.minor=element_blank())
        })
        output$geom_bootstrap_controls <- renderUI({
            if (is.null(game$estimate))
                return(tags$p(class="pws2-note",
                    "Complete all recorded rounds and press Calculate estimate before running the bootstrap."))
            NULL
        })
        observeEvent(input$geom_bootstrap, {
            if (!isTRUE(input$geom_show_bootstrap)) return(invisible(NULL))
            scores <- isolate(game$scores)
            est <- isolate(game$estimate)
            if (is.null(est) || length(scores)!=target_rounds()) return(invisible(NULL))
            n <- length(scores)
            theta_hat <- est$theta_hat
            p_hat <- est$p_hat
            B <- suppressWarnings(as.integer(isolate(input$geom_B)))
            if (length(B)!=1L || is.na(B)) B <- 5000L
            B <- max(500L,min(20000L,B))
            seed <- sample.int(.Machine$integer.max,1L)
            set.seed(seed)
            param <- rowMeans(matrix(rgeom(B*n,prob=p_hat)+1L,nrow=B))
            nonpar <- rowMeans(matrix(sample(scores,B*n,replace=TRUE),nrow=B))
            basic <- function(v) {
                errors <- v-theta_hat
                theta_hat - rev(unname(quantile(errors,c(0.025,0.975))))
            }
            game$bootstrap <- list(n=n,theta_hat=theta_hat,p_hat=p_hat,B=B,seed=seed,
                param=param,nonpar=nonpar,param_ci=basic(param),
                nonpar_ci=basic(nonpar),param_se=sd(param),nonpar_se=sd(nonpar))
        })
        output$geom_bootstrap_results_ui <- renderUI({
            b <- game$bootstrap
            if (is.null(b)) return(NULL)
            tagList(
                tags$p(class="pws2-note",
                    sprintf("%s bootstrap samples per method",format(b$B,big.mark=","))),
                plotOutput(ns("geom_bootstrap_plot"),height="330px"),
                tableOutput(ns("geom_bootstrap_table")),
                if (any(c(b$param_ci,b$nonpar_ci)<1))
                    tags$p(class="pws2-note",
                           "A confidence limit is below 1; see Overview for an explanation.")
            )
        })
        output$geom_bootstrap_plot <- renderPlot({
            b <- game$bootstrap
            req(b)
            d <- data.frame(
                estimate=c(b$param,b$nonpar),
                method=factor(rep(c("Parametric (geometric)","Nonparametric (rounds)"),each=b$B),
                              levels=c("Parametric (geometric)","Nonparametric (rounds)"))
            )
            ggplot(d,aes(x=estimate)) +
                geom_histogram(binwidth=1/b$n,boundary=0,
                               fill="#5983AB",colour="white",linewidth=0.15) +
                geom_vline(xintercept=b$theta_hat,colour="#BA695B",
                           linewidth=0.7,linetype="dashed") +
                facet_wrap(~method,ncol=2,scales="fixed") +
                labs(x="Bootstrap mean: attempts per hit",y="Frequency") +
                theme_minimal(base_size=12) +
                theme(panel.grid.minor=element_blank(),
                    strip.text=element_text(face="bold"))
        })
        output$geom_bootstrap_table <- renderTable({
            b <- game$bootstrap
            req(b)
            data.frame(
                Method=c("Parametric (geometric)","Nonparametric (rounds)"),
                `Estimated SE`=sprintf("%.3f",c(b$param_se,b$nonpar_se)),
                `95% basic bootstrap CI`=c(sprintf("[%.2f, %.2f]",b$param_ci[1],b$param_ci[2]),
                                            sprintf("[%.2f, %.2f]",b$nonpar_ci[1],b$nonpar_ci[2])),
                check.names=FALSE
            )
        },striped=TRUE,spacing="m")

        integer_breaks <- function(n = 8) {
            function(x) {
                rng <- range(x, finite = TRUE)
                step <- max(1, ceiling(diff(rng) / n))

                seq(
                    ceiling(rng[1] / step) * step,
                    floor(rng[2] / step) * step,
                    by = step
                )
            }
        }

        bounds <- reactive({
            req(input$interval)

            list(
                a = input$interval[1],
                b = input$interval[2]
            )
        })

        # =====================================================
        # main result
        # =====================================================

        result <- reactive({

            switch(

                input$dist,

                "Binomial" = dbinom(
                    input$x_bin,
                    input$n,
                    input$p
                ),

                "Poisson" = {
                    req(input$lambda > 0)

                    dpois(
                        input$x_pois,
                        input$lambda
                    )
                },

                "Geometric" = dgeom(input$geom_x - 1L, prob = input$geom_p),

                "Normal" = pnorm(
                    bounds()$b,
                    input$mean,
                    input$sd
                ) -
                    pnorm(
                        bounds()$a,
                        input$mean,
                        input$sd
                    )
            )
        })


        observeEvent(input$n, {
            updateSliderInput(
                session,
                "x_bin",
                min = 0,
                max = input$n,
                value = min(input$x_bin, input$n)
            )
        })



        observeEvent(input$lambda, {

            req(input$lambda > 0)

            upper <- qpois(0.999, input$lambda)

            updateSliderInput(
                session,
                "x_pois",
                min = 0,
                max = upper,
                value = min(input$x_pois, upper)
            )
        })

        observe({

            lower <- floor(input$mean - 4 * input$sd)
            upper <- ceiling(input$mean + 4 * input$sd)

            current <- input$interval

            updateSliderInput(
                session,
                "interval",
                min = lower,
                max = upper,
                value = c(
                    max(current[1], lower),
                    min(current[2], upper)
                )
            )
        })

        observeEvent(input$geom_p, {
            req(input$geom_p>0)
            upper <- min(80L,max(30L,as.integer(qgeom(0.999,input$geom_p))+1L))
            updateSliderInput(session,"geom_x",min=1,max=upper,
                              value=min(input$geom_x,upper))
        })

        # =====================================================
        # CODE OUTPUT
        # =====================================================

        output$code <- renderText({

            switch(

                input$dist,

                "Binomial" = {

                    code <- paste0(
                        "dbinom(",
                        input$x_bin,
                        ", ",
                        input$n,
                        ", ",
                        input$p,
                        ")"
                    )

                    if (isTRUE(input$show_binomial_normal)) {

                        code <- paste(
                            code,
                            "",
                            "# Normal approximation",
                            paste0(
                                "dnorm(x, mean = ",
                                input$n * input$p,
                                ", sd = ",
                                round(
                                    sqrt(
                                        input$n *
                                            input$p *
                                            (1 - input$p)
                                    ),
                                    3
                                ),
                                ")"
                            ),
                            sep = "\n"
                        )
                    }

                    code
                },

                "Poisson" = {

                    code <- paste0(
                        "dpois(",
                        input$x_pois,
                        ", ",
                        input$lambda,
                        ")"
                    )

                    if (isTRUE(input$show_poisson_normal)) {

                        code <- paste(
                            code,
                            "",
                            "# Normal approximation",
                            paste0(
                                "dnorm(x, mean = ",
                                input$lambda,
                                ", sd = ",
                                round(
                                    sqrt(input$lambda),
                                    3
                                ),
                                ")"
                            ),
                            sep = "\n"
                        )
                    }

                    code
                },

                "Geometric" = {
                    if (identical(input$geom_view, "game")) {
                        scores <- game$scores
                        if (!length(scores)) {
                            "# Target Challenge: complete recorded rounds to generate R code."
                        } else {
                            code <- c(
                                "# Target Challenge: attempts until the first hit",
                                sprintf("scores <- c(%s)", paste(scores, collapse=", ")),
                                "# Observed round scores:",
                                "scores"
                            )
                            if (is.null(game$estimate)) {
                                code <- c(code,
                                    "# Complete all selected rounds and press Calculate estimate.")
                            } else {
                                code <- c(code,
                                    "# Estimate the mean number of attempts until the first hit.",
                                    "theta_hat <- mean(scores)",
                                    "# Estimate the hit probability under the geometric model.",
                                    "p_hat <- 1 / theta_hat",
                                    "theta_hat", "p_hat")
                                if (isTRUE(input$geom_show_bootstrap)) {
                                    b <- game$bootstrap
                                    B <- if (is.null(b)) as.integer(input$geom_B) else b$B
                                    if (length(B)!=1L || is.na(B)) B <- 5000L
                                    B <- max(500L,min(20000L,B))
                                    s <- if (is.null(b)) 123L else b$seed
                                    code <- c(code, "",
                                        if (is.null(b)) "# Example R code; press Calculate bootstrap estimates to generate the app results." else "# Code to reproduce the app's bootstrap results.",
                                        "# Bootstrap inference (Appendix B)",
                                        "n <- length(scores)",
                                        sprintf("B <- %dL", B),
                                        sprintf("set.seed(%d)", s),
                                        "# rgeom counts failures; +1 includes the successful attempt.",
                                        "parametric <- rowMeans(matrix(rgeom(B * n, p_hat) + 1L, nrow=B))",
                                        "nonparametric <- rowMeans(matrix(sample(scores, B * n, replace=TRUE), nrow=B))",
                                        "basic_ci <- function(v) {",
                                        "  e <- v - theta_hat",
                                        "  theta_hat - rev(unname(quantile(e, c(0.025, 0.975))))",
                                        "}",
                                        "data.frame(method=c('Parametric', 'Nonparametric'),",
                                        "  SE=c(sd(parametric), sd(nonparametric)),",
                                        "  lower=c(basic_ci(parametric)[1], basic_ci(nonparametric)[1]),",
                                        "  upper=c(basic_ci(parametric)[2], basic_ci(nonparametric)[2]))"
                                    )
                                }
                            }
                            paste(code, collapse="\n")
                        }
                    } else {
                        sprintf("# R's dgeom uses failures before first success.\ndgeom(%d - 1, prob = %s)",
                                input$geom_x, input$geom_p)
                    }
                },

                "Normal" = paste0(
                    "pnorm(",
                    bounds()$b,
                    ", ",
                    input$mean,
                    ", ",
                    input$sd,
                    ") - ",
                    "pnorm(",
                    bounds()$a,
                    ", ",
                    input$mean,
                    ", ",
                    input$sd,
                    ")"
                )
            )
        })

        # =====================================================
        # RESULT DISPLAY
        # =====================================================

        output$result <- renderText({

            validate(
                need(
                    !(input$dist == "Poisson" && input$lambda <= 0),
                    "λ must be strictly positive"
                )
            )

            switch(

                input$dist,

                "Binomial" = paste0(
                    "P(X = ",
                    input$x_bin,
                    ") = ",
                    fmt(result())
                ),

                "Poisson" = paste0(
                    "P(X = ",
                    input$x_pois,
                    ") = ",
                    fmt(result())
                ),

                "Geometric" = paste0(
                    "P(X = ", input$geom_x, ") = ", fmt(result())
                ),

                "Normal" = paste0(
                    "P(",
                    input$interval[1],
                    " ≤ X ≤ ",
                    input$interval[2],
                    ") = ",
                    fmt(result())
                )
            )
        })

        # =====================================================
        # PLOT
        # =====================================================

        output$plot <- renderPlot({

            if(input$dist == "Binomial"){

                x <- 0:input$n
                y <- dbinom(x, input$n, input$p)

                p <- ggplot(data.frame(x, y), aes(x, y)) +
                    geom_col(fill = "#7B9ACC") +
                    geom_col(
                        data = data.frame(
                            x = input$x_bin,
                            y = dbinom(
                                input$x_bin,
                                input$n,
                                input$p
                            )
                        ),
                        fill = "#E76F51"
                    ) +
                    scale_x_continuous(
                        breaks = integer_breaks(8),
                        minor_breaks = NULL
                    ) +
                    theme_minimal(base_size = 14) +
                    labs(
                        x = "Number of successes",
                        y = "Probability"
                    )

                if (isTRUE(input$show_binomial_normal)) {

                    mu <- input$n * input$p

                    sigma <- sqrt(
                        input$n *
                            input$p *
                            (1 - input$p)
                    )

                    p <- p +
                        stat_function(
                            fun = dnorm,
                            args = list(
                                mean = mu,
                                sd = sigma
                            ),
                            linewidth = 1.2,
                            colour = "#E76F51"
                        )
                }

                p

            } else if(input$dist == "Poisson"){

                req(input$lambda > 0)

                upper <- qpois(0.999, input$lambda)

                x <- 0:upper
                y <- dpois(x, input$lambda)

                p <- ggplot(data.frame(x, y), aes(x, y)) +
                    geom_col(fill = "#CDB4DB") +
                    geom_col(
                        data = data.frame(
                            x = input$x_pois,
                            y = dpois(
                                input$x_pois,
                                input$lambda
                            )
                        ),
                        fill = "#E76F51"
                    ) +
                    scale_x_continuous(
                        breaks = integer_breaks(8),
                        minor_breaks = NULL
                    ) +
                    theme_minimal(base_size = 14) +
                    labs(
                        x = "Number of events",
                        y = "Probability"
                    )

                if (isTRUE(input$show_poisson_normal)) {

                    p <- p +
                        stat_function(
                            fun = dnorm,
                            args = list(
                                mean = input$lambda,
                                sd = sqrt(input$lambda)
                            ),
                            linewidth = 1.2,
                            colour = "#7B9ACC"
                        )
                }

                p

            } else if (input$dist == "Geometric") {

                p_success <- input$geom_p
                upper <- max(input$geom_x, min(80L, as.integer(qgeom(0.995, p_success)) + 1L))
                x <- seq_len(upper)
                y <- dgeom(x - 1L, prob = p_success)
                ggplot(data.frame(x=x, y=y), aes(x, y)) +
                    geom_col(fill="#7B9ACC") +
                    geom_col(data=data.frame(x=input$geom_x,
                                             y=dgeom(input$geom_x - 1L, p_success)),
                             fill="#E76F51") +
                    scale_x_continuous(breaks=integer_breaks(8), minor_breaks=NULL) +
                    theme_minimal(base_size=14) +
                    labs(x="Attempts until first hit", y="Probability")

            } else {

                x <- seq(
                    input$mean - 4 * input$sd,
                    input$mean + 4 * input$sd,
                    length.out = 300
                )

                y <- dnorm(
                    x,
                    input$mean,
                    input$sd
                )

                df <- data.frame(x, y)

                ggplot(df, aes(x, y)) +
                    geom_line(
                        color = "#7B9ACC",
                        linewidth = 1.2
                    ) +
                    geom_area(
                        data = subset(
                            df,
                            x >= bounds()$a & x <= bounds()$b
                        ),
                        fill = "#CDB4DB",
                        alpha = 0.6
                    ) +
                    theme_minimal(base_size = 14) +
                    labs(
                        x = "x",
                        y = "Density"
                    )
            }
        })
    })
}

