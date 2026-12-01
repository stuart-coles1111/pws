# Appendix B — Target Challenge for PWS Explorer
#
# This module uses the same chapter_page_ui() layout contract as Chapter 5:
#   Overview | Explore | Code | Learn | Activity.
#
# Dependencies: shiny, bslib, ggplot2, and the chapter_page_ui() helper
# already used by the PWS Explorer. No changes to Module 5 or the caller.

appendixB_ui <- function(id) {
  ns <- shiny::NS(id)

  sidebar_controls <- bslib::sidebar(
    width = 270,
    shiny::tags$h5("Target Challenge"),
    shiny::tags$div(id = ns("settings_wrap"),
      shiny::selectInput(
        ns("shots"), "Targets per round",
        choices = c("5" = "5", "10" = "10", "15" = "15", "20" = "20"),
        selected = "10"
      ),
      shiny::selectInput(
        ns("difficulty"), "Difficulty",
        choices = c("Easy" = "easy", "Standard" = "standard", "Hard" = "hard"),
        selected = "standard"
      )
    ),
    shiny::uiOutput(ns("settings_status")),
    shiny::tags$hr(),
    shiny::tags$h5("Bootstrap"),
    shiny::numericInput(ns("B"), "Bootstrap samples", value = 5000,
                        min = 500, max = 20000, step = 500),
    shiny::uiOutput(ns("bootstrap_control")),
    shiny::tags$hr(),
    shiny::actionButton(ns("reset"), "Restart experiment",
                        class = "btn-danger",
                        style = "background-color:#C96B68;border-color:#C96B68;"),
    shiny::tags$p(class = "tg-settings-note",
                  "Settings are fixed once you record a round.")
  )

  overview_panel <- shiny::tags$div(
    bslib::card(
      style = "border-radius:16px;border:none;box-shadow:0 4px 12px rgba(0,0,0,0.08);padding:10px;",
      bslib::card_header(
        shiny::tags$div("Appendix B: Bootstrap methods",
                        style = "font-size:1.4rem;font-weight:700;color:#2c3e50;")
      ),
      shiny::tags$p(shiny::tags$strong(
        "Play Target Challenge to estimate your expected score and compare two methods of bootstrap inference."
      )),
      shiny::tags$h5("1. Practise, then record your scores"),
      shiny::tags$p(
        "Choose the number of targets per round and a difficulty. Each target appears briefly in a random position. ",
        "Try some practice rounds, then record at least five rounds without changing the settings. ",
        "Each round produces one observation: the number of targets hit."
      ),
      shiny::tags$h5("2. Estimate your expected score"),
      shiny::tags$p(
        "The sample mean estimates ", shiny::tags$span("θ", class="tg-theta"),
        ", your expected number of hits in a future round under similar conditions. ",
        "For k targets per round, the fitted hit probability is the sample mean divided by k."
      ),
      shiny::tags$h5("3. Compare bootstrap methods"),
      shiny::tags$p(
        shiny::tags$strong("Parametric bootstrap. "),
        "Assume each round follows a binomial model with the selected number of targets and a common probability of a hit. ",
        "Simulate new rounds using the fitted probability and calculate their mean score."
      ),
      shiny::tags$p(
        shiny::tags$strong("Nonparametric bootstrap. "),
        "Resample complete recorded round scores with replacement, and calculate the mean of each resample. ",
        "The methods need not produce the same bootstrap distribution."
      ),
      shiny::tags$p(
        "Each simulated set of rounds provides a bootstrap estimate. The standard deviation of these estimates ",
        "approximates the standard error of the sample mean. The app also reports 95% ",
        "basic bootstrap confidence intervals."
      ),
      shiny::tags$h5("What assumptions are we making?"),
      shiny::tags$p(
        "The binomial model assumes independent targets with an unchanged probability of success. ",
        "Improvement with practice or deterioration with fatigue may violate this assumption. ",
        "The nonparametric method also needs the recorded rounds to be reasonably comparable. ",
        "With very few rounds, both methods can give unstable intervals."
      ),
      shiny::tags$hr(),
      shiny::tags$h5("Questions to investigate"),
      shiny::tags$ul(
        shiny::tags$li("How different are the parametric and nonparametric standard errors?"),
        shiny::tags$li("How do your confidence intervals change as you collect more rounds?"),
        shiny::tags$li("Do your hit rates improve with practice or fall with fatigue?"),
        shiny::tags$li("How do the results change when you begin a new experiment at a different difficulty?")
      )
    )
  )

  results_panel <- shiny::tags$div(
    bslib::card(
      bslib::card_header("Target Challenge"),
      shiny::tags$div(class = "tg-pws",
        shiny::uiOutput(ns("controls")),
        shiny::tags$div(class = "tg-field", id = ns("field"),
          shiny::tags$button(id = ns("target"), type = "button", class = "tg-target",
                             `aria-label` = "Click the target"),
          shiny::tags$div(id = ns("status"), class = "tg-stage-note", `aria-live` = "polite",
                          "Choose Practice or Start recorded round")
        ),
        shiny::tags$div(style = "margin-top:12px;", shiny::uiOutput(ns("metrics"))),
        shiny::uiOutput(ns("scores_ui")),
        shiny::uiOutput(ns("trend_ui"))
      )
    ),
    shiny::tags$br(),
    shiny::conditionalPanel(
      condition = "output.unlocked", ns = ns,
      bslib::card(
        bslib::card_header("Bootstrap results"),
        shiny::uiOutput(ns("bootstrap_text")),
        shiny::plotOutput(ns("bootstrap_plot"), height = "320px"),
        shiny::tableOutput(ns("bootstrap_table"))
      )
    )
  )

  code_panel <- bslib::card(
    bslib::card_header("Generated R code"),
    shiny::tags$pre(
      style = "background:#F8F9FA;padding:15px;border-radius:10px;font-size:14px;white-space:pre-wrap;",
      shiny::textOutput(ns("generated_code"))
    )
  )

  # These slots retain the shared PWS Explorer page layout; the explanations
  # needed to operate the game live on Overview, not on Explore.
  learn_panel <- bslib::card(
    bslib::card_header("Further investigation"),
    shiny::tags$p("Compare the two bootstrap distributions after five rounds and again after ten or more."),
    shiny::tags$p("The parametric method assumes a binomial model. Look at your hit-rate plot: does it suggest that this is a reasonable model?"),
    shiny::tags$p("Compare the estimated standard errors and basic bootstrap confidence intervals. How sensitive are they to sample size?")
  )
  activity_panel <- bslib::card(
    bslib::card_header("Try another experiment"),
    shiny::tags$p("Restart the experiment and select a different difficulty or number of targets per round. Practise before recording, then collect at least five comparable round scores."),
    shiny::tags$p("Use the Code tab to inspect or reproduce the calculation in R.")
  )

  shiny::tagList(
shiny::tags$head(
      shiny::tags$style(shiny::HTML('
        .tg-pws { width:100%; min-width:0; }
        .tg-head { background:#173653; color:white; padding:24px 28px; border-radius:15px; margin-bottom:18px; }
        .tg-head h2 { margin:0 0 7px; font-size:27px; font-weight:750; }
        .tg-head p { margin:0; color:#d5e7f2; font-size:15px; }
        .tg-panel { background:#fff; border:1px solid #dfe5eb; border-radius:13px; padding:20px; margin-bottom:16px; }
        .tg-panel h3 { margin-top:0; font-size:20px; font-weight:650; }
        .tg-rule { color:#53657a; font-size:14px; line-height:1.55; }

        .tg-play-layout { display:grid; grid-template-columns:245px minmax(0,1fr); align-items:start; gap:18px; }
        .tg-sidebar { background:#f6f9fc; border:1px solid #dfe7ef; border-radius:11px; padding:16px; }
        .tg-sidebar h4 { margin:0 0 14px; font-size:17px; font-weight:700; color:#173653; }
        .tg-sidebar .form-group { margin-bottom:15px; }
        .tg-sidebar label { font-size:13px; font-weight:600; color:#31495f; }
        .tg-settings-note { color:#53677c; font-size:12px; line-height:1.55; margin:9px 0 0; }
        .tg-settings-note strong { color:#273f55; }
        .tg-field-col { min-width:0; }
        .tg-trend-note { color:#53677c; font-size:13px; margin:13px 0 0; }
        .tg-sidebar select:disabled { background:#e9edf1; color:#65778a; cursor:not-allowed; }
        .tg-field { position:relative; border-radius:11px; height:310px; width:100%; overflow:hidden; background:radial-gradient(circle at 50% 48%,#e6f4f3 0%,#dcecf4 57%,#c9dce9 100%); border:2px solid #8daabd; user-select:none; touch-action:manipulation; }
        .tg-field::before { content:""; position:absolute; inset:12px; border:1px dashed #aec2cf; border-radius:7px; pointer-events:none; }
        .tg-target { position:absolute; width:66px; height:66px; border-radius:50%; border:4px solid white; box-shadow:0 5px 16px #324b6570; display:none; cursor:pointer; padding:0; background:radial-gradient(circle, #f8c857 0 19%, #d65754 20% 39%, #f8e9d8 40% 59%, #d65754 60% 100%); z-index:4; }
        .tg-target:focus-visible { outline:4px solid #1c739f; outline-offset:3px; }
        .tg-stage-note { position:absolute; text-align:center; top:48%; left:50%; transform:translate(-50%,-50%); width:90%; font-size:17px; color:#46647c; font-weight:600; pointer-events:none; }
        .tg-row { display:flex; flex-wrap:wrap; gap:10px; align-items:center; }
        .tg-metric { background:#f4f7fa; border:1px solid #e1e9ef; padding:11px 15px; border-radius:10px; min-width:125px; flex:1; }
        .tg-metric span { display:block; font-size:12px; color:#576b7d; }
        .tg-metric strong { display:block; margin-top:4px; font-size:22px; color:#173653; }
        .tg-split { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:14px; }
        .tg-step { background:#f5f8fb; border-radius:11px; border:1px solid #e0e7ed; padding:15px; }
        .tg-step h4 { margin:0 0 7px; font-size:16px; }
        .tg-step p { margin:0; font-size:14px; line-height:1.52; }
        .tg-muted { color:#53677c; font-size:13px; line-height:1.5; }
        .tg-pws .btn-primary { background:#5B8DB8; border-color:#5B8DB8; }
        .tg-pws .btn-primary:hover { background:#4d7da7; border-color:#4d7da7; }
        .tg-pws .table { font-size:14px; }
        @media(max-width:760px) { .tg-play-layout{grid-template-columns:1fr;} .tg-split{grid-template-columns:1fr;} .tg-field{height:275px;} .tg-head{padding:18px;} }
      ')),
      shiny::tags$script(shiny::HTML('
        (function() {
          if (window.__appendixTargetHandlerInstalled) return;
          window.__appendixTargetHandlerInstalled = true;
          var active = {};
          function startGame(m) {
            var field = document.getElementById(m.field_id);
            var target = document.getElementById(m.target_id);
            var status = document.getElementById(m.status_id);
            if (!field || !target || !status || active[m.field_id]) return;
            active[m.field_id] = true;
            var shot = 0, hits = 0, timer = null, cooldown = null, resolved = false;
            var targetSize = Math.max(24, Number(m.target_px) || 50);
            var exposureMs = Math.max(200, Number(m.duration_ms) || 750);
            target.style.width = targetSize + "px";
            target.style.height = targetSize + "px";
            function statusText(t) { status.textContent = t; }
            function finish() {
              target.style.display = "none";
              statusText((m.practice ? "Practice complete: " : "Round complete: ") + hits + " / " + m.shots + " hits");
              delete active[m.field_id];
              if (window.Shiny && Shiny.setInputValue) {
                Shiny.setInputValue(m.result_id, {hits:hits, practice:!!m.practice, nonce:Date.now()+Math.random()}, {priority:"event"});
              }
            }
            function completeShot(isHit) {
              if (resolved) return;
              resolved = true;
              if (timer !== null) clearTimeout(timer);
              if (isHit) hits += 1;
              target.style.display = "none";
              statusText("Target " + shot + "/" + m.shots + " · " + (isHit ? "Hit!" : "Miss") + " · Total: " + hits);
              cooldown = setTimeout(function(){
                if (shot >= m.shots) finish(); else showShot();
              }, 200);
            }
            function showShot() {
              shot += 1;
              resolved = false;
              var margin = 12;
              var maxX = Math.max(margin, field.clientWidth - targetSize - margin);
              var maxY = Math.max(margin, field.clientHeight - targetSize - margin);
              var x = margin + Math.random() * Math.max(0, maxX - margin);
              var y = margin + Math.random() * Math.max(0, maxY - margin);
              target.style.left = x + "px";
              target.style.top = y + "px";
              target.style.display = "block";
              statusText("Target " + shot + "/" + m.shots + " · Hits so far: " + hits);
              timer = setTimeout(function(){completeShot(false);}, exposureMs);
            }
            target.onclick = function(evt) { evt.preventDefault(); completeShot(true); };
            showShot();
          }
          function setSettingsLocked(m) {
            var settings = document.getElementById(m.settings_id);
            if (!settings) return;
            var controls = settings.querySelectorAll("select, input");
            for (var i = 0; i < controls.length; i++) {
              controls[i].disabled = !!m.locked;
            }
          }
          function install() {
            if (!window.Shiny || !Shiny.addCustomMessageHandler) { setTimeout(install,100); return; }
            Shiny.addCustomMessageHandler("appendixB_start_target_round", startGame);
            Shiny.addCustomMessageHandler("appendixB_target_lock_settings", setSettingsLocked);
            Shiny.addCustomMessageHandler("appendixB_target_reset_field", function(m) {
              var field = document.getElementById(m.field_id);
              var target = document.getElementById(m.target_id);
              var status = document.getElementById(m.status_id);
              if (target) target.style.display = "none";
              if (status) status.textContent = "Choose Practice or Start recorded round";
            });
          }
          install();
        })();
      '))
    ),
    chapter_page_ui(
      id = id,
      title = "🎯 Appendix B: Bootstrap",
      sidebar = sidebar_controls,
      overview = overview_panel,
      code = code_panel,
      results = results_panel,
      learn = learn_panel,
      activity = activity_panel
    )
  )
}

appendixB_server <- function(id, min_rounds=5L, max_rounds=20L, default_B=5000L) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    game <- shiny::reactiveValues(scores=integer(), busy=FALSE,
      practice_note="", bootstrap=NULL, config=NULL, active=NULL)

    difficulty_options <- list(
      easy=list(label="Easy", target_px=68L, duration_ms=1100L),
      standard=list(label="Standard", target_px=48L, duration_ms=750L),
      hard=list(label="Hard", target_px=32L, duration_ms=480L)
    )
    proposed_config <- function() {
      shots <- suppressWarnings(as.integer(input$shots))
      if (length(shots)!=1L || is.na(shots) || !shots %in% c(5L,10L,15L,20L)) shots <- 10L
      difficulty <- as.character(input$difficulty)
      if (length(difficulty)!=1L || !difficulty %in% names(difficulty_options)) difficulty <- "standard"
      c(list(shots=shots, difficulty=difficulty), difficulty_options[[difficulty]])
    }
    current_config <- function() {
      if (!is.null(game$config)) game$config else proposed_config()
    }

    output$unlocked <- shiny::reactive({ length(game$scores) >= min_rounds })
    shiny::outputOptions(output, "unlocked", suspendWhenHidden=FALSE)

    # Keep the settings in place but disable them during play, and lock them
    # once a recorded observation has been collected. The server independently
    # freezes the configuration for every recorded observation.
    shiny::observe({
      locked <- isTRUE(game$busy) || length(game$scores)>0L
      session$sendCustomMessage("appendixB_target_lock_settings", list(
        settings_id=ns("settings_wrap"), locked=locked))
    })
    output$settings_status <- shiny::renderUI({
      cfg <- current_config()
      locked <- length(game$scores)>0L
      if (locked) {
        shiny::tags$p(class="tg-settings-note",
          shiny::tags$strong("Settings locked: "),
          sprintf("%d targets, %s. Clear the scores to change them.", cfg$shots, cfg$label))
      } else {
        shiny::tags$p(class="tg-settings-note",
          shiny::tags$strong(sprintf("%s: ", cfg$label)),
          sprintf("%d px target, %.2f seconds per target.", cfg$target_px, cfg$duration_ms/1000))
      }
    })
    output$controls <- shiny::renderUI({
      if (isTRUE(game$busy)) {
        return(shiny::tags$p("Round in progress…"))
      }
      controls <- list()
      # Unlimited practice before the first recorded observation.
      # Practising after recording begins could create a learning effect.
      if (length(game$scores) == 0L) {
        controls <- c(controls, list(shiny::actionButton(ns("practice"),
          "Practice round", class="btn-default")))
      }
      if (length(game$scores) < max_rounds) {
        controls <- c(controls, list(shiny::actionButton(ns("start_round"),
          if (length(game$scores)==0L) "Start recorded round 1"
          else paste0("Record round ", length(game$scores)+1L),
          class="btn-primary")))
      }
      shiny::tags$div(class="tg-row", style="margin-bottom:10px;", controls,
        shiny::tags$span(class="tg-muted", game$practice_note))
    })

    begin_round <- function(practice) {
      if (isTRUE(game$busy)) return(invisible(NULL))
      if (!practice && length(game$scores)>=max_rounds) return(invisible(NULL))
      if (practice && length(game$scores)>0L) return(invisible(NULL))
      if (!practice && is.null(game$config)) game$config <- proposed_config()
      cfg <- current_config()
      game$active <- list(practice=isTRUE(practice), shots=cfg$shots)
      game$busy <- TRUE
      session$sendCustomMessage("appendixB_start_target_round", list(
        field_id=ns("field"), target_id=ns("target"), status_id=ns("status"),
        result_id=ns("round_result"), shots=cfg$shots,
        target_px=cfg$target_px, duration_ms=cfg$duration_ms,
        practice=isTRUE(practice)
      ))
    }
    shiny::observeEvent(input$practice, { begin_round(TRUE) })
    shiny::observeEvent(input$start_round, { begin_round(FALSE) })
    shiny::observeEvent(input$round_result, {
      if (!isTRUE(game$busy) || is.null(game$active)) return(invisible(NULL))
      active <- game$active
      score <- suppressWarnings(as.integer(input$round_result$hits))
      if (length(score)!=1L || is.na(score)) score <- 0L
      score <- max(0L, min(active$shots, score))
      game$active <- NULL
      game$busy <- FALSE
      if (isTRUE(active$practice)) {
        game$practice_note <- paste0("Practice score: ",score,"/",active$shots," (not recorded)")
      } else {
        game$scores <- c(game$scores, score)
        game$bootstrap <- NULL
        game$practice_note <- ""
      }
    })
    shiny::observeEvent(input$reset, {
      if (isTRUE(game$busy)) return(invisible(NULL))
      game$scores <- integer()
      game$config <- NULL
      game$active <- NULL
      game$bootstrap <- NULL
      game$practice_note <- ""
      session$sendCustomMessage("appendixB_target_reset_field", list(
        field_id=ns("field"), target_id=ns("target"), status_id=ns("status")))
    })

    output$metrics <- shiny::renderUI({
      n <- length(game$scores)
      cfg <- current_config()
      shiny::tags$div(class="tg-row",
        shiny::tags$div(class="tg-metric", shiny::tags$span("Recorded rounds"),
          shiny::tags$strong(paste0(n," / ",max_rounds))),
        shiny::tags$div(class="tg-metric", shiny::tags$span("Average hits per round"),
          shiny::tags$strong(if(n) sprintf("%.2f / %d",mean(game$scores),cfg$shots) else "—")),
        shiny::tags$div(class="tg-metric", shiny::tags$span("Bootstrap"),
          shiny::tags$strong(if (n < min_rounds) paste(min_rounds-n,"more rounds") else "Ready"))
      )
    })
    output$scores_ui <- shiny::renderUI({
      if (!length(game$scores)) return(NULL)
      shiny::tagList(
        shiny::tags$h5("Recorded scores", style="margin-top:18px;"),
        shiny::tableOutput(ns("scores_table"))
      )
    })
    output$scores_table <- shiny::renderTable({
      if (!length(game$scores)) return(NULL)
      shots <- current_config()$shots
      data.frame(Round=seq_along(game$scores), Hits=game$scores,
        Misses=shots-game$scores, check.names=FALSE)
    }, striped=TRUE, bordered=FALSE, spacing="xs", width="60%")

    output$trend_ui <- shiny::renderUI({
      if (length(game$scores)<3L) return(NULL)
      shiny::tagList(
        shiny::tags$h5("Hit rate by round"),
        shiny::plotOutput(ns("trend_plot"), height="190px")
      )
    })
    output$trend_plot <- shiny::renderPlot({
      shiny::req(length(game$scores)>=3L)
      cfg <- current_config()
      d <- data.frame(round=seq_along(game$scores), fraction=game$scores/cfg$shots)
      ggplot2::ggplot(d,ggplot2::aes(x=round,y=fraction))+
        ggplot2::geom_line(colour="#6485a2",linewidth=0.6)+
        ggplot2::geom_point(colour="#23638e",size=2.3)+
        ggplot2::scale_x_continuous(breaks=seq_len(nrow(d)))+
        ggplot2::scale_y_continuous(limits=c(0,1), labels=function(x) sprintf("%d%%",round(100*x)))+
        ggplot2::labs(x="Recorded round", y="Hit rate")+
        ggplot2::theme_minimal(base_size=11)+
        ggplot2::theme(panel.grid.minor=ggplot2::element_blank())
    })

    output$bootstrap_control <- shiny::renderUI({
      n <- length(game$scores)
      if (n < min_rounds) {
        return(shiny::tags$p(class="tg-settings-note",
          sprintf("Record %d more round%s to analyse your scores.",
                  min_rounds-n, if ((min_rounds-n)==1L) "" else "s")))
      }
      shiny::actionButton(ns("bootstrap"), "Calculate bootstrap inference",
                          class="btn-primary",
                          style="background-color:#9B72B0;border-color:#9B72B0;")
    })

    shiny::observeEvent(input$bootstrap, {
      scores <- shiny::isolate(game$scores)
      if (length(scores)<min_rounds) return(invisible(NULL))
      cfg <- shiny::isolate(current_config())
      n <- length(scores)
      theta <- mean(scores)
      p <- theta/cfg$shots
      B <- suppressWarnings(as.integer(shiny::isolate(input$B)))
      if (length(B)!=1L || is.na(B)) B <- default_B
      B <- max(500L, min(20000L, B))
      seed <- sample.int(.Machine$integer.max, 1L)
      set.seed(seed)
      param_draws <- matrix(stats::rbinom(B*n, size=cfg$shots, prob=p), nrow=B)
      nonpar_draws <- matrix(sample(scores, size=B*n, replace=TRUE), nrow=B)
      param_stats <- rowMeans(param_draws)
      nonpar_stats <- rowMeans(nonpar_draws)
      basic <- function(tstars) {
        errors <- tstars-theta
        c(lower=theta-unname(stats::quantile(errors,0.975)),
          upper=theta-unname(stats::quantile(errors,0.025)))
      }
      game$bootstrap <- list(
        n=n, shots=cfg$shots, theta=theta, p=p, B=B, seed=seed,
        param=param_stats, nonpar=nonpar_stats,
        param_se=stats::sd(param_stats), nonpar_se=stats::sd(nonpar_stats),
        param_ci=basic(param_stats), nonpar_ci=basic(nonpar_stats)
      )
    })
    output$bootstrap_text <- shiny::renderUI({
      b <- game$bootstrap
      if (is.null(b)) return(shiny::tags$p(class="tg-muted",
        "Choose Calculate bootstrap inference in the sidebar."))
      shiny::tags$p(class="tg-muted", sprintf(
        "%s resamples per method · %d recorded rounds · %d targets per round",
        format(b$B,big.mark=","), b$n,b$shots))
    })
    output$bootstrap_plot <- shiny::renderPlot({
      b <- game$bootstrap
      if(is.null(b)) return(invisible(NULL))
      df <- data.frame(
        value=c(b$param,b$nonpar),
        Method=factor(rep(c("Parametric · fitted binomial","Nonparametric · resampled rounds"),each=b$B),
          levels=c("Parametric · fitted binomial","Nonparametric · resampled rounds"))
      )
      ggplot2::ggplot(df,ggplot2::aes(x=value))+
        ggplot2::geom_histogram(binwidth=1/b$n, boundary=0,
          fill="#5983ab", colour="white", linewidth=0.18)+
        ggplot2::geom_vline(xintercept=b$theta, linetype="dashed", linewidth=0.7,colour="#ba695b")+
        ggplot2::facet_wrap(~Method, ncol=2, scales="fixed")+
        ggplot2::labs(x="Bootstrap estimate: mean hits per round",y="Frequency")+
        ggplot2::theme_minimal(base_size=12)+
        ggplot2::theme(panel.grid.minor=ggplot2::element_blank(),
          strip.text=ggplot2::element_text(face="bold"))
    })
    output$generated_code <- shiny::renderText({
      cfg <- current_config()
      sc <- game$scores
      if (!length(sc)) {
        return(paste(
          "# Appendix B — Target Challenge",
          "# Play some recorded rounds to generate the sample.", sep="\n"))
      }
      b <- game$bootstrap
      B <- if (is.null(b)) default_B else b$B
      seed_text <- if (is.null(b)) "123" else as.character(b$seed)
      lines <- c(
        "# Appendix B — Target Challenge",
        sprintf("scores <- c(%s)", paste(sc, collapse=", ")),
        sprintf("targets <- %dL", cfg$shots),
        "n <- length(scores)",
        "theta_hat <- mean(scores)",
        "p_hat <- theta_hat / targets",
        sprintf("B <- %dL", B),
        sprintf("set.seed(%s)", seed_text),
        "",
        "# Parametric bootstrap: fitted binomial round scores",
        "parametric <- rowMeans(matrix(",
        "  rbinom(B * n, size=targets, prob=p_hat), nrow=B))",
        "",
        "# Nonparametric bootstrap: resample complete round scores",
        "nonparametric <- rowMeans(matrix(",
        "  sample(scores, B * n, replace=TRUE), nrow=B))",
        "",
        "basic_ci <- function(bootstrap_means) {",
        "  errors <- bootstrap_means - theta_hat",
        "  theta_hat - rev(unname(quantile(errors, c(0.025, 0.975))))",
        "}",
        "",
        "data.frame(",
        "  method=c('Parametric', 'Nonparametric'),",
        "  estimated_SE=c(sd(parametric), sd(nonparametric)),",
        "  lower=c(basic_ci(parametric)[1], basic_ci(nonparametric)[1]),",
        "  upper=c(basic_ci(parametric)[2], basic_ci(nonparametric)[2])",
        ")"
      )
      paste(lines, collapse="\n")
    })

    output$bootstrap_table <- shiny::renderTable({
      b <- game$bootstrap
      if(is.null(b)) return(NULL)
      data.frame(
        Method=c("Parametric (binomial)","Nonparametric (rounds)"),
        `Estimated SE`=sprintf("%.3f",c(b$param_se,b$nonpar_se)),
        `95% basic bootstrap CI`=c(sprintf("[%.2f, %.2f]", b$param_ci[1],b$param_ci[2]),
          sprintf("[%.2f, %.2f]",b$nonpar_ci[1],b$nonpar_ci[2])),
        check.names=FALSE
      )
    }, striped=TRUE, spacing="m", bordered=FALSE)
  })
}
