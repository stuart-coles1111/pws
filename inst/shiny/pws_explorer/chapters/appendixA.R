# ============================================================
# Appendix A — Probability approximations, PWS Explorer module
# ============================================================
# Uses the same chapter_page_ui() helper as the chapter modules:
# Overview | Explore | Code | Learn | Activity.
# Dependencies: shiny, bslib, ggplot2, and chapter_page_ui().
# No dependency on Chapter 5, Appendix B, or the pws data package.

appendixA_ui <- function(id) {
  ns <- shiny::NS(id)

  sidebar_controls <- bslib::sidebar(
    width = 270,
    shiny::tags$h5("Distribution comparisons"),
    shiny::selectInput(
      ns("comparison"), "Choose comparison",
      choices = c(
        "Binomial and Normal" = "binom_normal",
        "Poisson and Normal" = "pois_normal",
        "Binomial and Poisson" = "binom_pois"
      ),
      selected = "binom_normal"
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'binom_normal'", ns("comparison")),
      shiny::sliderInput(ns("n_bin"), "Number of trials, n",
                         min = 10, max = 250, value = 50, step = 5),
      shiny::sliderInput(ns("p_bin"), "Success probability, p",
                         min = 0.02, max = 0.98, value = 0.30, step = 0.02)
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'pois_normal'", ns("comparison")),
      shiny::sliderInput(ns("lambda_norm"), "Poisson mean, λ",
                         min = 1, max = 60, value = 12, step = 1)
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'binom_pois'", ns("comparison")),
      shiny::sliderInput(ns("n_rare"), "Number of trials, n",
                         min = 20, max = 1000, value = 100, step = 20),
      shiny::sliderInput(ns("lambda_rare"), "Expected successes, λ = np",
                         min = 0.5, max = 15, value = 3, step = 0.5),
      shiny::checkboxInput(ns("show_normal"),
                           "Also show the Normal approximation", value = FALSE)
    ),
    shiny::tags$hr(),
    shiny::tags$h5("Compare a probability"),
    shiny::radioButtons(ns("tail"), "Event",
                        choices = c("At most k" = "le", "At least k" = "ge"),
                        selected = "le", inline = TRUE),
    shiny::uiOutput(ns("cutoff_ui")),
    shiny::tags$hr(),
    shiny::actionButton(ns("reset"), "Reset parameters",
                        style = "background-color:#6F777D;border-color:#6F777D;color:white;")
  )

  overview_panel <- bslib::card(
    style = "border-radius:16px;border:none;box-shadow:0 4px 12px rgba(0,0,0,0.08);padding:10px;",
    bslib::card_header(
      shiny::tags$div("Appendix A: Approximating probability distributions",
                      style = "font-size:1.4rem;font-weight:700;color:#2c3e50;")
    ),
    shiny::tags$p(
      "A probability calculation may be difficult, even when we know which distribution applies. ",
      "Approximations can make it simpler. Explore when Binomial, Poisson and Normal distributions ",
      "give similar probabilities, and when they do not."
    ),
    shiny::tags$h5("Binomial and Normal"),
    shiny::tags$p(
      "If X counts successes in n independent trials with success probability p, then ",
      "X has a Binomial(n, p) distribution. For suitable n and p, a Normal distribution ",
      "with mean np and variance np(1-p) can approximate its probabilities. ",
      "The approximation is generally better when both np and n(1-p) are sufficiently large."
    ),
    shiny::tags$h5("Poisson and Normal"),
    shiny::tags$p(
      "A Poisson distribution models counts with mean and variance λ. ",
      "For sufficiently large λ it becomes increasingly well approximated ",
      "by a Normal distribution with mean λ and variance λ."
    ),
    shiny::tags$h5("Binomial and Poisson"),
    shiny::tags$p(
      "A Poisson distribution with mean λ = np can approximate a Binomial(n, p) distribution ",
      "when the number of trials is large and successes are individually rare. ",
      "In this comparison, adjusting n holds λ fixed and changes p = λ/n accordingly."
    ),
    shiny::tags$h5("How to use Explore"),
    shiny::tags$p(
      "Select a comparison in the sidebar, change the parameters, then choose a threshold k. ",
      "The bars show exact probabilities for individual counts, while the line or points ",
      "show the proposed approximation. The table compares probabilities of the event you selected."
    ),
    shiny::tags$p(
      "The Normal distribution is continuous, whereas the Binomial and Poisson distributions ",
      "are discrete. For Normal tail probabilities, the app uses a continuity correction of half a unit. ",
      "It also shows the calculation without this correction, so you can compare the results."
    ),
    shiny::tags$p(
      "The Normal curve is a probability density, not a series of point probabilities. ",
      "Because the discrete bars have unit-width support, plotting them together is a useful visual comparison."
    )
  )

  results_panel <- shiny::tags$div(
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("plot_title"), inline = TRUE)),
      shiny::plotOutput(ns("distribution_plot"), height = "430px"),
      shiny::uiOutput(ns("metrics"))
    ),
    shiny::tags$br(),
    bslib::card(
      bslib::card_header("Exact and approximate probabilities"),
      shiny::textOutput(ns("event_label")),
      shiny::tableOutput(ns("probability_table")),
      shiny::tags$div(
        style = "font-size:0.9em;color:#677987;margin-top:8px;",
        shiny::textOutput(ns("diagnostic_note"))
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

  learn_panel <- bslib::card(
    bslib::card_header("Questions to consider"),
    shiny::uiOutput(ns("learn_questions"))
  )

  activity_panel <- bslib::card(
    bslib::card_header("Experiments"),
    shiny::tags$p(
      "Binomial versus Normal: compare n = 20, p = 0.5 with n = 20, p = 0.05. ",
      "Then increase n while keeping p fixed. Watch what happens near the tails."
    ),
    shiny::tags$p(
      "Poisson versus Normal: increase λ from 1 to 5, 10, 20 and 40. ",
      "Which approximations improve fastest? How important is the continuity correction?"
    ),
    shiny::tags$p(
      "Binomial versus Poisson: fix λ = 3, then increase n from 20 towards 1000. ",
      "The implied success probability falls from 0.15 towards 0.003. ",
      "What happens to the approximation?"
    ),
    shiny::tags$p(
      "Use the Code page to reproduce the probabilities in R, or try a threshold ",
      "far from the mean to investigate tail behaviour."
    )
  )

  shiny::tagList(
    shiny::tags$head(shiny::tags$style(shiny::HTML('
      .apa-metrics { display:flex;flex-wrap:wrap;gap:12px;margin:12px 0 3px; }
      .apa-metric { background:#f4f7fa;border:1px solid #e1e9ef;border-radius:10px;
                    padding:10px 14px;flex:1;min-width:132px; }
      .apa-metric span { display:block;color:#637587;font-size:12px; }
      .apa-metric strong { display:block;color:#173653;font-size:19px;margin-top:4px; }
      .apa-prob-event { font-weight:650;color:#253342;margin-bottom:8px; }
    '))),
    chapter_page_ui(
      id = id,
      title = "📐 Appendix A: Distribution approximations",
      sidebar = sidebar_controls,
      overview = overview_panel,
      code = code_panel,
      results = results_panel,
      learn = learn_panel,
      activity = activity_panel
    )
  )
}

appendixA_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Sanitise each field on the server as well as constraining it in the UI.
    comparison <- shiny::reactive({
      if (is.null(input$comparison) || !input$comparison %in%
          c("binom_normal", "pois_normal", "binom_pois")) "binom_normal"
      else input$comparison
    })
    params <- shiny::reactive({
      mode <- comparison()
      if (mode == "binom_normal") {
        n <- max(10L, min(250L, as.integer(shiny::req(input$n_bin))))
        p <- max(0.02, min(0.98, as.numeric(shiny::req(input$p_bin))))
        list(mode = mode, n = n, p = p, mu = n*p,
             sigma = sqrt(n*p*(1-p)), max_k = n)
      } else if (mode == "pois_normal") {
        lambda <- max(1, min(60, as.numeric(shiny::req(input$lambda_norm))))
        list(mode = mode, lambda = lambda, mu = lambda,
             sigma = sqrt(lambda), max_k = max(20L, as.integer(stats::qpois(0.99999, lambda)) + 2L))
      } else {
        n <- max(20L, min(1000L, as.integer(shiny::req(input$n_rare))))
        lambda <- max(0.5, min(15, as.numeric(shiny::req(input$lambda_rare))))
        p <- lambda/n
        list(mode = mode, n = n, lambda = lambda, p = p, mu = lambda,
             sigma = sqrt(lambda), max_k = min(n, max(20L, as.integer(stats::qpois(0.99999, lambda)) + 2L)),
             show_normal = isTRUE(input$show_normal))
      }
    })

    output$cutoff_ui <- shiny::renderUI({
      par <- params()
      default <- min(par$max_k, max(0L, as.integer(round(par$mu))))
      shiny::sliderInput(ns("k"), "Count threshold, k", min = 0L,
                         max = par$max_k, value = default, step = 1L)
    })

    shiny::observeEvent(input$reset, {
      shiny::updateSelectInput(session, "comparison", selected = "binom_normal")
      shiny::updateSliderInput(session, "n_bin", value = 50)
      shiny::updateSliderInput(session, "p_bin", value = 0.30)
      shiny::updateSliderInput(session, "lambda_norm", value = 12)
      shiny::updateSliderInput(session, "n_rare", value = 100)
      shiny::updateSliderInput(session, "lambda_rare", value = 3)
      shiny::updateCheckboxInput(session, "show_normal", value = FALSE)
      shiny::updateRadioButtons(session, "tail", selected = "le")
    })

    # Exact reference distribution and one or two approximations.
    calculation <- shiny::reactive({
      par <- params()
      shiny::req(input$k, input$tail)
      k <- max(0L, min(par$max_k, as.integer(input$k)))
      tail <- if (identical(input$tail, "ge")) "ge" else "le"
      qtail <- function(f, ...) {
        if (tail == "le") f(k, ...)
        else f(k-1L, ..., lower.tail = FALSE)
      }
      if (par$mode == "binom_normal") {
        exact <- qtail(stats::pbinom, size=par$n, prob=par$p)
        m <- par$mu
        s <- par$sigma
        approx <- if (tail == "le") stats::pnorm(k+0.5,m,s)
                  else stats::pnorm(k-0.5,m,s,lower.tail=FALSE)
        plain <- if (tail == "le") stats::pnorm(k,m,s)
                 else stats::pnorm(k,m,s,lower.tail=FALSE)
        vals <- c("Exact Binomial"=exact, "Normal (continuity corrected)"=approx,
                  "Normal (uncorrected)"=plain)
        kind <- "normal"
        xlo <- max(0L, min(k, floor(stats::qbinom(0.00005,par$n,par$p))-2L))
        xhi <- min(par$n, max(k, ceiling(stats::qbinom(0.99995,par$n,par$p))+2L))
      } else if (par$mode == "pois_normal") {
        exact <- qtail(stats::ppois, lambda=par$lambda)
        m <- par$mu
        s <- par$sigma
        approx <- if (tail == "le") stats::pnorm(k+0.5,m,s)
                  else stats::pnorm(k-0.5,m,s,lower.tail=FALSE)
        plain <- if (tail == "le") stats::pnorm(k,m,s)
                 else stats::pnorm(k,m,s,lower.tail=FALSE)
        vals <- c("Exact Poisson"=exact, "Normal (continuity corrected)"=approx,
                  "Normal (uncorrected)"=plain)
        kind <- "normal"
        xlo <- max(0L, min(k, floor(stats::qpois(0.00005,par$lambda))-2L))
        xhi <- max(k, ceiling(stats::qpois(0.99995,par$lambda))+2L)
      } else {
        exact <- qtail(stats::pbinom, size=par$n, prob=par$p)
        approx <- qtail(stats::ppois, lambda=par$lambda)
        vals <- c("Exact Binomial"=exact, "Poisson approximation"=approx)
        if (isTRUE(par$show_normal)) {
          nval <- if (tail == "le") stats::pnorm(k+0.5,par$lambda,sqrt(par$lambda))
                  else stats::pnorm(k-0.5,par$lambda,sqrt(par$lambda),lower.tail=FALSE)
          vals <- c(vals, "Normal approximation (corrected)"=nval)
        }
        kind <- "poisson"
        xlo <- max(0L, min(k, floor(stats::qbinom(0.00005,par$n,par$p))-2L,
                            floor(stats::qpois(0.00005,par$lambda))-2L))
        xhi <- max(k, ceiling(stats::qbinom(0.99995,par$n,par$p))+2L,
                   ceiling(stats::qpois(0.99995,par$lambda))+2L)
        xhi <- min(par$n, xhi)
      }
      list(par=par, k=k, tail=tail, values=vals, kind=kind,
           xlo=as.integer(xlo), xhi=as.integer(max(xhi,xlo+2L)))
    })

    output$plot_title <- shiny::renderText({
      switch(comparison(),
             binom_normal="Binomial and Normal distributions",
             pois_normal="Poisson and Normal distributions",
             binom_pois="Binomial and Poisson distributions")
    })
    output$event_label <- shiny::renderText({
      a <- calculation()
      if (a$tail == "le") sprintf("P(X ≤ %d)", a$k)
      else sprintf("P(X ≥ %d)", a$k)
    })

    output$metrics <- shiny::renderUI({
      par <- params()
      vals <- if (par$mode == "binom_normal") {
        c("Exact distribution" = sprintf("Binomial(%d, %.2f)",par$n,par$p),
          "Mean"=sprintf("%.2f",par$mu),
          "SD"=sprintf("%.2f",par$sigma))
      } else if (par$mode == "pois_normal") {
        c("Exact distribution"=sprintf("Poisson(%.1f)",par$lambda),
          "Mean"=sprintf("%.2f",par$mu),
          "SD"=sprintf("%.2f",par$sigma))
      } else {
        c("Exact distribution"=sprintf("Binomial(%d, %.3f)",par$n,par$p),
          "Expected successes"=sprintf("%.2f",par$lambda),
          "Implied success probability"=sprintf("%.4f",par$p))
      }
      shiny::tags$div(class="apa-metrics", lapply(seq_along(vals), function(i) {
        shiny::tags$div(class="apa-metric",shiny::tags$span(names(vals)[i]),
                        shiny::tags$strong(unname(vals[i])))
      }))
    })

    output$distribution_plot <- shiny::renderPlot({
      a <- calculation()
      par <- a$par
      xs <- seq.int(a$xlo, a$xhi)
      exact_p <- if (par$mode == "pois_normal") stats::dpois(xs, par$lambda)
                 else stats::dbinom(xs, par$n, par$p)
      selected <- if (a$tail=="le") xs <= a$k else xs >= a$k
      d <- data.frame(x=xs,y=exact_p, selected=selected)
      y_max <- max(exact_p)
      plot <- ggplot2::ggplot() +
        ggplot2::geom_col(data=d,ggplot2::aes(x=x,y=y,fill=selected),
                          width=0.86, colour="white",linewidth=0.18)+
        ggplot2::scale_fill_manual(values=c(`FALSE`="#84A4C3",`TRUE`="#466D96"),guide="none")+
        ggplot2::labs(x="Count",y="Probability mass / density")+
        ggplot2::theme_minimal(base_size=12)+
        ggplot2::theme(panel.grid.minor=ggplot2::element_blank(),
                       legend.position="bottom")
      if (a$kind == "normal") {
        xcurve <- seq(max(0, a$xlo-0.5), a$xhi+0.5,length.out=600)
        df_curve <- data.frame(x=xcurve, y=stats::dnorm(xcurve,par$mu,par$sigma))
        plot <- plot +
          ggplot2::geom_line(data=df_curve,ggplot2::aes(x=x,y=y,colour="Normal density"),linewidth=1.1)+
          ggplot2::scale_colour_manual(values=c("Normal density"="#C36A59"),name=NULL)
        y_max <- max(y_max,df_curve$y)
      } else {
        poiss_y <- stats::dpois(xs,par$lambda)
        plot <- plot +
          ggplot2::geom_line(data=data.frame(x=xs,y=poiss_y),
                             ggplot2::aes(x=x,y=y,colour="Poisson"),linewidth=0.95)+
          ggplot2::geom_point(data=data.frame(x=xs,y=poiss_y),
                              ggplot2::aes(x=x,y=y,colour="Poisson"),size=1.9)
        pal <- c("Poisson"="#C36A59")
        y_max <- max(y_max, poiss_y)
        if (isTRUE(par$show_normal)) {
          xcurve <- seq(max(0,a$xlo-0.5),a$xhi+0.5,length.out=600)
          yy <- stats::dnorm(xcurve,mean=par$lambda,sd=sqrt(par$lambda))
          plot <- plot + ggplot2::geom_line(
            data=data.frame(x=xcurve,y=yy),
            ggplot2::aes(x=x,y=y,colour="Normal density"),
            linewidth=0.85,linetype="dashed")
          pal <- c(pal,"Normal density"="#9275AD")
          y_max <- max(y_max,yy)
        }
        plot <- plot + ggplot2::scale_colour_manual(values=pal,name=NULL)
      }
      plot + ggplot2::scale_x_continuous(
        breaks=pretty(c(a$xlo,a$xhi),n=10),limits=c(a$xlo-0.7,a$xhi+0.7),
        expand=ggplot2::expansion(mult=0))+
        ggplot2::scale_y_continuous(limits=c(0,y_max*1.12),expand=ggplot2::expansion(mult=0))
    })

    output$probability_table <- shiny::renderTable({
      a <- calculation()
      exact <- unname(a$values[1])
      data.frame(
        Method=names(a$values),
        Probability=sprintf("%.5f",unname(a$values)),
        `Absolute error`=c("\u2014",sprintf("%.5f",abs(unname(a$values[-1])-exact))),
        check.names=FALSE
      )
    },striped=TRUE,bordered=FALSE,spacing="s")

    output$diagnostic_note <- shiny::renderText({
      par <- params()
      if (par$mode=="binom_normal") {
        sprintf("Normal-approximation guide: np = %.1f; n(1 - p) = %.1f. Accuracy can be poor when either is small.",
                par$n*par$p,par$n*(1-par$p))
      } else if (par$mode=="pois_normal") {
        sprintf("Normal approximations generally improve as the Poisson mean increases (currently λ = %.1f).",par$lambda)
      } else {
        sprintf("The Binomial and Poisson distributions have the same mean, np = λ = %.1f. The fitted success probability is p = %.4f.",
                par$lambda,par$p)
      }
    })

    output$learn_questions <- shiny::renderUI({
      if (comparison()=="binom_normal") {
        shiny::tags$ul(
          shiny::tags$li("Does the Normal approximation work equally well near the centre and in the tails?"),
          shiny::tags$li("What changes when p is near 0 or 1?"),
          shiny::tags$li("How much difference does the continuity correction make?"))
      } else if (comparison()=="pois_normal") {
        shiny::tags$ul(
          shiny::tags$li("How does the skewness of the Poisson distribution change as its mean increases?"),
          shiny::tags$li("When does the Normal curve provide a reasonable approximation?"),
          shiny::tags$li("Compare probabilities just above and below the mean."))
      } else {
        shiny::tags$ul(
          shiny::tags$li("Why is p = λ/n reduced as n increases?"),
          shiny::tags$li("Which part of the distribution is approximated best?"),
          shiny::tags$li("Can a Normal approximation also be reasonable for the same parameters?"))
      }
    })

    output$generated_code <- shiny::renderText({
      a <- calculation()
      par <- a$par
      k <- a$k
      lower <- identical(a$tail,"le")
      event <- if(lower) "P(X <= k)" else "P(X >= k)"
      k_arg <- if (lower) "k" else "k - 1L"
      tail_arg <- if (lower) "" else ", lower.tail=FALSE"
      if (par$mode == "binom_normal") {
        lines <- c(
          "# Appendix A — Binomial versus Normal",
          sprintf("n <- %dL", par$n),
          sprintf("p <- %.5f", par$p),
          sprintf("k <- %dL",k),
          "mu <- n * p",
          "sigma <- sqrt(n * p * (1 - p))",
          sprintf("# %s", event),
          sprintf("exact <- pbinom(%s, size=n, prob=p%s)",k_arg,tail_arg),
          sprintf("corrected <- pnorm(k %s 0.5, mean=mu, sd=sigma%s)",
                  if (lower) "+" else "-",tail_arg),
          sprintf("uncorrected <- pnorm(k, mean=mu, sd=sigma%s)",tail_arg),
          "c(exact=exact, normal_corrected=corrected, normal_uncorrected=uncorrected)")
      } else if (par$mode == "pois_normal") {
        lines <- c(
          "# Appendix A — Poisson versus Normal",
          sprintf("lambda <- %.5f", par$lambda),
          sprintf("k <- %dL",k),
          sprintf("# %s",event),
          sprintf("exact <- ppois(%s, lambda=lambda%s)",k_arg,tail_arg),
          sprintf("corrected <- pnorm(k %s 0.5, mean=lambda, sd=sqrt(lambda)%s)",
                  if(lower) "+" else "-",tail_arg),
          sprintf("uncorrected <- pnorm(k, mean=lambda, sd=sqrt(lambda)%s)",tail_arg),
          "c(exact=exact, normal_corrected=corrected, normal_uncorrected=uncorrected)")
      } else {
        lines <- c(
          "# Appendix A — Binomial versus Poisson",
          sprintf("n <- %dL",par$n),
          sprintf("lambda <- %.5f",par$lambda),
          "p <- lambda/n",
          sprintf("k <- %dL",k),
          sprintf("# %s",event),
          sprintf("exact <- pbinom(%s, size=n, prob=p%s)",k_arg,tail_arg),
          sprintf("approx_poisson <- ppois(%s, lambda=lambda%s)",k_arg,tail_arg),
          "c(exact=exact, poisson=approx_poisson)")
        if (isTRUE(par$show_normal)) lines <- c(
          head(lines,-1),
          sprintf("approx_normal <- pnorm(k %s 0.5, mean=lambda, sd=sqrt(lambda)%s)",
                  if(lower) "+" else "-",tail_arg),
          "c(exact=exact, poisson=approx_poisson, normal=approx_normal)")
      }
      paste(lines,collapse="\n")
    })
  })
}
