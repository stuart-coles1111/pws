#' Execute Activity 6
#'
#' Individual execution of Activity 6 of Playing With Statistics
#'
#' @param rand randomise settings? (TRUE/FALSE)
#' @param seed Value of seed for random number generator
#' @param wr World-record ski-jump distance (metres).
#'
#' @returns  NULL
#' @examples
#' \dontrun{
#' activity6_execute()  # Interactive ski-jumping game
#' }
#' @export
#'
#'
activity6_execute <- function(rand = FALSE, seed = NULL, wr = 254.5){

    if(!is.null(seed)) set.seed(seed)

    #base mean....
    mu <- wr - 60.5

    if(rand == TRUE){
        weight <- gtools::rdirichlet(1, rep(10, 3)) * 9
        sd <- exp(rnorm(1, log(10), 0.25))
    }
    else{
        # default weights...
        weight <- c(4, 2, 3)
        # default sd...
        sd <- 10
    }



    oldw <- getOption("warn")
    on.exit(options(warn = oldw), add = TRUE)
    options(warn = -1)
    bank_0 <- 10
    data_cost <- 10
    cat(fill=T)
    cat(paste0(crayon::yellow('      *****************************       ')), fill=T)
    cat(paste0(crayon::yellow('Your objective is to beat the world record ski jump of ',wr, ' m.')), fill=T)
    cat(paste0(crayon::yellow('There is a training phase and a competition phase.')), fill=T)
    cat(paste0(crayon::yellow('In each phase you can spend resources in each of 3 categories: Technique, Materials and Fitness.')), fill=T)
    cat(paste0(crayon::yellow('In each phase you have a total of $10,000 to spend.')), fill=T)
    cat(paste0(crayon::yellow('Spending is measured in resource units: one unit corresponds to $1000.')), fill=T)
    cat(paste0(crayon::yellow('In each phase, making your resource allocation, you can use some of your resources to buy historical data.')), fill=T)
    cat(paste0(crayon::yellow('These data may be helpful in deciding how best to allocate your remaining resources.')), fill=T)
    cat(paste0(crayon::yellow('One unit of resource buys data from 10 historical jumps.')), fill=T)
    cat(paste0(crayon::yellow('The maximum total spend on each of the 3 training catgories over the 2 phases is 10 units.')), fill=T)
    cat(paste0(crayon::yellow('      *****************************       ')), fill=T)
    cat(fill=T)
    cat('Training Phase...')
    cat(fill=T)

    cat(paste0('Initial bank: ', bank_0, ' units\n'), fill=T)
    cat('You can buy data for analysis\n')
    cat(paste0('1 unit buys data from ', data_cost, ' historical jumps\n'), fill=T)
    spend_1 <- readline(prompt = "How many units will you spend on data? \n ")  %>% as.numeric %>% round(0)

    ndata_1 <- spend_1 * data_cost
    bank <- (bank_0 - spend_1) %>% round(0)


     while(bank < 0){
         cat("Not enough money", fill=T)
         spend_1 <- readline(prompt = "How many units will you spend on data? \n ")  %>% as.numeric %>% round(0)
         ndata_1 <- spend_1 * data_cost
         bank <- (bank_0 - spend_1) %>% round(0)
     }



    if(ndata_1 > 0) {
        d1 <- mski_sim(ndata_1, weight = weight, mu = mu, sd = sd)
        cat('\nThese are your data:\n')
        print(d1)
        d1_r <- reshape2::melt(d1, id.vars = c("Jump_Length"))
        colnames(d1_r)[3] <- "Value"
        l1 <- lm(Jump_Length ~ Technique, data = d1)$coefficients
        l2 <- lm(Jump_Length ~ Materials, data = d1)$coefficients
        l3 <- lm(Jump_Length ~ Fitness, data = d1)$coefficients

        ta <- rbind(l1,l2,l3)
        colnames(ta) <- c('inctercept', 'gradient')
        rownames(ta) <- c('Technique', 'Materials', 'Fitness')

        cat("\n")
        cat('Jump Length Regressions:')
        cat("\n")
        cat("\n")

        p <- (ggplot2::ggplot(d1_r, ggplot2::aes(Value, Jump_Length)) +ggplot2::facet_wrap(~variable) +
                ggplot2::geom_point(colour = "steelblue") + ggplot2::geom_smooth(method=lm, colour = "red")) +
        ggplot2::ylab("Jump Length (metres)") + ggplot2::theme(strip.text = ggplot2::element_text(size=18), axis.text=ggplot2::element_text(size=12),
                                                               axis.title=ggplot2::element_text(size=14))
            print (p) %>% suppressMessages

        l1 <- lm(Jump_Length ~ Technique, data = d1)$coefficients
        l2 <- lm(Jump_Length ~ Materials, data = d1)$coefficients
        l3 <- lm(Jump_Length ~ Fitness, data = d1)$coefficients

        ta <- rbind(l1,l2,l3)
        colnames(ta) <- c('inctercept', 'gradient')
        rownames(ta) <- c('Technique', 'Materials', 'Fitness')

        print(ta %>% round(2))
        cat("\n")
        cat("\n")
    }

    else{
        d1 <- NULL
        cat('\n You have no data to analyse\n')
    }

    choice <- -1

    cat("\n")
    cat(paste0('Your remaining bank is: ', bank,  ' units\n'), fill=T)

    fail <- TRUE

    while(fail){
        fail <- FALSE
        cat(paste0('Choose spend on the 3 categories: Technique, Materials and Fitness: \n'), fill=T)
        cat("\n")
        spend1 <- readline(prompt = "Enter 3 Values separated by a comma: ") %>% strsplit(',') %>% unlist %>% as.numeric
        spend1 <- round(spend1, 2)
        if(length(spend1)!=3){
            cat("\n")
            fail <- TRUE
            cat('3 Values needed\n')
        }
        else if(any(is.na(spend1))){
            cat("\n")
            fail <- TRUE
            cat('All Values must be numeric\n')
        }
        else if(any(spend1 < 0)){
            cat("\n")
            fail <- TRUE
            cat('All Values must be positive\n')
        }
        else if(any(spend1 > 10)){
            cat("\n")
            fail <- TRUE
            cat('Maximum spend for each category is 10\n')
        }
        else if(sum(spend1) > bank){
            fail <- TRUE
            cat("\n")
            cat(paste0('Maximum available total spend is ',bank),fill=T)
        }
    }

    tech_spend1 <- spend1[1]
    mat_spend1 <- spend1[2]
    fit_spend1 <- spend1[3]

    cat("\n")
    go <- readline(prompt = "Press any key for training jump\n")

    j1 <- ski_jump(c(tech_spend1, mat_spend1, fit_spend1), njump = 1, weight = weight, mu = mu, sd = sd)
    cat('Your training jump distance is...\n \n', j1, ' metres',fill = T)

    cat("\n")
    go <- readline(prompt = "Press any key to continue\n")

    cat(fill=T)
    cat('Competition Phase...\n')
    cat(fill=T)

    bank_0 <- 10
    cat(paste0('Additional funds available: ', bank_0, ' units\n'), fill=T)
    cat('You can now buy additional data for analysis\n')
    cat("\n")
    cat(paste0('1 unit buys data from ', data_cost, ' historical jumps\n'), fill=T)
    cat("\n")
    spend_2 <- readline(prompt = "How many units will you spend on data? \n ")  %>% as.numeric %>% round(0)
    cat("\n")


    ndata_2 <- spend_2 * data_cost
    bank <- (bank_0 - spend_2) %>% round(0)


    while(bank < 0){
        cat("Not enough money", fill=T)
        spend_2 <- readline(prompt = "How many units will you spend on data? \n ")  %>% as.numeric %>% round(0)
        ndata_2 <- spend_2 * data_cost
        bank <- (bank_0 - spend_2) %>% round(0)
    }


    d2 <- mski_sim(ndata_2, weight = weight, mu = mu, sd = sd)
    d2_r <- reshape2::melt(rbind(d1,d2), id.vars = c("Jump_Length"))
    colnames(d2_r)[3] <- "Value"

    if((ndata_1 + ndata_2) > 0){
        cat('These are your complete data:', fill=T)
        cat("\n")

        d1 <- rbind(d1, d2)
        print(d1)
        cat("\n")

        l1 <- lm(Jump_Length ~ Technique, data = d1)$coefficients
        l2 <- lm(Jump_Length ~ Materials, data = d1)$coefficients
        l3 <- lm(Jump_Length ~ Fitness, data = d1)$coefficients

        ta <- rbind(l1,l2,l3)
        colnames(ta) <- c('inctercept', 'gradient')
        rownames(ta) <- c('Technique', 'Materials', 'Fitness')

        cat("\n")
        cat('Jump Length Regressions:')
        cat("\n")
        cat("\n")

        p <- (ggplot2::ggplot(d2_r, ggplot2::aes(Value, Jump_Length)) +ggplot2::facet_wrap(~variable) +
                ggplot2::geom_point(colour = "steelblue") + ggplot2::geom_smooth(method=lm, colour = "red")) +
        ggplot2::ylab("Jump Length (metres)") +  ggplot2::theme(strip.text = ggplot2::element_text(size=18), axis.text=ggplot2::element_text(size=12),
                                                                  axis.title=ggplot2::element_text(size=14))
            print(p) %>% suppressMessages

        l1 <- lm(Jump_Length ~ Technique, data = d1)$coefficients
        l2 <- lm(Jump_Length ~ Materials, data = d1)$coefficients
        l3 <- lm(Jump_Length ~ Fitness, data = d1)$coefficients

        ta <- rbind(l1, l2, l3)
        colnames(ta) <- c('inctercept', 'gradient')
        rownames(ta) <- c('Technique', 'Materials', 'Fitness')

        print(ta %>% round(2))
        cat("\n")
        cat("\n")
    }
    else{
        cat("\n")
        cat('You have no data to analyse\n')
        cat("\n")
    }

    cat(paste0('Your remaining bank is: ', bank, ' units\n'), fill=T)

    cat("\n")

    cat(paste0('Choose additional spending on the 3 categories: Technique, Materials and Fitness: \n'), fill=T)
    cat("\n")

    cat(paste0('Maximum allowable remaining spend for each category is: \n'))
    cat(paste0('Technique: ', 10 - tech_spend1,  '\n'))
    cat(paste0('Materials: ', 10 - mat_spend1,  '\n'))
    cat(paste0('Fitness: ', 10 - fit_spend1,  '\n'))
    cat("\n")
    cat(paste0('Subject to total available spend of ', bank, ' units. \n'))
    cat("\n")


    fail <- TRUE

    while(fail){
        fail <- FALSE
        spend2 <- readline(prompt = "Enter 3 Values separated by a comma: ") %>% strsplit(',') %>% unlist %>% as.numeric
        cat("\n")
        spend2 <- round(spend2, 2)
        if(length(spend2)!=3){
            cat("\n")
            fail <- TRUE
            cat('3 Values needed\n')
        }
        else if(any(is.na(spend2))){
            cat("\n")
            fail <- TRUE
            cat('All Values must be numeric\n')
        }
        else if(any(spend2 < 0)){
            cat("\n")
            fail <- TRUE
            cat('All Values must be positive\n')
        }
        else if(any((spend1 + spend2) > 10)){
            cat("\n")
            fail <- TRUE
            cat('Maximum spend for each category is 10\n')
        }
        else if(sum(spend2) > bank){
            fail <- TRUE
            cat("\n")
            cat(paste0('Maximum available total spend is ',bank),fill=T)
            cat("\n")
        }
    }

    tech_spend2 <- spend2[1]
    mat_spend2 <- spend2[2]
    fit_spend2 <- spend2[3]


    go <- readline(prompt = "Press any key for competition jump\n")

    j2 <- ski_jump(c(tech_spend1 + tech_spend2, mat_spend1 + mat_spend2, fit_spend1 + fit_spend2), njump = 1,  weight = weight, mu = mu, sd = sd)
    cat('Your competition jump distance is...', j2, ' metres', fill = T)

    cat("\n")
    if(j2 >= wr){
        cat('*** CONGRATULATIONS ***')
        cat("\n")
        cat("\n")
        cat(crayon::green('You beat the world record'))
    }
    else cat(crayon::red('You failed to beat the world record'))
    cat("\n")
    cat("\n")

    if(rand == TRUE){
        cat("\n")
        cat("weights were:\n")
        cat("Technique: ", weight[1] %>% round(0), fill=T)
        cat("Materials: ", weight[2] %>% round(0), fill=T)
        cat("Fitness: ", weight[3] %>% round(0), fill=T)
        cat("Standard deviation: ", sd %>% round(0), fill=T)
    }
    options(warn = 0)
}






