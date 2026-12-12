#' gg_residual_plots
#' 
#' ggplot versions of common residual plots meant to mimic the `plot.lm` and `ggfortify::autoplot.lm` 
#' residual plots. The 11 plots are:
#' residuals
#' 1. residual vs fitted (RF) "rf"
#' 2. Actual vs Theoretical Quantile plot (QQ) "qq"
#' 3. Location vs scale (sqrt(abs(standardized residuals)) plot (LS) "ls"
#' 4. Fitted values histogram (HI)
#' outliers
#' 5. Observation vs Cook's Distance (CD) "cookd"
#' 6. Standardized Residuals vs Leverage (RH) "lev"
#' 7. Cook's Distance vs Leverage/(1-Leverage) (CH) "cookl"
#' 8. Index vs leverage (.hat values) (IH)
#' others
#' 9. y vs predicted or fitted (YP) "yvp"
#' 10. Tukey test of curvature (TT) "Tukey test"
#' blank
#' 4. Observation vs Cook's Distance (CD) "cookd"
#' 5. Standardized Residuals vs Leverage (RH) "lev"
#' 6. Cook's Distance vs Leverage/(1-Leverage) (CH) "cookl"
#' 7. fitted values histogram (HI)
#' 8. y vs predicted or fitted (YP) "yvp"
#' 9. Tukey test of curvature (TT) "Tukey test"
#' 10. Index vs leverage (.hat values) (IH)
#' 11. Blank (B) "bl"
#' 
#' 
#'
#' @param .data an lm() regression object
#' @param items a vector of integers from 1 to 11; which of 11 plots to select;
#'    default c(1:3,7)
#' @param new_data data set model was trained on if class is `_lm`; default NULL
#' @param ... parameters to be passed to `patchwork::wrap_plots()`
#' 
#' @return a patchwork array of ggplot objects
#' 
#' @importFrom ggplot2 geom_point geom_hline geom_smooth labs geom_col geom_qq aes geom_abline geom_histogram geom_function geom_qq_line
#' @importFrom magrittr %>% 
#' @importFrom broom augment
#' @importFrom parsnip augment
#' @importFrom stats dnorm density sd filter
#' @importFrom ggplot2 aes
#' @importFrom patchwork wrap_plots
#' @importFrom GGally ggally_blank
#' @importFrom car residualPlots
#' 
#' @export
#' @examples
#' data(freeny, package="datasets")
#' fit = lm(y ~ ., data=freeny)
#' gg_residual_plots(fit)
#'
gg_residual_plots = function(.data, items=c(1:4), new_data=NULL, ...) {
  
  fit = .data
  itemnumbers = 1:11
  itemcodes = c("RF", "QQ", "SL", "HI",
                "RH", "CH", "CD", "IH",
                "YP", "TT",  "B")

  if (inherits(fit, "lm")) {
    afit = fit %>% broom::augment()
  } else if (inherits(fit, "_lm")) { # doesnt work without new_data argument
    if(is.null(new_data)) stop("parsnip model must have new_data.")
    afit = fit %>% parsnip::augment(new_data = new_data) %>%
      dplyr::relocate(starts_with("."), .after=last_col()) %>% 
      dplyr::rename(.fitted = .pred) %>% 
      dplyr::mutate(.std.resid = scale(.resid))
  } else{
    stop("Unknown class.")
  }

  # 1. Pre-allocate a 11-element list of NULLs before the `if` blocks
  itemPlots <- vector("list", 11)
  
  # item 1 'rf'
  if (1 %in% items) {
    gRF = ggplot2::ggplot(afit, ggplot2::aes(x = .fitted, y = .resid)) +
      ggplot2::geom_point() +
      ggplot2::geom_hline(ggplot2::aes(yintercept=0), linetype="dashed")+
      ggplot2::geom_smooth(method="loess", se = FALSE, formula='y~x') +
      ggplot2::labs(title="Residuals vs Fitted",
         x = "Fitted value", y = "Residual")
    itemPlots[[1]] <- gRF
  }

  # item 2 'qq'
  if (2 %in% items) {
    gQQ = ggplot2::ggplot(afit, 
                        ggplot2::aes(sample = .std.resid)) +
        ggplot2::geom_qq() +
        ggplot2::geom_qq_line(linetype="dashed") +
        ggplot2::labs(title = "Normal Q-Q",
            x = "Theoretical quantiles", 
            y = "Observed quantiles")
    itemPlots[[2]] <- gQQ
  }
  
  # item 3 "ls"
  if (3 %in% items) {
    gSL = ggplot2::ggplot(afit, 
                          ggplot2::aes(x = .fitted, 
                                      y = sqrt(abs(.std.resid)))) +
      ggplot2::geom_point() +
      ggplot2::geom_smooth(method="loess", se = FALSE, formula='y~x') +
      ggplot2::labs(title="Scale-Location",
          x = "Fitted value", 
          y = expression(sqrt(abs("Standard Residual")))
      )
    itemPlots[[3]] <- gSL
  }

  # item 4 "hist"
  if (4 %in% items) {
    gHI =  ggplot2::ggplot(afit) +
    ggplot2::geom_histogram(
      ggplot2::aes(x=.std.resid,
                   y=ggplot2::after_stat(density)), 
      fill="lightgray", color="black", bins=30) +
    ggplot2::geom_function(fun = dnorm, 
                  args = list(mean = 0, 
                              sd = 1),
                  linetype="dashed") +
    ggplot2::labs(title="Histogram of Residuals",
         x="Residuals",
         y="Density")
    itemPlots[[4]] <- gHI
  }
    
  # item 5 "lev"
  if (5 %in% items) {
    gRH = ggplot2::ggplot(afit, 
                          ggplot2::aes(x=.hat, y = .std.resid))+
      ggplot2::geom_point() +
      ggplot2::geom_hline(ggplot2::aes(yintercept=0), linetype="dashed")+
      ggplot2::geom_smooth(method="loess", se = FALSE, formula='y~x') +
      ggplot2::labs(title="Residuals vs Leverage",
          x = "Leverage", 
          y = "Standardized Residuals")
    itemPlots[[5]] <- gRH
  }
  
  # item 6 "cookl"
  if( 6 %in% items) {
    gCH = ggplot2::ggplot(afit, ggplot2::aes(x = .hat/(1-.hat), y = .cooksd)) +
    ggplot2::geom_point() +
    ggplot2::labs(title="Cook's Distance vs Leverage/(1-Leverage)",
         x = "Leverage/(1-Leverage)", 
         y = "Cook's distance")
  
    lapply(0:7, 
         function(i) gCH <<- gCH + 
           ggplot2::geom_abline(aes(slope=i, intercept=0), linetype="dashed") 
    )
    itemPlots[[6]] <- gCH
  }
  
  # item 7 "cookd"
   if (7 %in% items) {
     gCD = ggplot2::ggplot(afit,
                        ggplot2::aes(x = seq_along(.cooksd), y = .cooksd)) +
            ggplot2::geom_col() +
            ggplot2::labs(title="Cook's Distance",
                x = "Obs number", 
                y = "Cook's distance")
    itemPlots[[7]] <- gCD
  }

  # item 8 'index vs hat'
  if (8 %in% items){
      afiti = dplyr::mutate(afit, ind = 1:nrow(afit))
      maxind = dplyr::slice(
        dplyr::arrange(afiti, dplyr::desc(.hat)),
        1:3)
    gIH = ggplot2::ggplot(afiti) +
      ggplot2::geom_point(ggplot2::aes(ind, .hat)) +
      ggplot2::geom_text(data=maxind, 
      ggplot2::aes(x=ind, y=.hat, label=ind),
            vjust=1) +
      ggplot2::labs(title="Leverage vs Index",
         x = "Index", 
         y = "Leverage (.hat)")
    itemPlots[[8]] <- gIH
  }

  # item 9 "yvp"
  if (9 %in% items) {
    nm = ifelse(colnames(afit)[1] == ".rownames", 
                colnames(afit)[2], 
                colnames(afit)[1])
    response = dplyr::pull(afit,nm)
    fitted = dplyr::pull(afit, .fitted)
    gYP =  ggplot2::ggplot(afit) +
      ggplot2::geom_point(
      ggplot2::aes(x=response, y=.fitted) ) +
      ggplot2::geom_abline(ggplot2::aes(slope=1, intercept=0),
                        color="red") +
      ggplot2::labs(title=paste0(nm," vs Fitted"),
                  x=nm,
                  y="Fitted")
    itemPlots[[9]] <- gYP
  }

  # item 10 "Tukey test"
  if (10 %in% items) {
    gTT = GGally::ggally_blank()
    if(10 %in% items) {
      J = Tukey_test(.data)
      gTT = patchwork::wrap_table(J)
    }
    itemPlots[[10]] <- gTT
  }


# item 11 "bl"
  if (11 %in% items) {
    gB = GGally::ggally_blank()
    itemPlots[[11]] <- gB
  }
  

  # Validate requested indices
  if (!all(items %in% seq_along(itemPlots))) {
    rlang::abort("`items` must be integers between 1 and 11.")
  }
  # Subset with SINGLE brackets [ ] so P is ALWAYS a list of plots
  # Works identically whether length(items) == 1 or length(items) > 1
  P <- itemPlots[items]
  
  P <- Filter(function(x) inherits(x, c("gg", "ggplot", "grob")), P)

  if (length(P) == 0) {
    rlang::abort("No valid residual plots were generated for the selected `items`.")
  }

  # layout 
  return(
    patchwork::wrap_plots(plots=P, ...)
  )
}

#' Tukey_test
#' 
#' Tukey test of curvature in linear regression models
#'
#' @param .data an lm() regression object
#' @param fmt character c("gt", "summary"), default "gt"
#' @return a list;
#'      summary a data frame with the variables, statistics and p-values
#'      gt a gt table with the same
#' 
#' @importFrom car residualPlots
#' @importFrom rlang .data
#'  
#' @export
#' @examples
#' fit = lm(mpg~hp, data=mtcars)
#' Tukey_test(fit, fmt = "summary")
#' Tukey_test(fit)
#'
Tukey_test = function (.data, fmt = c("gt", "summary")) {

  fmt = match.arg(fmt)

  # Force the model call to contain the actual dataframe, not just the name
  # This prevents stats::update() from searching the environment for the data
  if (!is.null(.data$model)) {
    .data$call$data <- .data$model 
  } else {
    # Fallback if the user ran lm(..., model = FALSE)
    .data$call$data <- stats::model.frame(.data)
  }
  
  TT = tryCatch({
    temp = data.frame(car::residualPlots(.data, plot=FALSE, tests=FALSE))
    temp = tibble::rownames_to_column(temp, var="Variable")
    dplyr::rename(temp, p.value = .data$`Pr...Test.stat..`)
  },
   error = function (e) {
    data.frame(Message = "Model not supported")
   }
  )
 
  # return for model not supported
  if ( "Message" %in% names(TT) ){
    if (fmt == "summary") { return(TT) }
    if (fmt =="gt") {
      return(gt::gt(TT) |>
        gt::tab_options(column_labels.hidden = TRUE))
    }
  }
   
  # Normal return for successfully computed Tukey tests
  if (fmt == "summary") {
    return(TT)
  } else if (fmt =="gt") {
    TTgt = gt_add_significance(TT) |> 
      gt::tab_header(title="Tukey test of curvature")
    return(TTgt)
  }
}
  
