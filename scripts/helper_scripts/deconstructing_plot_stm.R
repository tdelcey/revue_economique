source(here::here("scripts", "paths_and_packages.R"))
source(here::here("scripts", "producing_results", "_functions_for_tm.R"))


structured_topic_model <- readRDS(here(intermediate_data_path, "structured_topic_model.rds")) 

# covariate
corpus_in_stm <- readRDS(here::here(intermediate_data_path, "corpus_in_stm.rds"))

vars <- corpus_in_stm$meta %>%
  select(has_female, is_varia) %>%
  colnames()

# formula with interactive effects 

formula_str <- paste("~", paste(vars, collapse = " + "), 
                     "+ s(year)")

formula_obj <- as.formula(formula_str)



metadata <- corpus_in_stm$meta %>% as_tibble %>% 
  mutate(year = as.numeric(year),
         has_female = as.factor(has_female),
         is_varia = as.factor(is_varia),
         is_varia = relevel(is_varia, ref = "1")
  )

levels(metadata$is_varia)
levels(metadata$has_female)

estimate_effect <- estimateEffect(formula_obj,
                                  structured_topic_model,
                                  metadata = metadata,
                                  documents = corpus_in_stm$documents,
                                  uncertainty = "Global",
                                  nsims = 25)

# plot.estimateEffect

plot.estimateEffect(estimate_effect, covariate = "year", 
                    model = structured_topic_model,
                    method = "continuous", 
                    topic = c( 35, 29),
                    labeltype = "frex",
                    npoints = length(1969:2021))

  
# a lot of things happens in produce_cmatrix and simBetas
# let's dig into them

# produce_cmatrix 
# c matrix is composed of cdata and cmatrix


# cdata is a data.frame with the name of the covariate of interest

types <- lapply(estimate_effect$data, function(x) class(x)[1])
types <- unlist(types[estimate_effect$varlist]) 

covariateofinterest <- which(estimate_effect$varlist=="year")

controls <- which(estimate_effect$varlist!="year")

npoints <- length(1969:2021)
method <- "continuous"

if(method=="continuous") {
  if (types[covariateofinterest] == "character" |
      types[covariateofinterest] == "factor")
    stop("Covariate of interest must be numeric")
  if (types[covariateofinterest] == "numeric" |
      types[covariateofinterest] == "integer")
    cdata <-
      base::data.frame(seq(
        min(estimate_effect$data[["year"]]),
        max(estimate_effect$data[["year"]]),
        length.out = npoints
      ))
  names(cdata) <- "year"
}

if(length(controls)>0){
  for(i in 1:length(controls)){
    cdata[,estimate_effect$varlist[controls[i]]] <- stm:::outputdata(types[controls[i]], estimate_effect$data)
  }
}

# design matrix 

# the model matrix 'mm' is matrix of covariates, each row is an observation and each column is a covariate

mf <- model.frame(~has_female + is_varia + s(year), data = estimate_effect$data)

# sum rows except the value of the two first col
base::rowSums(mf[, -c(1, 2)])


# check spline 

mt <- attr(mf, "terms")
mm <- model.matrix(mt, mf)
contrasts <- attr(mm,"contrasts")
xlevels <- stats::.getXlevels(mt,mf)

# 'new mf' is a generic function that return a data.frame with the covariates of interest needed for the model matrix

newmf <- model.frame(mt, cdata, xlev=xlevels)

base::rowSums(newmf[, -c(1, 2)])


# x is the new model matrix with npoints rows and the covariates of interest year as new column

X <- model.matrix(mt, newmf, contrasts.arg = contrasts)


cthis <- list(cdata = cdata, cmatrix = X)

cdata <- cthis$cdata
cmat <- cthis$cmatrix


# simulating data with stm::simBetas()

simbetas <- stm:::simBetas(parameters = estimate_effect$parameters,
                           nsims = 100)

# deconstructing simBetas()

# simulate 100 estimates for 13 covariates for one topic and one regression

stm:::rmvnorm(
  n = 100,
  mu = estimate_effect$parameters[[1]][[1]]$est,
  Sigma = estimate_effect$parameters[[1]][[1]]$vcov
)


# now simulate 100 estimates for one topics and all 25 regressions

lapply(estimate_effect$parameters[[1]], function(x)
    stm:::rmvnorm(
      n = 100,
      mu = x$est,
      Sigma = x$vcov
    ))
  
# now simulate 100 estimates for all topics and all 25 regressions
# in total 100 * 25 = 2500 estimates for each topic and for each covariates

simbetas <- list()

for (i in 1:length(estimate_effect$parameters)) {
  simbetas[[i]] <- do.call(rbind, lapply(estimate_effect$parameters[[i]], function(x)
    stm:::rmvnorm(
      n = 100,
      mu = x$est,
      Sigma = x$vcov
    )))
}


# find offset for the confidence interval
# q: what is it ? 
# a: it is the quantile of the distribution of the estimates

offset <- (1-0.95)/2

# stm:::plotContinuous


#What are the unique values of the covariate we are going to plot over?
uvals <- cdata[,"year"]


#For each topic, 
# 1. Take simulate values, 
# 2. calculate the conditional expectation for each simulated value,
# 3. calculate the mean for each point 
# 4. calculate the confidence interval (cumulative distribution function of the simulated values for each point)

  
means = list()
cis = list()
topics <- estimate_effect$topics 


for(i in 1:length(topics)){
  #Simulate values
  sims <- cmat%*%t(simbetas[[which(estimate_effect$topics==topics[[i]])]])
  #Find means and cis
  means[[i]] <- rowMeans(sims)
  cis[[i]] = apply(sims,1, function(x) quantile(x, c(offset,1-offset)))
}

# select first row of sims


rowSums(cmat)

nrow(cmat)
ncol(cmat)
nrow(simbetas[[1]])
ncol(simbetas[[1]])

sims <- cmat%*%t(simbetas[[which(estimate_effect$topics==topics[[i]])]])
rowMeans(sims)

apply(sims, 1, function(x) quantile(x, c(offset, 1-offset)))

apply(sims,1, function(x) quantile(x, c(offset,1-offset)))


ncol(sims)
nrow(sims)

cmat[, 4][[1]] * simbetas[[1]][[4]]


sims %>% as_tibble %>% view

# tidystm 
# 
# cthis <- stm:::produce_cmatrix(
#   prep = estimate_effect,
#   covariate = "year",
#   method = "continuous",
#   cov.value1 = "1",
#   cov.value2 = "1",
#   npoints = length(1969:2021)
# )
# 
# 
# simbetas <- stm:::simBetas(parameters = estimate_effect$parameters, nsims = 100)
# 
# uvals <- cthis$cdata[["year"]]
# offset <- (1 - .95) / 2
# 
# labels <- stm:::createLabels(
#   labeltype = "prob",
#   covariate = "year",
#   method = "continuous",
#   cov.value1 = "1",
#   cov.value2 = "1",
#   model = structured_topic_model,
#   n = 3,
#   topics = estimate_effect$topics,
# )
# 
# sims <- cthis$cmatrix %*% t(simbetas[[which(estimate_effect$topics == 1)]])
# 
# nrow(cthis$cmatrix)
# ncol(cthis$cmatrix)
# nrow(simbetas[[1]])
# ncol(simbetas[[1]])
# 
# 
# 
# out_inner <- data.frame(
#   method = "continuous",
#   topic = 1,
#   covariate = "year",
#   covariate.value = uvals,
#   estimate = apply(sims, 1, mean),
#   std.error = apply(sims, 1, sd),
#   ci.level = .95,
#   ci.lower = apply(sims, 1, quantile, probs = offset),
#   ci.upper = apply(sims, 1, quantile, probs = (1 - offset)),
#   label = labels[which(estimate_effect$topics == 1)]
# )



# extract.estimateEffect <- function(x, covariate, model = NULL,
#                                    topics = x$topics,
#                                    method = "pointestimate",
#                                    cov.value1 = NULL, cov.value2 = NULL,
#                                    moderator = NULL, moderator.value = NULL,
#                                    npoints = 100, nsims = 100, ci.level = .95,
#                                    custom.labels = NULL, labeltype = "numbers",
#                                    n = 7, frexw = .5) {
#   
#   cthis <- stm:::produce_cmatrix(prep = x,
#                                  covariate = covariate,
#                                  method = method,
#                                  cov.value1 = cov.value1,
#                                  cov.value2 = cov.value2,
#                                  moderator = moderator,
#                                  moderator.value = moderator.value)
#   
#   simbetas <- stm:::simBetas(parameters = x$parameters,
#                              nsims = nsims)
#   
#   uvals <- cthis$cdata[[covariate]]
#   offset <- (1 - ci.level) / 2
#   labels <- stm:::createLabels(labeltype = labeltype,
#                                covariate = covariate,
#                                method = method,
#                                cdata = cthis$cdata,
#                                cov.value1 = cov.value1,
#                                cov.value2 = cov.value2,
#                                model = model,
#                                n = n,
#                                topics = x$topics,
#                                custom.labels = custom.labels,
#                                frexw = frexw)
#   
#   out <- lapply(topics, function(i) {
#     
#     sims <- cthis$cmatrix %*% t(simbetas[[which(x$topics == i)]])
#     
#     if (method == "difference") {
#       
#       diff <- sims[1, ] - sims[2, ]
#       out_inner <- data.frame(method = method,
#                               topic = i,
#                               covariate = covariate,
#                               covariate.value = paste0(cov.value1, "-", cov.value2),
#                               estimate = mean(diff),
#                               std.error = sd(diff),
#                               ci.level = ci.level,
#                               ci.lower = quantile(diff, offset),
#                               ci.upper = quantile(diff, 1 - offset),
#                               label = labels[which(x$topics == i)])
#       
#     } else {
#       
#       out_inner <- data.frame(method = method,
#                               topic = i,
#                               covariate = covariate,
#                               covariate.value = uvals,
#                               estimate = apply(sims, 1, mean),
#                               std.error = apply(sims, 1, sd),
#                               ci.level = ci.level,
#                               ci.lower = apply(sims, 1, quantile, probs = offset),
#                               ci.upper = apply(sims, 1, quantile, probs = (1 - offset)),
#                               label = labels[which(x$topics == i)])
#       
#     }
#     
#     if (!is.null(moderator)) {
#       out_inner$moderator <- moderator
#       out_inner$moderator.value <- moderator.value
#     }
#     
#     rownames(out_inner) <- NULL
#     return(out_inner)
#     
#   })
#   out <- do.call("rbind", out)
#   
#   return(out)
# }