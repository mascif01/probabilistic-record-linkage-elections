# --------------------------
# European Elections Record Linkage
# lazio 2014-2019 Analysis
# --------------------------

library(dplyr)
library(RecordLinkage)
library(stringi)
library(ggplot2)
library(stringdist)


# --------------------------
# 1. Data Loading & Preparation
# --------------------------

# Loading the 2019 data
df2019 <- read.table("europee-20190526.txt", header = TRUE, sep = ";", 
                     quote = "\"", dec = ".", na.strings = c("", "NA"),
                     stringsAsFactors = FALSE) %>%
  select(-DATA_ELEZIONE, -TIPO_ELEZIONE)  # Remove unnecessary columns

# Loading the 2014 data
df2014 <- read.table("europee-20140525.txt", header = TRUE, sep = ";",
                     quote = "\"", dec = ".", na.strings = c("", "NA"),
                     stringsAsFactors = FALSE)

# --------------------------
# 2. Defining the subset for Lazio 
# --------------------------

lazio2019 <- df2019 %>% filter(REGIONE == "LAZIO")
lazio2014 <- df2014 %>% filter(REGIONE == "LAZIO")

cat("2014 lazio observations:", nrow(lazio2014), "\n",
    "2019 lazio observations:", nrow(lazio2019), "\n")
#2014 lazio observations: 4158 
#2019 lazio observations: 5670


# --------------------------
# 3. "COMUNE" variable Standardization
# --------------------------

length(table(lazio2014$COMUNE))
length(table(lazio2019$COMUNE))
# they have the same length of 378, so we can directly check if modalities change 

# Checking if "COMUNE" names are identical between years
identical(
  sort(unique(lazio2014$COMUNE)), 
  sort(unique(lazio2019$COMUNE))
)#true, so they're identical


# --------------------------
# 4. "LISTA" variable Standardization
# --------------------------

length(table(lazio2014$LISTA))
length(table(lazio2019$LISTA))
#we see that the modalities are different as I have length 11 and 15

table(lazio2014$LISTA)
table(lazio2019$LISTA)


# Definition of the function to clear the names of the modalities and make them easily comparable (no double space, no simbols..)
clean_lista <- function(x) {
  x2 <- toupper(x)                                   # tutto maiuscolo
  x2 <- stri_trans_general(x2, "Latin-ASCII")        # togli accenti
  x2 <- gsub("[[:punct:]]", " ", x2)                 # punteggiatura → spazio
  x2 <- gsub("\\s+", " ", x2)                        # spazi multipli → uno solo
  trimws(x2)                                         # elimina spazi estremi
}

# Adding the clean column to both datasets
lazio2014 <- lazio2014 %>%
  mutate(LISTA_CLEAN = clean_lista(LISTA))

lazio2019 <- lazio2019 %>%
  mutate(LISTA_CLEAN = clean_lista(LISTA))

# Verifying cleared names and distance of Levenshtein, which is a string metric for measuring the difference between two sequences 
lista14 <- sort(unique(lazio2014$LISTA_CLEAN))
lista14
lista19 <- sort(unique(lazio2019$LISTA_CLEAN))
lista19
#so far we have just copied the modalities in the new column LISTA_CLEAN, but now the names are comparable 

D <- stringdistmatrix(lista14, lista19, method = "lv")
D 
#matrix of the distances (the smaller the distance, the closer the strings)

#For each 2014 party, finds the closest 2019 match
suggestions <- apply(D, 1, function(r) lista19[which.min(r)])
suggestions

#Lists 2014 parties, their closest 2019 matches, and distances
candidates <- data.frame(
  from2014 = lista14,
  to2019   = suggestions,
  dist     = apply(D, 1, min)
) %>% arrange(dist)
print(candidates)
#with this formula we wanted to check, for each modality in the 2019 dataset, the "nearest" modality in the 2014 dataset (further analysis will be needed)

#                               from2014               to2019 dist
#1                             FORZA ITALIA         FORZA ITALIA    0
#2                      PARTITO DEMOCRATICO  PARTITO DEMOCRATICO    0
#3                           SCELTA EUROPEA          FORZA NUOVA    9  #suspicious
#4                           IO CAMBIO MAIE         FORZA ITALIA   10
#5                        ITALIA DEI VALORI         FORZA ITALIA   12
#6                  NUOVO CENTRO DESTRA UDC   MOVIMENTO 5 STELLE   14
#7        MOVIMENTO 5 STELLE BEPPEGRILLO IT   MOVIMENTO 5 STELLE   15
#8               VERDI EUROPEI GREEN ITALIA    FRATELLI D ITALIA   15  #suspicious
#9               L ALTRA EUROPA CON TSIPRAS         EUROPA VERDE   18
#10    FRATELLI D ITALIA ALLEANZA NAZIONALE    FRATELLI D ITALIA   19
#11 LEGA NORD DIE FREIHEITLICHEN BASTA EURO LEGA SALVINI PREMIER   27

# Some modalities need to be codified manually as the distance was inefficient 
recode_map <- c(
  "VERDI EUROPEI GREEN ITALIA"             = "EUROPA VERDE",
  "L ALTRA EUROPA CON TSIPRAS"             = "LA SINISTRA",
  "FRATELLI D ITALIA ALLEANZA NAZIONALE"   = "FRATELLI D ITALIA",
  "LEGA NORD DIE FREIHEITLICHEN BASTA EURO"= "LEGA SALVINI PREMIER",
  "SCELTA EUROPEA"                         = "+EUROPA - ITALIA IN COMUNE - PDE ITALIA"
)

lazio2014 <- lazio2014 %>%
  mutate(LISTA_FINAL = recode(LISTA_CLEAN, !!!recode_map, .default = LISTA_CLEAN))
table(lazio2014$LISTA_FINAL)

lazio2019 <- lazio2019 %>%
  mutate(LISTA_FINAL = recode(LISTA_CLEAN, !!!recode_map, .default = LISTA_CLEAN))
table(lazio2019$LISTA_FINAL)


# Since there are still different modalities (as in the 2019 dataset there were totally 15 modalities and not 11), it is possible to filter only for the common ones now that they have been checked and remove all the modalities that were not associated to anything

common_lists <- intersect(
  unique(lazio2014$LISTA_FINAL),
  unique(lazio2019$LISTA_FINAL)
)

lazio14_linkable <- lazio2014 %>% filter(LISTA_FINAL %in% common_lists)
lazio19_linkable <- lazio2019 %>% filter(LISTA_FINAL %in% common_lists)

# Final check
setdiff(unique(lazio14_linkable$LISTA_FINAL),
        unique(lazio19_linkable$LISTA_FINAL))
setdiff(unique(lazio19_linkable$LISTA_FINAL),
        unique(lazio14_linkable$LISTA_FINAL))
# character(0) --> no more differences


df2014 <- lazio14_linkable %>% filter(PROVINCIA == c("RIETI"))
df2019 <- lazio19_linkable %>% filter(PROVINCIA == c("RIETI"))


# 1. Introducing Missing values in COMUNE and LISTA_FINAL isolating for only these four variables (two for every dataset)

#attempt to see if the algorithm works
set.seed(123)
lazio2014miss <- lazio2014 %>%
  mutate(COMUNE = ifelse(runif(n()) < 0.30, NA, COMUNE))

lazio2019miss <- lazio2019 %>%
  mutate(COMUNE = ifelse(runif(n()) < 0.30, NA, COMUNE))


lazio2014miss <- lazio2014miss %>%
  mutate(LISTA_FINAL = ifelse(runif(n()) < 0.30, NA, LISTA_FINAL))

lazio2019miss <- lazio2019miss %>%
  mutate(LISTA_FINAL = ifelse(runif(n()) < 0.30, NA, LISTA_FINAL))


lazio2014miss <- lazio2014miss %>% select(COMUNE, LISTA_FINAL)
lazio2019miss <- lazio2019miss %>% select(COMUNE, LISTA_FINAL)


miss2014 <- lazio2014miss %>% filter(COMUNE %in% c("COLONNA", "VENTOTENE"))
miss2019 <- lazio2019miss %>% filter(COMUNE %in% c("COLONNA", "VENTOTENE"))

str(miss2014) #15 obs 
str(miss2019) #22 obs 

#2. Defining the Yab comparison matrix, that in this case should be a 15x22 matrix.
#using the compare.linkage formula, though, is possible to get a dataset that has a number of rows that corresponds to the dimension that the matrix should have had, which is 15x22 =330

Ycomp_matrix <- compare.linkage(
  miss2014, miss2019,
  blockfld = FALSE#,     #we are not doing blocking
  #strcmp = c("COMUNE", "LISTA_FINAL")
  )  
Ycomp_matrix$pairs
#has 330 rows which correspond to the dimension that the matrix needed to have, but even for the few cases where actually there was a match, it does not show. 
#that is because the function doesn't do it automatically
#moreover, for the lines of the original dataset where a missing was present, now it shows NA
#so there're two things to work on 

# a) substitute the missing with 0 such that in the output, instead of NA, the function gives back 0, meaning that the two values are different (as one is missing though there is no way of knowing)
miss2014[is.na(miss2014)] <- 0  # Substitues the NAs with 0
miss2019[is.na(miss2019)] <- 0

# b) implement the is_match voice such that is shows TRUE if both COMUNE and LISTA_FINAL show value 1 and FALSE otherwise (so for the three cases 00, 01, 10 and this does include the cases where there was a missing)
#now let's re run the function and see if the changes were correctly applied
Ycomp_matrix <- compare.linkage(
  miss2014, miss2019,
  blockfld = FALSE
)  
Ycomp_matrix$pairs$is_match <- ifelse(
  Ycomp_matrix$pairs$COMUNE == 1 & Ycomp_matrix$pairs$LISTA_FINAL == 1,
  TRUE,
  FALSE
)

Ycomp_matrix$pairs 
table(Ycomp_matrix$pairs$is_match)
#---> shows true 15 times and looking at miss2014 and miss2019, these were actually 15 1-1 matches 
#so far so good 

#alternative to visualize it more clearly 
comparisons <- Ycomp_matrix$pairs[, c("COMUNE", "LISTA_FINAL")]
comparisons
comparisons[330,]
comparisons[3,]
comparisons[166,]


#3. EM algorithm
# checking for NAs in the columns (an eventual error commited priorly)
sum(is.na(Ycomp_matrix$pairs$COMUNE))
sum(is.na(Ycomp_matrix$pairs$LISTA_FINAL))
#ok there aren't

# EM algorithm with notes
em_record_linkage <- function(comparisons, max_iter = 100, tol = 1e-6, verbose = TRUE) {
  #Parameters initialization like in slides 12-13
  #max 100 repetitions
  #tol is used for the epsilon (breaking point of the M step)
  #verbose = TRUE prints the outputs of the iterations
  
  m <- pmax(pmin(rep(0.9, ncol(comparisons)), 0.99), 0.01)  
  #  Prob. distribution of Yab under MATCH old (so initial value) --> values forced in [0.01, 0.99] to avoid zeros
  
  u <- pmax(pmin(rep(0.1, ncol(comparisons)), 0.99), 0.01)  
  #  Prob. distribution of Yab under UNMATCH old (so initial value) --> values forced in [0.01, 0.99] to avoid zeros
  
  p <- 0.5 
  #Prob. a priori of match old (initial value)
  
  delta_post <- matrix(0.5, nrow = nrow(comparisons)) 
  #delta of t+1 gained after the E step ---> a post value
  
  
  # creating a list to save parameters' history
  params_history <- list() 
  
  for (iter in 1:max_iter) {
    
    # E-step: computing delta_post 
    
    for (i in 1:nrow(comparisons)) {
      y <- comparisons[i, ]
      obs <- !is.na(y)
      
      # computing the likelihood with numeric stabilization to avoid zeros 
      safe_m <- pmax(pmin(m[obs], 0.99), 0.01)
      safe_u <- pmax(pmin(u[obs], 0.99), 0.01)
      
      m_prob <- prod(safe_m^y[obs] * (1 - safe_m)^(1 - y[obs]))
      u_prob <- prod(safe_u^y[obs] * (1 - safe_u)^(1 - y[obs]))
      
      # avoiding division for zeros
      denominator <- p * m_prob + (1 - p) * u_prob
      if (denominator == 0) {
        delta_post[i] <- 0.5  # neutral value in case of error
      } else {
        delta_post[i] <- (p * m_prob) / denominator
      }
    }
    
    # M-step: parameters adjournment
    
    # initializing two vectors of zeros with length = number of columns
    m_new <- numeric(ncol(comparisons))
    u_new <- numeric(ncol(comparisons))
    
    for (j in 1:ncol(comparisons)) {
      valid <- !is.na(comparisons[, j])
      
      # numerical stabilization of divisions
      sum_m <- sum(delta_post[valid])
      sum_u <- sum(1 - delta_post[valid])
      
      m_new[j] <- ifelse(sum_m > 0, 
                         sum(delta_post[valid] * comparisons[valid, j]) / sum_m, 
                         m[j])
      
      u_new[j] <- ifelse(sum_u > 0,
                         sum((1 - delta_post[valid]) * comparisons[valid, j]) / sum_u,
                         u[j])
    }
    
    p_new <- mean(delta_post, na.rm = TRUE)
    
    # saving the parameters of the current iteration
    params_history[[iter]] <- list(
      iter = iter,
      m = m,
      u = u,
      p = p
    )
    # Convergence 
    delta <- max(abs(c(m_new - m, u_new - u, p_new - p)))
    if (is.na(delta)) stop("Errore di convergenza: delta NA")
    
    if (verbose) cat(sprintf("Iter %d: p=%.3f m=[%s] u=[%s] delta=%.6f\n",
                             iter, p_new, 
                             paste(round(m_new, 3), collapse = ","), 
                             paste(round(u_new, 3), collapse = ","), 
                             delta))
    
    if (delta < tol) break
    m <- pmax(pmin(m_new, 0.99), 0.01)  # keeping values in the acceptable range [0.01, 0.99]
    u <- pmax(pmin(u_new, 0.99), 0.01)
    p <- p_new
  }
  
  # computation of the r wheights
  r_weights <- apply(comparisons, 1, function(y) {
    obs <- !is.na(y)
    safe_m <- pmax(pmin(m[obs], 0.99), 0.01)
    safe_u <- pmax(pmin(u[obs], 0.99), 0.01)
    
    prod(safe_m^y[obs] * (1 - safe_m)^(1 - y[obs])) / #r(y) as ratio between m(y) and u(y)
      prod(safe_u^y[obs] * (1 - safe_u)^(1 - y[obs]))
  })
  
  # making the list as a dataframe
  params_df <- do.call(rbind, lapply(params_history, function(x) {
    data.frame(
      iter = x$iter,
      m1 = x$m[1],  # first column value (es. "COMUNE")
      m2 = x$m[2],  # second column value (es. "LISTA_FINAL")
      u1 = x$u[1],
      u2 = x$u[2],
      p = x$p
    )
  })) 
  return(list(
    m = m,
    u = u,
    p = p,
    delta_post = delta_post,
    r_weights = r_weights,
    params_history = params_df
  ))
}


# execution of the algorithm
set.seed(123)
result <- em_record_linkage(as.matrix(comparisons), max_iter = 100, tol = 1e-4)
print(result$params_history)



# assigning results to the matrix 
Ycomp_matrix$pairs$delta_post <- result$delta_post
Ycomp_matrix$pairs$r_weight <- result$r_weights

#4 r combinations: 0-0, 0-1, 1-0 and 1-1
table(result$r_weights) 

#final evaluation
r <- result$r_weights
r[1] #2.525509
comparisons[1,] #COMUNE 1 and LISTA 0

r[3] #3.83663
comparisons[3,] #COMUNE 1 and LISTA 1

r[13] #0.1724643
comparisons[13,] #COMUNE 0 and LISTA 0

r[21] # 0.2619994
comparisons[21,] #COMUNE 0 and LISTA 1 

#comments on that:
#In record linkage, a variable is more informative when:
  
  #It discriminates well between matches and non-matches.

  #Its agreement pattern gives strong evidence either for or against a match.

  #The difference between the m-probability (probability of agreement given a true match) and the u-probability (probability of agreement given a non-match) is large.

#In other words:
  
  #A variable is more informative when agreement on it is likely in matches but rare in non-matches.


# Decision areas attempt

# the “comparisons” matrix of size 330×2 is redefined
comparisons <- Ycomp_matrix$pairs[, c("COMUNE", "LISTA_FINAL")]

# the EM results are saved in a new way:
result    <- em_record_linkage(as.matrix(comparisons), max_iter = 100, tol = 1e-4)
m_params  <- result$m          # numeric vector of length 2 as two are the key variables
u_params  <- result$u          # numeric vector of length 2
r_weights <- result$r_weights  # numeric vector of length 330


# ------------------------------------------------------------------------------
#  Fellegi–Sunter Decision Rule (using pre‐computed r_weights)
# ------------------------------------------------------------------------------
define_fs_thresholds_from_r <- function(comparisons,
                                        m_params,
                                        u_params,
                                        r_weights,
                                        lambda_target    = 0.01, #prob of false match
                                        alpha_target = 0.01) { # prob of false unmatch
  #
  # comparisons:   data.frame that incorporates the N x k matrix of 0/1 (field‐by‐field agreements)
  # m_params:      numeric vector length = k (m₁,…,m_k from EM)
  # u_params:      numeric vector length = k (u₁,…,u_k from EM)
  # r_weights:     numeric vector length = N, where r_weights[i] = r(y^{(i)}) = m(y^{(i)})/u(y^{(i)})
  # lambda_target:     allowed total u‐probability for the “Match” region (false‐match budget)
  # alpha_target:  allowed total m‐probability for the “Non‐match” region (false‐unmatch budget)
  #
  
  N <- nrow(comparisons)
  if (length(r_weights) != N) {
    stop("Length of r_weights must equal number of rows in comparisons.")
  }
  
  # 1. Re‐compute m(y) and u(y) for each pair i = 1..N
  #    (We need these for “summing up u_sorted[1:m]” and “m_sorted[u:N]”.)
  m_vals <- numeric(N)
  m_vals
  u_vals <- numeric(N)
  u_vals
  
  for (i in seq_len(N)) {
    y_i <- as.numeric(comparisons[i, ])  # convert to numeric if data.frame
    # m(y_i) = ∏_j [ m_j^y_ij * (1 - m_j)^(1 - y_ij ) ]
    m_vals[i] <- prod((m_params ^ y_i) * ((1 - m_params) ^ (1 - y_i)))
    # u(y_i) = ∏_j [ u_j^y_ij * (1 - u_j)^(1 - y_ij ) ]
    u_vals[i] <- prod((u_params ^ y_i) * ((1 - u_params) ^ (1 - y_i)))
  }
  
  # 2. Use the supplied r_weights as r_vals (instead of recomputing m_vals/u_vals)
  r_vals <- r_weights
  
  # 3. Sort all indices in decreasing order of r_vals
  order_desc <- order(r_vals, decreasing = TRUE)
  r_sorted   <- r_vals[order_desc]
  m_sorted   <- m_vals[order_desc]
  u_sorted   <- u_vals[order_desc]
  
  # 4. Find m_index so that sum_{j=1..m_index} u_sorted[j] >= mu_target
  cum_u <- cumsum(u_sorted)
  if (cum_u[N] < mu_target) {
    # If total sum of all u_sorted < mu_target, push m_index to N
    m_index <- N
  } else {
    m_index <- which(cum_u >= mu_target)[1]
  }
  tau_M <- r_sorted[m_index]
  
  # 5. Find u_index so that sum_{j=u_index..N} m_sorted[j] >= alpha_target.
  #    We can get that by reversing m_sorted and doing a cumsum from the bottom.
  m_rev      <- rev(m_sorted)
  cum_m_rev  <- cumsum(m_rev)
  if (cum_m_rev[N] < alpha_target) {
    # If total sum of m_sorted < alpha_target, set u_index = 1 (most conservative)
    u_index <- 1
  } else {
    r_rev_idx <- which(cum_m_rev >= alpha_target)[1]
    u_index   <- N - (r_rev_idx - 1)
  }
  tau_U <- r_sorted[u_index]
  
  # 6. Assign decision codes in the original (unsorted) order:
  #      1  = “Match”   if r_vals[i] >= tau_M
  #      0  = “Undecided” if tau_U < r_vals[i] < tau_M
  #     -1  = “Non‐match” if r_vals[i] <= tau_U
  decision <- integer(N)
  for (i in seq_len(N)) {
    if (r_vals[i] >= tau_M) {
      decision[i] <-  1   # Match
    } else if (r_vals[i] <= tau_U) {
      decision[i] <- -1   # Non‐match
    } else {
      decision[i] <-  0   # Undecided
    }
  }
  
  # 7. Build output data frame (in the original order)
  results_df <- data.frame(
    m_value  = m_vals,
    u_value  = u_vals,
    r_value  = r_vals,
    decision = decision
  )
  
  return(list(
    tau_M       = tau_M,
    tau_U       = tau_U,
    m_index     = m_index,
    u_index     = u_index,
    sorted_r    = r_sorted,
    sorted_m    = m_sorted,
    sorted_u    = u_sorted,
    decisions   = results_df
  ))
}

#Picking the error‐rate targets. For example:
lambda_target <- 0.03  # Allow up to 3% total u‐probability in “Match” region
alpha_target <- 0.03  # Allow up to 3% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_from_r(
  comparisons   = as.matrix(comparisons),
  m_params      = m_params,
  u_params      = u_params,
  r_weights     = r_weights,
  lambda_target = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
#   -1                        0                  1 
# (number of Non Match) (number of uncertain) (number of match)
#  155                       160                15

#seems to match only the 1-1 kind 

#new attempt for new values of alpha and lambda
lambda_target <- 0.15  # Allow up to 15% total u‐probability in “Match” region
alpha_target <- 0.15  # Allow up to 15% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_from_r(
  comparisons   = as.matrix(comparisons),
  m_params      = m_params,
  u_params      = u_params,
  r_weights     = r_weights,
  lambda_target = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
#nothing changes

lambda_target <- 0.35  # Allow up to 35% total u‐probability in “Match” region
alpha_target <- 0.35  # Allow up to 35% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_from_r(
  comparisons   = as.matrix(comparisons),
  m_params      = m_params,
  u_params      = u_params,
  r_weights     = r_weights,
  lambda_target = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
#again, no changes

#last attempt
lambda_target <- 0.75  # Allow up to 75% total u‐probability in “Match” region
alpha_target <- 0.75  # Allow up to 75% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_from_r(
  comparisons   = as.matrix(comparisons),
  m_params      = m_params,
  u_params      = u_params,
  r_weights     = r_weights,
  lambda_target = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
# no changes at all 

#only two variables are not enough to propose a coherent choice of the the thresholds for the definition of matches and non matches

#Real analysis
set.seed(777)
lazio2014$PROVINCIA[lazio2014$PROVINCIA=="RIETI"] #803 obs
lazio2019$PROVINCIA[lazio2019$PROVINCIA=="RIETI"] #1000 obs

lazio2014miss2 <- lazio2014 %>%
  mutate(COMUNE = ifelse(runif(n()) < 0.30, NA, COMUNE))

lazio2019miss2 <- lazio2019 %>%
  mutate(COMUNE = ifelse(runif(n()) < 0.30, NA, COMUNE))

lazio2014miss2 <- lazio2014miss2 %>%
  mutate(LISTA_FINAL = ifelse(runif(n()) < 0.30, NA, LISTA_FINAL))

lazio2019miss2 <- lazio2019miss2 %>%
  mutate(LISTA_FINAL = ifelse(runif(n()) < 0.30, NA, LISTA_FINAL))


lazio2014miss2 <- lazio2014miss2 %>% select(COMUNE, LISTA_FINAL, PROVINCIA)
lazio2019miss2 <- lazio2019miss2 %>% select(COMUNE, LISTA_FINAL, PROVINCIA)


RIETI2014 <- lazio2014miss2 %>% filter(PROVINCIA == c("RIETI"))
RIETI2019 <- lazio2019miss2 %>% filter(PROVINCIA == c("RIETI"))


str(RIETI2014) #803 obs 
str(RIETI2019) #1095 obs 

RIETI2014 <- RIETI2014[,-3]
RIETI2019 <- RIETI2019[,-3]


#2. Defining the Yab comparison matrix, that in this case should be a 803x1095 matrix.
#using the compare.linkage formula, though, is possible to get a dataset that has a number of rows that corresponds to the dimension that the matrix should have had, which is 803x1095 =879285
Ycomp_matrix2 <- compare.linkage(
  RIETI2014, RIETI2019,
  blockfld = FALSE#,     #we are not doing blocking
  )  
Ycomp_matrix2$pairs

RIETI2014[is.na(RIETI2014)] <- 0  # Substituting all NAs with 0
RIETI2019[is.na(RIETI2019)] <- 0

Ycomp_matrix2 <- compare.linkage(
  RIETI2014, RIETI2019,
  blockfld = FALSE
)  
Ycomp_matrix2$pairs$is_match <- ifelse(
  Ycomp_matrix2$pairs$COMUNE == 1 & Ycomp_matrix2$pairs$LISTA_FINAL == 1,
  TRUE,
  FALSE
)

Ycomp_matrix2$pairs 
table(Ycomp_matrix2$pairs$is_match)
# it seems 10094 match of the 1-1 kind

which(Ycomp_matrix2$pairs$COMUNE == 0 & Ycomp_matrix2$pairs$LISTA_FINAL == 0)
which(Ycomp_matrix2$pairs$COMUNE == 1 & Ycomp_matrix2$pairs$LISTA_FINAL == 1)
which(Ycomp_matrix2$pairs$COMUNE == 0 & Ycomp_matrix2$pairs$LISTA_FINAL == 1)
which(Ycomp_matrix2$pairs$COMUNE == 1 & Ycomp_matrix2$pairs$LISTA_FINAL == 0)


comparisons2 <- Ycomp_matrix2$pairs[, c("COMUNE", "LISTA_FINAL")]
comparisons2
comparisons2[3,]
#  COMUNE LISTA_FINAL
#3      1           0

comparisons2[10647,] 
#     COMUNE LISTA_FINAL
#1133      0           1

comparisons2[1309,] 
#    COMUNE LISTA_FINAL
#1309      0           0

comparisons2[52189,] #1 1
#       COMUNE LISTA_FINAL
#52189      1           1


result2 <- em_record_linkage(as.matrix(comparisons2), max_iter = 100, tol = 1e-4)
print(result2$params_history)
r2 <- result2$r_weights
table(r2)
#
#0.761280206490016  1.00081699135415  4.99624049040434  6.56830734998736 
#  780245             41532             54460              3048 
r2

#to conclude
table(r2)
r2[3] #1.000817
comparisons2[3,] #COMUNE 1 and LISTA 0

r2[1309] #0.7612802
comparisons2[1309,] #COMUNE 0 and LISTA 0

r2[34876] #4.99624
comparisons2[34876,] #COMUNE 0 and LISTA 1

r2[52189] #6.568307
comparisons2[4425,] #COMUNE 1 and LISTA 1 

#the LISTA_FINAL variable is more relevant

#second attempt for the threshold definition
m_params2  <- result2$m          # numeric vector of length 2 as two are the key variables
u_params2  <- result2$u          # numeric vector of length 2
r_weights2 <- result2$r_weights  # numeric vector of length 330

#  Fellegi–Sunter Decision Rule (using pre‐computed r_weights)
# ------------------------------------------------------------------------------
define_fs_thresholds_corrected <- function(comparisons, m_params, u_params, r_weights, 
                                           lambda_target, alpha_target) {
  N <- nrow(comparisons)
  
  # Recompute m(y) and u(y) for stabilization
  m_vals <- numeric(N)
  u_vals <- numeric(N)
  for (i in 1:N) {
    y_i <- comparisons[i, ]
    m_vals[i] <- prod(m_params^y_i * (1 - m_params)^(1 - y_i))
    u_vals[i] <- prod(u_params^y_i * (1 - u_params)^(1 - y_i))
  }
  
  # Sort by r_weights descending
  ord <- order(r_weights, decreasing = TRUE)
  r_sorted <- r_weights[ord]
  m_sorted <- m_vals[ord]
  u_sorted <- u_vals[ord]
  
  # 1. Find match threshold (tau_M)
  cum_u <- cumsum(u_sorted)
  m_index <- if (cum_u[1] > lambda_target) {
    0  # No safe match region
  } else {
    max(which(cum_u <= lambda_target))
  }
  tau_M <- if (m_index > 0) r_sorted[m_index] else Inf
  
  # 2. Find non-match threshold (tau_U)
  # Start from lowest r (end of sorted list)
  cum_m_rev <- cumsum(rev(m_sorted))
  k <- if (cum_m_rev[1] > alpha_target) {
    0  # No safe non-match region
  } else {
    max(which(cum_m_rev <= alpha_target))
  }
  u_index <- if (k > 0) N - k + 1 else N + 1
  tau_U <- if (k > 0) r_sorted[u_index] else -Inf
  
  # Assign decisions
  decision <- ifelse(
    r_weights >= tau_M, 1,  # Match
    ifelse(
      r_weights <= tau_U, -1,  # Non-match
      0  # Undecided
    )
  )
  
  list(
    tau_M = tau_M,
    tau_U = tau_U,
    decisions = data.frame(r_value = r_weights, decision = decision),
    match_region_size = sum(decision == 1),
    nonmatch_region_size = sum(decision == -1)
  )
}


#Picking the error‐rate targets, we can proceed. For example:
lambda_target    <- 0.07  # Allow up to 7% total u‐probability in “Match” region
alpha_target <- 0.07  # Allow up to 7% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_corrected(
  comparisons   = as.matrix(comparisons2),
  m_params      = m_params2,
  u_params      = u_params2,
  r_weights     = r_weights2,
  lambda_target     = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
#        -1                        0                  1 
# (number of Non Match) (number of uncertain) (number of match)
#  780245                     95992               3048
#same as before so far

#trying directly extreme cases
lambda_target    <- 0.90  # Allow up to 90% total u‐probability in “Match” region
alpha_target <- 0.90  # Allow up to 90% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_corrected(
  comparisons   = as.matrix(comparisons2),
  m_params      = m_params2,
  u_params      = u_params2,
  r_weights     = r_weights2,
  lambda_target     = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
#    -1                    0                    1 
# (No match)         (No decision)           (Match)
#  780245               95992                3048
# procedure not ideals for this analysis

#eventually, bearing in mind that 
table(r2)
#
#0.761280206490016  1.00081699135415  4.99624049040434  6.56830734998736 
#  780245             41532             54460              3048 

#it could be possible to force TaU, for example
define_fs_thresholds_corrected <- function(comparisons, m_params, u_params, r_weights, 
                                           lambda_target, alpha_target) {
  N <- nrow(comparisons)
  
  # Recompute m(y) and u(y) for stabilization
  m_vals <- numeric(N)
  u_vals <- numeric(N)
  for (i in 1:N) {
    y_i <- comparisons[i, ]
    m_vals[i] <- prod(m_params^y_i * (1 - m_params)^(1 - y_i))
    u_vals[i] <- prod(u_params^y_i * (1 - u_params)^(1 - y_i))
  }
  
  # Sort by r_weights descending
  ord <- order(r_weights, decreasing = TRUE)
  r_sorted <- r_weights[ord]
  m_sorted <- m_vals[ord]
  u_sorted <- u_vals[ord]
  
  # 1. Find match threshold (tau_M)
  cum_u <- cumsum(u_sorted)
  m_index <- if (cum_u[1] > lambda_target) {
    0  # No safe match region
  } else {
    max(which(cum_u <= lambda_target))
  }
  tau_M <- if (m_index > 0) r_sorted[m_index] else Inf
  
  tau_U <- 2.5
  
  # Assign decisions
  decision <- ifelse(
    r_weights >= tau_M, 1,  # Match
    ifelse(
      r_weights <= tau_U, -1,  # Non-match
      0  # Undecided
    )
  )
  
  list(
    tau_M = tau_M,
    tau_U = tau_U,
    decisions = data.frame(r_value = r_weights, decision = decision),
    match_region_size = sum(decision == 1),
    nonmatch_region_size = sum(decision == -1)
  )
}

lambda_target <- 0.07  # Allow up to 7% total u‐probability in “Match” region
alpha_target <- 0.07  # Allow up to 7% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_corrected(
  comparisons   = as.matrix(comparisons2),
  m_params      = m_params2,
  u_params      = u_params2,
  r_weights     = r_weights2,
  lambda_target     = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
#we actually have values in the no decision --> manually forcing it 
#-1      0      1 
#821777  54460   3048


define_fs_thresholds_corrected <- function(comparisons, m_params, u_params, r_weights, 
                                           lambda_target, alpha_target) {
  N <- nrow(comparisons)
  
  # Recompute m(y) and u(y) for stabilization
  m_vals <- numeric(N)
  u_vals <- numeric(N)
  for (i in 1:N) {
    y_i <- comparisons[i, ]
    m_vals[i] <- prod(m_params^y_i * (1 - m_params)^(1 - y_i))
    u_vals[i] <- prod(u_params^y_i * (1 - u_params)^(1 - y_i))
  }
  
  # Sort by r_weights descending
  ord <- order(r_weights, decreasing = TRUE)
  r_sorted <- r_weights[ord]
  m_sorted <- m_vals[ord]
  u_sorted <- u_vals[ord]
  
  # 1. Find match threshold (tau_M)
  cum_u <- cumsum(u_sorted)
  m_index <- if (cum_u[1] > lambda_target) {
    0  # No safe match region
  } else {
    max(which(cum_u <= lambda_target))
  }
  tau_M <- if (m_index > 0) r_sorted[m_index] else Inf
  
  tau_U <- 1
  
  # Assign decisions
  decision <- ifelse(
    r_weights >= tau_M, 1,  # Match
    ifelse(
      r_weights <= tau_U, -1,  # Non-match
      0  # Undecided
    )
  )
  
  list(
    tau_M = tau_M,
    tau_U = tau_U,
    decisions = data.frame(r_value = r_weights, decision = decision),
    match_region_size = sum(decision == 1),
    nonmatch_region_size = sum(decision == -1)
  )
}

lambda_target <- 0.07  # Allow up to 7% total u‐probability in “Match” region
alpha_target <- 0.07  # Allow up to 7% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_corrected(
  comparisons   = as.matrix(comparisons2),
  m_params      = m_params2,
  u_params      = u_params2,
  r_weights     = r_weights2,
  lambda_target     = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
#    -1                   0                      1 
# (No match)         (No decision)           (Match)
#   780245               95992                 3048
table(r2)

define_fs_thresholds_corrected <- function(comparisons, m_params, u_params, r_weights, 
                                           lambda_target, alpha_target) {
  N <- nrow(comparisons)
  
  # Recompute m(y) and u(y) for stabilization
  m_vals <- numeric(N)
  u_vals <- numeric(N)
  for (i in 1:N) {
    y_i <- comparisons[i, ]
    m_vals[i] <- prod(m_params^y_i * (1 - m_params)^(1 - y_i))
    u_vals[i] <- prod(u_params^y_i * (1 - u_params)^(1 - y_i))
  }
  
  # Sort by r_weights descending
  ord <- order(r_weights, decreasing = TRUE)
  r_sorted <- r_weights[ord]
  m_sorted <- m_vals[ord]
  u_sorted <- u_vals[ord]
  
  # 1. Find match threshold (tau_M)
  cum_u <- cumsum(u_sorted)
  m_index <- if (cum_u[1] > lambda_target) {
    0  # No safe match region
  } else {
    max(which(cum_u <= lambda_target))
  }
  tau_M <- if (m_index > 0) r_sorted[m_index] else Inf
  
  tau_U <- 1.01
  
  # Assign decisions
  decision <- ifelse(
    r_weights >= tau_M, 1,  # Match
    ifelse(
      r_weights <= tau_U, -1,  # Non-match
      0  # Undecided
    )
  )
  
  list(
    tau_M = tau_M,
    tau_U = tau_U,
    decisions = data.frame(r_value = r_weights, decision = decision),
    match_region_size = sum(decision == 1),
    nonmatch_region_size = sum(decision == -1)
  )
}

lambda_target <- 0.07  # Allow up to 7% total u‐probability in “Match” region
alpha_target <- 0.07  # Allow up to 7% total m‐probability in “Non-match” region

fs_out <- define_fs_thresholds_corrected(
  comparisons   = as.matrix(comparisons2),
  m_params      = m_params2,
  u_params      = u_params2,
  r_weights     = r_weights2,
  lambda_target     = lambda_target,
  alpha_target  = alpha_target
)

tau_M <- fs_out$tau_M
tau_U <- fs_out$tau_U

table(fs_out$decisions$decision)
#    -1                    0                 1 
# (No Match)         (No decision)        (Match)
#   821777               54460              3048 