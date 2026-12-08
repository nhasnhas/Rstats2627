
probability <- function(on, of, geting, given_that = NA) {
  # ============================================================================
  # 1. RESOLUCIÓN BAYESIANA (Probabilidad Condicional)
  # ============================================================================

  # Función de "ventana deslizante" para encontrar comodines en medio de un camino
  contains_path <- function(pattern, path_nodes) {
    if (length(pattern) > length(path_nodes)) return(FALSE)
    window_size <- length(pattern)
    
    for (start_idx in 1:(length(path_nodes) - window_size + 1)) {
      match_found <- TRUE
      for (i in 1:window_size) {
        if (pattern[i] != "*" && pattern[i] != path_nodes[start_idx + i - 1]) {
          match_found <- FALSE
          break
        }
      }
      if (match_found) return(TRUE)
    }
    return(FALSE)
  }
  
  if (!identical(given_that, NA)) {
    target_A_label <- tail(geting$what, 1)   # Lo que queremos saber
    target_B_label <- tail(given_that$what, 1) # La evidencia que tenemos
    
    # Buscamos todas las rutas que llevan a la evidencia "B"
    stats_B <- find_case_stats(on, given_that$what)
    
    cat("\n======================================================\n")
    cat("** Setup (Bayesian Conditional Probability) **\n\n")
    cat(sprintf("Goal: P('%s' | '%s')\n\n", target_A_label, target_B_label))
    
    # 1. Calcular P(B) -> Probabilidad Total de la evidencia
    cat(sprintf("1. Evidence P('%s') [Total Probability]:\n", target_B_label))
    sum_B <- 0
    for (i in seq_along(stats_B$prob_paths)) {
      pp <- stats_B$prob_paths[[i]]
      cat(sprintf("  Path %d: %s\n", i, pp$path))
      cat(sprintf("          = %s = %g\n", pp$math, pp$val))
      sum_B <- sum_B + pp$val
    }
    cat(sprintf("\n  Total P('%s') = %g\n\n", target_B_label, sum_B))
    
    # 2. Calcular P(A ∩ B) -> Caminos que pasan por A para llegar a B
    cat(sprintf("2. Intersection P('%s' ∩ '%s'):\n", target_A_label, target_B_label))
    sum_intersection <- 0
    for (i in seq_along(stats_B$prob_paths)) {
      pp <- stats_B$prob_paths[[i]]
      
      # Separar el string del camino en nodos exactos para evitar emparejamientos 
      # falsos (ej. que "Flu" coincida dentro de "No FLu")
      nodes <- trimws(unlist(strsplit(pp$path, "->")))
      
      # Usamos nuestra nueva función de intersección con comodines
      if (contains_path(geting$what, nodes)) {
        cat(sprintf("  Match: %s\n", pp$path))
        cat(sprintf("         = %g\n", pp$val))
        sum_intersection <- sum_intersection + pp$val
      }
    }
    
    cat(sprintf("\n  P('%s' ∩ '%s') = %g\n\n", target_A_label, target_B_label, sum_intersection))
    
    # 3. Aplicar Teorema de Bayes
    cat("** P (Bayes Theorem) **\n")
    cat(sprintf("P('%s' | '%s') = P('%s' ∩ '%s') / P('%s')\n", target_A_label, target_B_label, target_A_label, target_B_label, target_B_label))
    cat(sprintf("                 = %g / %g\n", sum_intersection, sum_B))
    cat(sprintf("                 = %.5f\n\n", sum_intersection / sum_B))
    
    return(invisible(sum_intersection / sum_B))
  }
  
  action_n <- of$n
  event_name <- of$what
  
  cond_n <- geting$n
  target <- geting$what
  cond_mode <- geting$type 
  
  stats <- find_case_stats(on, target)
  
  cat("\n======================================================\n")
  
  # ============================================================================
  # 2. RESOLUCIÓN HIPERGEOMÉTRICA (Sin reemplazo, conteos)
  # ============================================================================
  if (stats$is_hyper) {
    N <- stats$n_total
    K <- stats$n_target
    n <- action_n
    
    cat("** Setup **\n\n")
    cat(sprintf("Total elements (N) = %d\n", N))
    cat(sprintf("Target elements (K) = %d (%s)\n", K, stats$target_name))
    cat(sprintf("Other elements = %d\n", N - K))
    cat(sprintf("Selection (n) = %d\n\n", n))
    
    cat("** Definitions **\n\n")
    cat(sprintf("A = Select %d times and obtain '%s' %s %d time(s)\n", n, stats$target_name, cond_mode, cond_n))
    cat(sprintf("E = Select %d times from %d\n\n", n, N))
    
    cat("** Definitions numbers **\n\n")
    
    calc_hyper <- function(k_val) {
      if (k_val > K || (n - k_val) > (N - K)) return(c(0, 0, 0))
      a_ways <- choose(K, k_val)
      b_ways <- choose(N - K, n - k_val)
      total_ways <- choose(N, n)
      c(a_ways * b_ways, total_ways, a_ways, b_ways)
    }
    
    total_E <- choose(N, n)
    cat(sprintf("E = C(%d,%d)\n  = %d cases\n\n", N, n, total_E))
    
    k_range <- switch(cond_mode,
                      "exact" = cond_n,
                      "at_least" = cond_n:min(n, K),
                      "less_equal" = 0:min(cond_n, K))
    
    total_A_cases <- 0
    str_A <- ""
    
    for (k in k_range) {
      res <- calc_hyper(k)
      total_A_cases <- total_A_cases + res[1]
      if (nchar(str_A) > 0) str_A <- paste0(str_A, " + ")
      str_A <- paste0(str_A, sprintf("[C(%d,%d) * C(%d,%d)]", K, k, N-K, n-k))
    }
    
    cat(sprintf("A = %s\n", str_A))
    cat(sprintf("  = %d cases\n\n", total_A_cases))
    
    cat("** P **\n")
    cat("P(A) = |A| / |E|\n")
    cat(sprintf("     = %d / %d\n", total_A_cases, total_E))
    cat(sprintf("     = %.5f\n\n", total_A_cases / total_E))
    
  } else {
    # ==========================================================================
    # 3. RESOLUCIÓN BINOMIAL (Con reemplazo / Árboles)
    # ==========================================================================
    p <- stats$p
    n <- action_n
    
    cat("** Setup **\n\n")
    
    if (length(stats$prob_paths) > 0) {
      cat(sprintf("Base Probability for '%s' (Total Probability):\n", stats$target_name))
      sum_str <- ""
      for (i in seq_along(stats$prob_paths)) {
        pp <- stats$prob_paths[[i]]
        cat(sprintf("  Path %d: %s\n", i, pp$path))
        cat(sprintf("          = %s\n", pp$math))
        
        if (grepl("\\*", pp$math)) {
          cat(sprintf("          = %g\n", pp$val))
        }
        
        if (nchar(sum_str) > 0) sum_str <- paste0(sum_str, " + ")
        sum_str <- paste0(sum_str, pp$val)
      }
      
      if (length(stats$prob_paths) > 1) {
        cat(sprintf("\n  Total P('%s') = %s\n", stats$target_name, sum_str))
      }
      cat(sprintf("  Total P(Success) = %.5f\n\n", p))
    } else {
      cat(sprintf("P(Success = '%s') = %.4f\n\n", stats$target_name, p))
    }
    
    cat(sprintf("Independent trials (n) = %d\n\n", n))
    
    cat("** Definitions **\n\n")
    cat(sprintf("A = Do '%s' %d times and obtain '%s' %s %d time(s)\n", event_name, n, stats$target_name, cond_mode, cond_n))
    
    cat("\n** Definitions numbers (Binomial Probability) **\n\n")
    
    calc_binom <- function(k_val) {
      comb <- choose(n, k_val)
      prob <- comb * (p^k_val) * ((1-p)^(n-k_val))
      list(comb = comb, prob = prob)
    }
    
    k_range <- switch(cond_mode,
                      "exact" = cond_n,
                      "at_least" = cond_n:n,
                      "less_equal" = 0:cond_n)
    
    total_prob <- 0
    cat("A = Sum of cases:\n")
    for (k in k_range) {
      res <- calc_binom(k)
      total_prob <- total_prob + res$prob
      cat(sprintf("    k=%d -> C(%d,%d) * (%.4f)^%d * (%.4f)^%d = %.4f\n", 
                  k, n, k, p, k, 1-p, n-k, res$prob))
    }
    
    cat("\n** P **\n")
    cat("P(A) = Sum of calculated probabilities\n")
    cat(sprintf("     = %.5f\n\n", total_prob))
  }
}