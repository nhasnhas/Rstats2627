insert_cases <- function(initial_E = list(), event_level = 1) {
  E <- initial_E
  if (length(initial_E) == 1 && is.na(initial_E)) E <- list()
  
  repeat {
    cat(sprintf("\nIngresando nuevo escenario (Nivel %d):\n", event_level))
    
    name <- readline("Nombre:\n> ")
    
    # Decidir si trabajamos con probabilidades (P) o conteos (N)
    type_input <- readline("¿Vas a ingresar probabilidades (P) o conteos totales de elementos (N)? (P/N)\n> ")
    type <- toupper(trimws(type_input))
    
    total_n <- NA
    if (type == "N") {
      total_n <- as.numeric(readline("Número total de elementos en este universo (ej. 20 dispositivos):\n> "))
    }
    
    num_cases <- as.integer(readline("Número de casos:\n> "))
    
    naming <- readline("Nombre para los casos? (*M*anual, *N*umeros, *L*etras)\n> ")
    naming <- toupper(trimws(naming))
    
    case_names <- character(num_cases)
    for (i in 1:num_cases) {
      if (naming == "M") {
        case_names[i] <- readline(sprintf("Nombre para el caso %d:\n> ", i))
      } else if (naming == "N") {
        case_names[i] <- as.character(i)
      } else if (naming == "L") {
        case_names[i] <- LETTERS[i]
      }
    }
    
    cases_list <- list()
    
    if (type == "P") {
      same_prob <- readline("Tienen todos los casos la misma probabilidad? (S/N)\n> ")
      if (toupper(trimws(same_prob)) == "S") {
        p_val <- 1 / num_cases
        cat(sprintf("Probabilidades asignadas a todos los casos: %f\n", p_val))
        probs <- rep(p_val, num_cases)
      } else {
        probs <- numeric(num_cases)
        has_r <- FALSE
        r_index <- -1
        sum_p <- 0
        
        repeat {
          for (i in 1:num_cases) {
            prompt_str <- sprintf("Probabilidad (0-1%s) de que ocurra \"%s\"\n> ", 
                                  ifelse(has_r, "", ", R para el resto"), case_names[i])
            ans <- trimws(readline(prompt_str))
            
            if (toupper(ans) == "R") {
              has_r <- TRUE
              r_index <- i
            } else {
              probs[i] <- as.numeric(ans)
              sum_p <- sum_p + probs[i]
            }
          }
          if (sum_p > 1 && !has_r) {
            cat("\n[ERROR] La suma de probabilidades da más de 1, vuelva a ingresar sus datos.\n")
            sum_p <- 0
            has_r <- FALSE
          } else {
            break
          }
        }
        if (has_r) {
          probs[r_index] <- 1 - sum_p
          cat(sprintf("Probabilidad de que ocurra \"%s\": %f\n", case_names[r_index], probs[r_index]))
        }
      }
      
      for (i in 1:num_cases) {
        cases_list[[i]] <- list(name = case_names[i], p = probs[i])
      }
      
    } else {
      # Manejo de conteos (N)
      for (i in 1:num_cases) {
        count_val <- as.numeric(readline(sprintf("Cantidad de elementos para el caso \"%s\":\n> ", case_names[i])))
        cases_list[[i]] <- list(name = case_names[i], n = count_val)
      }
    }
    
    # Sub-eventos recursivos
    has_sub <- readline("Tiene cada evento sub-eventos? (S/N)\n> ")
    if (toupper(trimws(has_sub)) == "S") {
      for (i in 1:num_cases) {
        cat(sprintf("\n--- Configurando sub-eventos para el caso: %s ---\n", case_names[i]))
        cases_list[[i]]$sub_events <- insert_cases(list(), event_level + 1)
      }
    }
    
    # Guardar en el evento actual
    event <- list(name = name, cases = cases_list)
    if (!is.na(total_n)) event$n <- total_n
    
    E[[length(E) + 1]] <- event
    
    if (event_level == 1) {
      more <- readline("\nFinalizado ingresar evento al universo, desea introducir más? (S/N)\n> ")
      if (toupper(trimws(more)) != "S") break
    } else {
      break
    }
  }
  return(E)
}

find_case_stats <- function(universe, target_name, is_target_global=FALSE) {
  
  total_prob <- 0
  n_target <- 0
  n_total_universe <- 0
  is_hypergeometric <- FALSE
  
  #  Lista para guardar los caminos que llevan al éxito (success) y sus multiplicaciones
  prob_paths <- list()
  
  # Lógica de emparejamiento con comodines
  match_path <- function(pattern, path_nodes) {
    if (length(pattern) == 1) return(tail(path_nodes, 1) == pattern)
    if (length(pattern) > length(path_nodes)) return(FALSE)
    
    # Alineamos el patrón a evaluar con el final del camino actual
    start_idx <- length(path_nodes) - length(pattern) + 1
    path_subset <- path_nodes[start_idx:length(path_nodes)]
    
    for (i in seq_along(pattern)) {
      if (pattern[i] != "*" && pattern[i] != path_subset[i]) return(FALSE)
    }
    return(TRUE)
  }
  
  search_tree <- function(node, current_prob = 1, path_str = "", math_str = "") {
    if ("cases" %in% names(node)) {
      if (!is.null(node[["n"]])) {
        is_hypergeometric <<- TRUE
        n_total_universe <<- node[["n"]]
      }
      
      # Guardar el nombre del evento en el rastro
      node_name <- if(!is.null(node[["name"]])) node[["name"]] else "Event"
      new_path <- if(path_str == "") node_name else paste0(path_str, " -> ", node_name)
      
      for (case in node[["cases"]]) {
        search_tree(case, current_prob, new_path, math_str)
      }
    } else {
      node_p <- if(!is.null(node[["p"]])) node[["p"]] else 1
      case_prob <- current_prob * node_p
      
      # Guardar el nombre del caso y su probabilidad en el rastro
      node_name <- if(!is.null(node[["name"]])) node[["name"]] else "Case"
      new_path <- if(path_str == "") node_name else paste0(path_str, " -> ", node_name)
      new_math <- if(math_str == "") as.character(node_p) else paste0(math_str, " * ", node_p)
      
      current_nodes <- trimws(unlist(strsplit(new_path, "->")))

      # Evaluamos el vector completo de comodines
      if (match_path(target_name, current_nodes)) {
        total_prob <<- total_prob + case_prob
        if (!is.null(node[["n"]])) n_target <<- n_target + node[["n"]] 
        
        # Guardamos el desglose exacto
        prob_paths[[length(prob_paths) + 1]] <<- list(
          path = new_path,
          math = new_math,
          val = case_prob
        )
      }
      
      if ("sub_events" %in% names(node)) {
        for (sub in node[["sub_events"]]) {
          search_tree(sub, case_prob, new_path, new_math)
        }
      }
    }
  }
  
  for (event in universe) search_tree(event)
  
  list(
    is_hyper = is_hypergeometric,
    p = total_prob,
    n_target = n_target,
    n_total = n_total_universe,
    target_name = tail(target_name, 1), # Solo para los prints bonitos
    prob_paths = prob_paths
  )
}