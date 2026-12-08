t4_n_of_repetitions_till_P_greatest_than_n <- function(P_success, n){
  P_fail <- 1-P_success
  
  return(
    log(n, P_fail) # this comes from ummm solving for k: 1 - P_failˆk > n
  )
}

# ==============================================================================
# 1. DSL (Domain Specific Language)
# ==============================================================================

doing_n_times <- function(n, what) {
  list(action = "repeat", n = n, what = what)
}

exactly_ntimes_exactly_what <- function(what, n) {
  list(type = "exact", what = what, n = n)
}

at_least_ntimes_equal_to_what <- function(what, n) {
  list(type = "at_least", what = what, n = n)
}

less_than_or_equal_ntimes_equal_to_what <- function(n, what) {
  list(type = "less_equal", what = what, n = n)
}

knowing <- function(what, p, given_that = NA) {
  structure(
    list(what = what, p = as.numeric(p), given_that = given_that),
    class = "prob_constraint"
  )
}


# ==============================================================================
# 2. UTILIDADES DE PARSEO Y COINCIDENCIA DE RUTAS
# ==============================================================================

parse_prob_input <- function(raw_str) {
  s <- trimws(raw_str)
  if (grepl("%$", s)) {
    val <- suppressWarnings(as.numeric(sub("%$", "", s)))
    return(if (is.na(val)) NA_real_ else val / 100)
  }
  if (grepl("^[-+]?[0-9.]+\\s*/\\s*[-+]?[0-9.]+$", s)) {
    parts <- suppressWarnings(as.numeric(strsplit(s, "/")[[1]]))
    if (length(parts) == 2 && !any(is.na(parts)) && parts[2] != 0) {
      return(parts[1] / parts[2])
    }
    return(NA_real_)
  }
  suppressWarnings(as.numeric(s))
}

match_path <- function(pattern, path_nodes) {
  if (length(pattern) == 1) return(tail(path_nodes, 1) == pattern)
  if (length(pattern) > length(path_nodes)) return(FALSE)

  start_idx <- length(path_nodes) - length(pattern) + 1
  path_subset <- path_nodes[start_idx:length(path_nodes)]

  for (i in seq_along(pattern)) {
    if (pattern[i] != "*" && pattern[i] != path_subset[i]) return(FALSE)
  }
  TRUE
}

contains_path <- function(pattern, path_nodes) {
  if (length(pattern) > length(path_nodes)) return(FALSE)
  window_size <- length(pattern)

  for (start_idx in 1:(length(path_nodes) - window_size + 1)) {
    match_found <- TRUE
    for (i in seq_len(window_size)) {
      if (pattern[i] != "*" && pattern[i] != path_nodes[start_idx + i - 1]) {
        match_found <- FALSE
        break
      }
    }
    if (match_found) return(TRUE)
  }
  FALSE
}

scope_universe <- function(universe, event_name) {
  if (is.null(event_name) || identical(event_name, NA) || identical(event_name, "*")) {
    return(universe)
  }
  matched <- Filter(function(ev) !is.null(ev[["name"]]) && ev[["name"]] %in% event_name, universe)
  if (length(matched) > 0) matched else universe
}


# ==============================================================================
# 3. CONSTRUCTOR DEL UNIVERSO (Esquema estricto con '?' y 'R')
# ==============================================================================

insert_cases <- function(initial_E = list(), event_level = 1) {
  E <- initial_E
  if (length(initial_E) == 1 && is.na(initial_E)) E <- list()

  repeat {
    cat(sprintf("\nIngresando nuevo escenario (Nivel %d):\n", event_level))
    name <- trimws(readline("Nombre:\n> "))

    type <- toupper(trimws(readline("¿Ingresar probabilidades (P) o conteos (N)? (P/N)\n> ")))
    while (!(type %in% c("P", "N"))) {
      type <- toupper(trimws(readline("[ERROR] Responde P o N:\n> ")))
    }

    total_n <- NA_real_
    if (type == "N") {
      total_n <- suppressWarnings(as.numeric(readline("Número total de elementos en este evento (n):\n> ")))
      while (is.na(total_n) || total_n <= 0) {
        total_n <- suppressWarnings(as.numeric(readline("[ERROR] Ingresa un número positivo:\n> ")))
      }
    }

    num_cases <- suppressWarnings(as.integer(readline("Número de casos:\n> ")))
    while (is.na(num_cases) || num_cases < 1) {
      num_cases <- suppressWarnings(as.integer(readline("[ERROR] Ingresa un entero >= 1:\n> ")))
    }

    naming <- toupper(trimws(readline("Nombre para los casos? (*M*anual, *N*umeros, *L*etras)\n> ")))
    case_names <- character(num_cases)
    for (i in seq_len(num_cases)) {
      if (naming == "M") {
        case_names[i] <- trimws(readline(sprintf("Nombre para el caso %d:\n> ", i)))
      } else if (naming == "N") {
        case_names[i] <- as.character(i)
      } else {
        case_names[i] <- LETTERS[((i - 1) %% 26) + 1]
      }
    }

    cases_list <- vector("list", num_cases)

    if (type == "P") {
      same_prob <- toupper(trimws(readline("¿Tienen todos los casos la misma probabilidad? (S/N)\n> ")))

      if (same_prob == "S") {
        p_val <- 1 / num_cases
        cat(sprintf("Probabilidades asignadas a todos los casos: %g\n", p_val))
        for (i in seq_len(num_cases)) {
          cases_list[[i]] <- list(name = case_names[i], p = p_val)
        }
      } else {
        repeat {
          probs <- rep(NA_real_, num_cases)
          rem_flags <- rep(FALSE, num_cases)
          has_r <- FALSE
          r_index <- NA_integer_
          has_unknown <- FALSE
          sum_known <- 0
          valid_round <- TRUE

          for (i in seq_len(num_cases)) {
            r_hint <- if (has_r) "" else ", R para el resto"
            prompt_str <- sprintf(
              "Probabilidad (0-1, fracción, %% o ? si desconocida%s) para \"%s\":\n> ",
              r_hint, case_names[i]
            )
            ans <- trimws(readline(prompt_str))
            ans_up <- toupper(ans)

            if (ans_up == "?") {
              probs[i] <- NA_real_
              has_unknown <- TRUE
            } else if (ans_up == "R" && !has_r) {
              has_r <- TRUE
              r_index <- i
              rem_flags[i] <- TRUE
              probs[i] <- NA_real_
            } else {
              val <- parse_prob_input(ans)
              if (is.na(val) || val < 0 || val > 1) {
                cat("\n[ERROR] Valor inválido. Usa un número entre 0 y 1, '?', o 'R'.\n")
                valid_round <- FALSE
                break
              }
              probs[i] <- val
              sum_known <- sum_known + val
            }
          }

          if (!valid_round) next

          if (sum_known > 1 + 1e-9) {
            cat("\n[ERROR] La suma de probabilidades supera 1. Vuelve a ingresar los datos.\n")
            next
          }

          if (!has_unknown && !has_r && abs(sum_known - 1) > 1e-6) {
            cat(sprintf("\n[ERROR] La suma de probabilidades es %g (debe ser 1). Vuelve a ingresar.\n", sum_known))
            next
          }

          # Si hay 'R' sin hermanos desconocidos, se resuelve al momento
          if (has_r && !has_unknown) {
            probs[r_index] <- max(0, 1 - sum_known)
            rem_flags[r_index] <- FALSE
            cat(sprintf("Probabilidad asignada a \"%s\" (resto): %g\n", case_names[r_index], probs[r_index]))
          }

          for (i in seq_len(num_cases)) {
            node <- list(name = case_names[i], p = probs[i])
            if (isTRUE(rem_flags[i])) node$is_remainder <- TRUE
            cases_list[[i]] <- node
          }
          break
        }
      }
    } else {
      # Modo conteos (N): guarda n y p normalizado
      repeat {
        counts <- rep(NA_real_, num_cases)
        rem_flags <- rep(FALSE, num_cases)
        has_r <- FALSE
        r_index <- NA_integer_
        has_unknown <- FALSE
        sum_n <- 0
        valid_round <- TRUE

        for (i in seq_len(num_cases)) {
          r_hint <- if (has_r) "" else ", R para el resto"
          prompt_str <- sprintf(
            "Cantidad (número, ? si desconocida%s) para \"%s\":\n> ",
            r_hint, case_names[i]
          )
          ans <- trimws(readline(prompt_str))
          ans_up <- toupper(ans)

          if (ans_up == "?") {
            counts[i] <- NA_real_
            has_unknown <- TRUE
          } else if (ans_up == "R" && !has_r) {
            has_r <- TRUE
            r_index <- i
            rem_flags[i] <- TRUE
            counts[i] <- NA_real_
          } else {
            val <- suppressWarnings(as.numeric(ans))
            if (is.na(val) || val < 0) {
              cat("\n[ERROR] Cantidad inválida. Vuelve a ingresar los datos.\n")
              valid_round <- FALSE
              break
            }
            counts[i] <- val
            sum_n <- sum_n + val
          }
        }

        if (!valid_round) next
        if (sum_n > total_n + 1e-9) {
          cat("\n[ERROR] La suma de casos supera el total n. Vuelve a ingresar.\n")
          next
        }
        if (!has_unknown && !has_r && abs(sum_n - total_n) > 1e-6) {
          cat(sprintf("\n[ERROR] La suma de casos (%g) no coincide con n (%g).\n", sum_n, total_n))
          next
        }

        if (has_r && !has_unknown) {
          counts[r_index] <- max(0, total_n - sum_n)
          rem_flags[r_index] <- FALSE
          cat(sprintf("Cantidad asignada a \"%s\" (resto): %g\n", case_names[r_index], counts[r_index]))
        }

        for (i in seq_len(num_cases)) {
          p_norm <- if (is.na(counts[i])) NA_real_ else counts[i] / total_n
          node <- list(name = case_names[i], p = p_norm, n = counts[i])
          if (isTRUE(rem_flags[i])) node$is_remainder <- TRUE
          cases_list[[i]] <- node
        }
        break
      }
    }

    # Sub-eventos recursivos
    has_sub <- toupper(trimws(readline("¿Alguno de los casos tiene sub-eventos? (S/N)\n> ")))
    if (has_sub == "S") {
      for (i in seq_len(num_cases)) {
        add_here <- toupper(trimws(readline(sprintf(
          "¿Añadir sub-eventos para el caso \"%s\"? (S/N)\n> ", case_names[i]
        ))))
        if (add_here == "S") {
          cat(sprintf("\n--- Configurando sub-eventos para \"%s\" ---\n", case_names[i]))
          cases_list[[i]]$sub_events <- insert_cases(list(), event_level + 1)
        }
      }
    }

    event_node <- list(name = name)
    if (type == "N") event_node$n <- total_n
    event_node$cases <- cases_list

    E[[length(E) + 1]] <- event_node

    if (event_level == 1) {
      more <- toupper(trimws(readline("\nFinalizado evento en el universo. ¿Introducir más? (S/N)\n> ")))
      if (more != "S") break
    } else {
      break
    }
  }

  cat(dput(E))
  E
}


# ==============================================================================
# 4. MOTOR DE RESOLUCIÓN DE INCÓGNITAS (Local + Simbólico Lineal)
# ==============================================================================

normalize_universe_probs <- function(E) {
  norm_event <- function(ev) {
    ev_n <- ev[["n"]]
    for (i in seq_along(ev[["cases"]])) {
      cs <- ev[["cases"]][[i]]
      if (is.null(cs[["p"]])) {
        if (!is.null(cs[["n"]]) && !is.na(cs[["n"]]) && !is.null(ev_n) && !is.na(ev_n)) {
          cs[["p"]] <- cs[["n"]] / ev_n
        } else {
          cs[["p"]] <- NA_real_
        }
      }
      if (!is.null(cs[["sub_events"]])) {
        cs[["sub_events"]] <- lapply(cs[["sub_events"]], norm_event)
      }
      ev[["cases"]][[i]] <- cs
    }
    ev
  }
  lapply(E, norm_event)
}

has_any_unknown <- function(E) {
  found <- FALSE
  check_event <- function(ev) {
    for (cs in ev[["cases"]]) {
      if (is.na(cs[["p"]])) found <<- TRUE
      if (!is.null(cs[["sub_events"]])) {
        for (se in cs[["sub_events"]]) check_event(se)
      }
    }
  }
  for (ev in E) check_event(ev)
  found
}

resolve_local_unknowns <- function(E, verbose = TRUE) {
  logs <- character(0)

  repeat {
    changed <- FALSE

    walk_event <- function(ev, prefix = "") {
      ev_name <- if (!is.null(ev[["name"]])) ev[["name"]] else "Event"
      ev_path <- if (prefix == "") ev_name else paste0(prefix, " -> ", ev_name)
      cases <- ev[["cases"]]

      p_vals <- vapply(cases, function(c) as.numeric(c[["p"]]), numeric(1))
      na_idx <- which(is.na(p_vals))

      if (length(na_idx) == 1) {
        known_sum <- sum(p_vals[-na_idx])
        deduced <- 1 - known_sum
        if (deduced < -1e-6 || deduced > 1 + 1e-6) {
          stop(sprintf("[ERROR] Deducción local imposible en '%s': 1 - %g = %g", ev_path, known_sum, deduced))
        }
        deduced <- min(1, max(0, deduced))

        idx <- na_idx[1]
        c_name <- cases[[idx]][["name"]]
        is_rem <- isTRUE(cases[[idx]][["is_remainder"]])

        cases[[idx]][["p"]] <- deduced
        cases[[idx]][["is_remainder"]] <- NULL
        if (!is.null(ev[["n"]]) && !is.na(ev[["n"]]) && (is.null(cases[[idx]][["n"]]) || is.na(cases[[idx]][["n"]]))) {
          cases[[idx]][["n"]] <- deduced * ev[["n"]]
        }

        tag <- if (is_rem) "remainder" else "complement"
        logs <<- c(logs, sprintf(
          "  [Local %s] %s -> %s = 1 - %g = %g",
          tag, ev_path, c_name, known_sum, deduced
        ))
        changed <<- TRUE
      }

      for (i in seq_along(cases)) {
        if (!is.null(cases[[i]][["sub_events"]])) {
          c_path <- paste0(ev_path, " -> ", cases[[i]][["name"]])
          cases[[i]][["sub_events"]] <- lapply(cases[[i]][["sub_events"]], walk_event, prefix = c_path)
        }
      }
      ev[["cases"]] <- cases
      ev
    }

    E <- lapply(E, walk_event)
    if (!changed) break
  }

  if (verbose && length(logs) > 0) {
    cat("Local deductions:\n")
    cat(paste0(logs, collapse = "\n"), "\n\n")
  }
  E
}

# Actualiza el nodo de caso usando su ruta de índices enteros: c(ev1, case1, sub1, case2, ...)
set_case_prob_by_loc <- function(E, loc, new_p) {
  update_event <- function(ev, rem_loc) {
    c_idx <- rem_loc[1]
    if (length(rem_loc) == 1) {
      ev[["cases"]][[c_idx]][["p"]] <- new_p
      ev[["cases"]][[c_idx]][["is_remainder"]] <- NULL
      if (!is.null(ev[["n"]]) && !is.na(ev[["n"]])) {
        ev[["cases"]][[c_idx]][["n"]] <- new_p * ev[["n"]]
      }
    } else {
      se_idx <- rem_loc[2]
      ev[["cases"]][[c_idx]][["sub_events"]][[se_idx]] <-
        update_event(ev[["cases"]][[c_idx]][["sub_events"]][[se_idx]], rem_loc[-(1:2)])
    }
    ev
  }
  E[[loc[1]]] <- update_event(E[[loc[1]]], loc[-1])
  E
}

# Operaciones sobre expresiones lineales: c(constante, coef_x1, coef_x2, ..., coef_xk)
lin_is_const <- function(e, tol = 1e-12) {
  length(e) == 1 || all(abs(e[-1]) < tol)
}

lin_mul <- function(e1, e2) {
  if (lin_is_const(e1)) return(e1[1] * e2)
  if (lin_is_const(e2)) return(e2[1] * e1)
  stop("[ERROR] Ecuación no lineal: dos incógnitas se multiplican en la misma rama.")
}

format_lin_expr <- function(e, var_names) {
  parts <- character(0)
  if (abs(e[1]) > 1e-12 || lin_is_const(e)) {
    parts <- c(parts, sprintf("%g", round(e[1], 6)))
  }
  for (j in seq_along(var_names)) {
    coef <- e[j + 1]
    if (abs(coef) > 1e-12) {
      sign_str <- if (length(parts) == 0) {
        if (coef < 0) "-" else ""
      } else {
        if (coef < 0) " - " else " + "
      }
      mag <- abs(round(coef, 6))
      term <- if (abs(mag - 1) < 1e-9) var_names[j] else sprintf("%g * %s", mag, var_names[j])
      parts <- c(parts, paste0(sign_str, term))
    }
  }
  paste0(parts, collapse = "")
}

# Registra variables simbólicas x1..xk y expresiones (1 - sum - x) para nodos remainder
build_symbolic_var_map <- function(E) {
  vars <- list()
  expr_by_key <- list()

  # Primera pasada: descubrir variables libres y pares remainder
  events_info <- list()
  scan_event <- function(ev, loc_prefix, path_prefix) {
    ev_name <- if (!is.null(ev[["name"]])) ev[["name"]] else "Event"
    ev_path <- if (path_prefix == "") ev_name else paste0(path_prefix, " -> ", ev_name)
    cases <- ev[["cases"]]

    p_vals <- vapply(cases, function(c) as.numeric(c[["p"]]), numeric(1))
    na_idx <- which(is.na(p_vals))

    if (length(na_idx) >= 2) {
      rem_candidates <- na_idx[vapply(cases[na_idx], function(c) isTRUE(c[["is_remainder"]]), logical(1))]
      rem_idx <- if (length(rem_candidates) >= 1) rem_candidates[1] else tail(na_idx, 1)
      free_idx <- setdiff(na_idx, rem_idx)
      known_sum <- sum(p_vals[-na_idx])

      free_var_ids <- integer(0)
      for (fi in free_idx) {
        var_id <- length(vars) + 1
        loc <- c(loc_prefix, fi)
        key <- paste(loc, collapse = ".")
        label <- paste0(ev_path, " -> ", cases[[fi]][["name"]])
        vars[[var_id]] <<- list(
          id = var_id,
          symbol = paste0("x", var_id),
          loc = loc,
          key = key,
          label = label
        )
        free_var_ids <- c(free_var_ids, var_id)
      }

      rem_loc <- c(loc_prefix, rem_idx)
      rem_key <- paste(rem_loc, collapse = ".")
      events_info[[length(events_info) + 1]] <<- list(
        rem_key = rem_key,
        rem_label = paste0(ev_path, " -> ", cases[[rem_idx]][["name"]]),
        known_sum = known_sum,
        free_var_ids = free_var_ids
      )
    }

    for (i in seq_along(cases)) {
      if (!is.null(cases[[i]][["sub_events"]])) {
        c_path <- paste0(ev_path, " -> ", cases[[i]][["name"]])
        for (s in seq_along(cases[[i]][["sub_events"]])) {
          scan_event(cases[[i]][["sub_events"]][[s]], c(loc_prefix, i, s), c_path)
        }
      }
    }
  }

  for (e_i in seq_along(E)) {
    scan_event(E[[e_i]], c(e_i), "")
  }

  k <- length(vars)
  for (v in vars) {
    vec <- rep(0, k + 1)
    vec[v$id + 1] <- 1
    expr_by_key[[v$key]] <- vec
  }
  for (info in events_info) {
    vec <- rep(0, k + 1)
    vec[1] <- 1 - info$known_sum
    for (vid in info$free_var_ids) vec[vid + 1] <- -1
    expr_by_key[[info$rem_key]] <- vec
  }

  list(vars = vars, expr_by_key = expr_by_key, remainders = events_info)
}

collect_symbolic_paths <- function(E, pattern, sym_map) {
  k <- length(sym_map$vars)
  paths <- list()

  walk_event <- function(ev, loc_prefix, curr_expr, path_str) {
    ev_name <- if (!is.null(ev[["name"]])) ev[["name"]] else "Event"
    ev_path <- if (path_str == "") ev_name else paste0(path_str, " -> ", ev_name)

    for (i in seq_along(ev[["cases"]])) {
      cs <- ev[["cases"]][[i]]
      c_loc <- c(loc_prefix, i)
      c_key <- paste(c_loc, collapse = ".")

      node_expr <- if (!is.null(sym_map$expr_by_key[[c_key]])) {
        sym_map$expr_by_key[[c_key]]
      } else {
        c(as.numeric(cs[["p"]]), rep(0, k))
      }

      next_expr <- lin_mul(curr_expr, node_expr)
      c_path <- paste0(ev_path, " -> ", cs[["name"]])
      c_nodes <- trimws(unlist(strsplit(c_path, "->")))

      if (match_path(pattern, c_nodes)) {
        paths[[length(paths) + 1]] <<- list(
          path = c_path,
          nodes = c_nodes,
          expr = next_expr
        )
      }

      if (!is.null(cs[["sub_events"]])) {
        for (s in seq_along(cs[["sub_events"]])) {
          walk_event(cs[["sub_events"]][[s]], c(c_loc, s), next_expr, c_path)
        }
      }
    }
  }

  init_expr <- c(1, rep(0, k))
  for (e_i in seq_along(E)) {
    walk_event(E[[e_i]], c(e_i), init_expr, "")
  }
  paths
}

solve_universe <- function(E, known = NULL, verbose = TRUE) {
  E <- normalize_universe_probs(E)

  if (!has_any_unknown(E)) return(E)

  if (verbose) {
    cat("\n======================================================\n")
    cat("** Unknown Resolution **\n\n")
  }

  # Fase 1: Deducción local previa
  E <- resolve_local_unknowns(E, verbose = verbose)
  if (!has_any_unknown(E)) return(E)

  # Normalizar 'known' a una lista de restricciones
  if (is.null(known) || (length(known) == 1 && is.na(known))) {
    return(E)
  }
  constraints <- if (inherits(known, "prob_constraint")) list(known) else known

  # Fase 2: Resolución iterativa con ecuaciones lineales
  repeat {
    if (!has_any_unknown(E)) break

    sym_map <- build_symbolic_var_map(E)
    k <- length(sym_map$vars)
    if (k == 0) break

    var_names <- vapply(sym_map$vars, function(v) v$symbol, character(1))

    if (verbose) {
      cat("Unknown variables:\n")
      for (v in sym_map$vars) {
        cat(sprintf("  %s = %s\n", v$symbol, v$label))
      }
      for (rm_info in sym_map$remainders) {
        rem_expr <- sym_map$expr_by_key[[rm_info$rem_key]]
        cat(sprintf("  (remainder) %s = %s\n", rm_info$rem_label, format_lin_expr(rem_expr, var_names)))
      }
      cat("\n")
    }

    # Construir ecuaciones lineales para cada restricción
    eqs <- list()
    for (con in constraints) {
      has_cond <- !is.null(con$given_that) && !(length(con$given_that) == 1 && is.na(con$given_that))

      if (!has_cond) {
        matched <- collect_symbolic_paths(E, con$what, sym_map)
        total_expr <- rep(0, k + 1)
        for (m in matched) total_expr <- total_expr + m$expr

        eqs[[length(eqs) + 1]] <- list(
          desc = sprintf("P('%s') = %g", paste(con$what, collapse = "."), con$p),
          paths = matched,
          lhs_expr = total_expr,
          target_p = con$p,
          coefs = total_expr[-1],
          rhs = con$p - total_expr[1]
        )
      } else {
        # Restricción condicional: P(A | B) = p  ==>  P(A ∩ B) - p * P(B) = 0
        paths_A <- collect_symbolic_paths(E, con$what, sym_map)
        paths_B <- collect_symbolic_paths(E, con$given_that, sym_map)

        inter_paths <- list()
        seen <- character(0)
        for (pb in paths_B) {
          if (contains_path(con$what, pb$nodes) && !(pb$path %in% seen)) {
            inter_paths[[length(inter_paths) + 1]] <- pb
            seen <- c(seen, pb$path)
          }
        }
        for (pa in paths_A) {
          if (contains_path(con$given_that, pa$nodes) && !(pa$path %in% seen)) {
            inter_paths[[length(inter_paths) + 1]] <- pa
            seen <- c(seen, pa$path)
          }
        }

        expr_num <- rep(0, k + 1)
        for (m in inter_paths) expr_num <- expr_num + m$expr
        expr_den <- rep(0, k + 1)
        for (m in paths_B) expr_den <- expr_den + m$expr

        diff_expr <- expr_num - con$p * expr_den
        eqs[[length(eqs) + 1]] <- list(
          desc = sprintf("P('%s' | '%s') = %g", paste(con$what, collapse = "."), paste(con$given_that, collapse = "."), con$p),
          paths = inter_paths,
          lhs_expr = diff_expr,
          target_p = 0,
          coefs = diff_expr[-1],
          rhs = -diff_expr[1]
        )
      }
    }

    # Intentar resolver primero una ecuación con una sola incógnita (desglose limpio)
    solved_one <- FALSE
    for (eq in eqs) {
      nz <- which(abs(eq$coefs) > 1e-12)
      if (length(nz) == 1) {
        j <- nz[1]
        val <- eq$rhs / eq$coefs[j]
        if (val < -1e-6 || val > 1 + 1e-6) {
          stop(sprintf(
            "[ERROR] La restricción %s produce una probabilidad imposible: %s = %g",
            eq$desc, var_names[j], val
          ))
        }
        val <- min(1, max(0, val))

        if (verbose) {
          cat(sprintf("Applying known constraint: %s\n", eq$desc))
          for (p_item in eq$paths) {
            cat(sprintf("  - %s = %s\n", p_item$path, format_lin_expr(p_item$expr, var_names)))
          }
          cat(sprintf("  Equation: %s = %g\n", format_lin_expr(eq$lhs_expr, var_names), eq$target_p))
          cat(sprintf("  Solved:   %s = %g / %g = %g\n\n",
                      var_names[j], round(eq$rhs, 6), round(eq$coefs[j], 6), round(val, 6)))
        }

        E <- set_case_prob_by_loc(E, sym_map$vars[[j]]$loc, val)
        E <- resolve_local_unknowns(E, verbose = verbose)
        solved_one <- TRUE
        break
      }
    }

    if (solved_one) next

    # Si no hay ecuaciones de 1 incógnita, resolver sistema lineal acoplado A * x = rhs
    A <- do.call(rbind, lapply(eqs, function(eq) eq$coefs))
    rhs <- vapply(eqs, function(eq) eq$rhs, numeric(1))

    if (nrow(A) < k || qr(A)$rank < k) {
      stop("[ERROR] Sistema subdeterminado: faltan restricciones 'knowing(...)' para resolver todas las incógnitas.")
    }

    sol <- qr.solve(A, rhs)
    if (max(abs(as.vector(A %*% sol) - rhs)) > 1e-5) {
      stop("[ERROR] Las restricciones proporcionadas son matemáticamente inconsistentes.")
    }
    if (any(sol < -1e-6 | sol > 1 + 1e-6)) {
      stop("[ERROR] La solución del sistema produce probabilidades fuera del rango [0, 1].")
    }
    sol <- pmin(1, pmax(0, sol))

    if (verbose) {
      cat("Solving coupled linear system:\n")
      for (eq in eqs) {
        cat(sprintf("  %s: %s = %g\n", eq$desc, format_lin_expr(eq$lhs_expr, var_names), eq$target_p))
      }
      for (j in seq_len(k)) {
        cat(sprintf("  Solved: %s = %g\n", var_names[j], round(sol[j], 6)))
      }
      cat("\n")
    }

    for (j in seq_len(k)) {
      E <- set_case_prob_by_loc(E, sym_map$vars[[j]]$loc, sol[j])
    }
    E <- resolve_local_unknowns(E, verbose = verbose)
    break
  }

  E
}


# ==============================================================================
# 5. BÚSQUEDA DE ESTADÍSTICAS EN EL ÁRBOL
# ==============================================================================

find_case_stats <- function(universe, target_name) {
  total_prob <- 0
  n_target <- 0
  n_total_universe <- 0
  is_hypergeometric <- FALSE
  prob_paths <- list()
  has_na_match <- FALSE

  search_tree <- function(node, current_prob = 1, path_str = "", math_str = "") {
    if ("cases" %in% names(node)) {
      if (!is.null(node[["n"]]) && !is.na(node[["n"]])) {
        is_hypergeometric <<- TRUE
        n_total_universe <<- node[["n"]]
      }

      node_name <- if (!is.null(node[["name"]])) node[["name"]] else "Event"
      new_path <- if (path_str == "") node_name else paste0(path_str, " -> ", node_name)

      for (case in node[["cases"]]) {
        search_tree(case, current_prob, new_path, math_str)
      }
    } else {
      node_p <- if (!is.null(node[["p"]])) as.numeric(node[["p"]]) else NA_real_
      case_prob <- current_prob * node_p

      node_name <- if (!is.null(node[["name"]])) node[["name"]] else "Case"
      new_path <- if (path_str == "") node_name else paste0(path_str, " -> ", node_name)
      p_label <- if (is.na(node_p)) "?" else sprintf("%g", round(node_p, 6))
      new_math <- if (math_str == "") p_label else paste0(math_str, " * ", p_label)

      current_nodes <- trimws(unlist(strsplit(new_path, "->")))

      if (match_path(target_name, current_nodes)) {
        if (is.na(case_prob)) {
          has_na_match <<- TRUE
        } else {
          total_prob <<- total_prob + case_prob
        }
        if (!is.null(node[["n"]]) && !is.na(node[["n"]])) {
          n_target <<- n_target + node[["n"]]
        }

        prob_paths[[length(prob_paths) + 1]] <<- list(
          path = new_path,
          nodes = current_nodes,
          math = new_math,
          val = case_prob
        )
      }

      if (!is.null(node[["sub_events"]])) {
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
    target_name = tail(target_name, 1),
    prob_paths = prob_paths,
    has_na_match = has_na_match
  )
}


# ==============================================================================
# 6. MOTOR PRINCIPAL DE RESOLUCIÓN: probability()
# ==============================================================================

probability <- function(on, of, geting, given_that = NA, known = NULL) {
  # 1. Acotar al evento solicitado y resolver incógnitas si existen
  scoped_E <- scope_universe(on, of$what)
  scoped_E <- solve_universe(scoped_E, known = known, verbose = TRUE)

  has_given <- !is.null(given_that) && !(length(given_that) == 1 && is.na(given_that))

  # ----------------------------------------------------------------------------
  # A. RESOLUCIÓN CONDICIONAL / BAYES (given_that)
  # ----------------------------------------------------------------------------
  if (has_given) {
    target_A_label <- paste(geting$what, collapse = ".")
    target_B_label <- paste(given_that$what, collapse = ".")

    stats_A <- find_case_stats(scoped_E, geting$what)
    stats_B <- find_case_stats(scoped_E, given_that$what)

    if (stats_A$has_na_match || stats_B$has_na_match) {
      stop("[ERROR] Hay probabilidades sin resolver (NA) en las ramas consultadas. Usa 'known = knowing(...)' para despejarlas.")
    }

    cat("\n======================================================\n")
    cat("** Setup (Conditional Probability / Bayes) **\n\n")
    cat(sprintf("Goal: P('%s' | '%s')\n\n", target_A_label, target_B_label))

    cat(sprintf("1. Evidence P('%s') [Total Probability]:\n", target_B_label))
    sum_B <- 0
    for (i in seq_along(stats_B$prob_paths)) {
      pp <- stats_B$prob_paths[[i]]
      cat(sprintf("  Path %d: %s\n", i, pp$path))
      cat(sprintf("          = %s = %g\n", pp$math, round(pp$val, 6)))
      sum_B <- sum_B + pp$val
    }
    cat(sprintf("\n  Total P('%s') = %g\n\n", target_B_label, round(sum_B, 6)))

    # Intersección bidireccional (funciona tanto si A es ancestro de B como descendiente)
    cat(sprintf("2. Intersection P('%s' ∩ '%s'):\n", target_A_label, target_B_label))
    sum_intersection <- 0
    seen_paths <- character(0)

    for (pp in stats_B$prob_paths) {
      if (contains_path(geting$what, pp$nodes) && !(pp$path %in% seen_paths)) {
        cat(sprintf("  Match: %s\n", pp$path))
        cat(sprintf("         = %s = %g\n", pp$math, round(pp$val, 6)))
        sum_intersection <- sum_intersection + pp$val
        seen_paths <- c(seen_paths, pp$path)
      }
    }
    for (pp in stats_A$prob_paths) {
      if (contains_path(given_that$what, pp$nodes) && !(pp$path %in% seen_paths)) {
        cat(sprintf("  Match: %s\n", pp$path))
        cat(sprintf("         = %s = %g\n", pp$math, round(pp$val, 6)))
        sum_intersection <- sum_intersection + pp$val
        seen_paths <- c(seen_paths, pp$path)
      }
    }

    cat(sprintf("\n  P('%s' ∩ '%s') = %g\n\n", target_A_label, target_B_label, round(sum_intersection, 6)))

    res_p <- sum_intersection / sum_B
    cat("** P (Conditional / Bayes) **\n")
    cat(sprintf("P('%s' | '%s') = P('%s' ∩ '%s') / P('%s')\n",
                target_A_label, target_B_label, target_A_label, target_B_label, target_B_label))
    cat(sprintf("  = %g / %g\n", round(sum_intersection, 6), round(sum_B, 6)))
    cat(sprintf("  = %.5f\n\n", res_p))

    return(invisible(res_p))
  }

  # ----------------------------------------------------------------------------
  # B. RESOLUCIÓN HIPERGEOMÉTRICA / BINOMIAL
  # ----------------------------------------------------------------------------
  action_n <- of$n
  event_name <- of$what
  cond_n <- geting$n
  target <- geting$what
  cond_mode <- geting$type

  stats <- find_case_stats(scoped_E, target)

  if (stats$has_na_match) {
    stop("[ERROR] Hay probabilidades sin resolver (NA) en las ramas consultadas. Usa 'known = knowing(...)' para despejarlas.")
  }

  cat("\n======================================================\n")

  if (stats$is_hyper && length(stats$prob_paths) == 1 && !grepl("->.*->.*->", stats$prob_paths[[1]]$path)) {
    N <- stats$n_total
    K <- stats$n_target
    n <- action_n

    cat("** Setup **\n\n")
    cat(sprintf("Total elements (N) = %g\n", N))
    cat(sprintf("Target elements (K) = %g (%s)\n", K, stats$target_name))
    cat(sprintf("Other elements = %g\n", N - K))
    cat(sprintf("Selection (n) = %d\n\n", n))

    cat("** Definitions **\n\n")
    cat(sprintf("A = Select %d times and obtain '%s' %s %d time(s)\n", n, stats$target_name, cond_mode, cond_n))
    cat(sprintf("E = Select %d times from %g\n\n", n, N))

    cat("** Definitions numbers **\n\n")
    total_E <- choose(N, n)
    cat(sprintf("E = C(%g,%d)\n  = %g cases\n\n", N, n, total_E))

    k_range <- switch(
      cond_mode,
      "exact" = cond_n,
      "at_least" = cond_n:min(n, K),
      "less_equal" = 0:min(cond_n, K)
    )

    total_A_cases <- 0
    str_A <- ""
    for (k_val in k_range) {
      if (k_val <= K && (n - k_val) <= (N - K)) {
        ways <- choose(K, k_val) * choose(N - K, n - k_val)
        total_A_cases <- total_A_cases + ways
        if (nchar(str_A) > 0) str_A <- paste0(str_A, " + ")
        str_A <- paste0(str_A, sprintf("[C(%g,%d) * C(%g,%d)]", K, k_val, N - K, n - k_val))
      }
    }

    res_p <- total_A_cases / total_E
    cat(sprintf("A = %s\n  = %g cases\n\n", str_A, total_A_cases))
    cat("** P **\n")
    cat("P(A) = |A| / |E|\n")
    cat(sprintf("     = %g / %g\n", total_A_cases, total_E))
    cat(sprintf("     = %.5f\n\n", res_p))

    return(invisible(res_p))
  }

  # Resolución Binomial / Probabilidad Total
  p <- stats$p
  n <- action_n

  cat("** Setup **\n\n")
  if (length(stats$prob_paths) > 0) {
    cat(sprintf("Base Probability for '%s' (Total Probability):\n", paste(target, collapse = ".")))
    sum_str <- ""
    for (i in seq_along(stats$prob_paths)) {
      pp <- stats$prob_paths[[i]]
      cat(sprintf("  Path %d: %s\n", i, pp$path))
      cat(sprintf("          = %s\n", pp$math))
      if (grepl("\\*", pp$math)) {
        cat(sprintf("          = %g\n", round(pp$val, 6)))
      }
      if (nchar(sum_str) > 0) sum_str <- paste0(sum_str, " + ")
      sum_str <- paste0(sum_str, round(pp$val, 6))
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
  k_range <- switch(
    cond_mode,
    "exact" = cond_n,
    "at_least" = cond_n:n,
    "less_equal" = 0:cond_n
  )

  total_prob <- 0
  cat("A = Sum of cases:\n")
  for (k_val in k_range) {
    prob_k <- choose(n, k_val) * (p^k_val) * ((1 - p)^(n - k_val))
    total_prob <- total_prob + prob_k
    cat(sprintf("    k=%d -> C(%d,%d) * (%.4f)^%d * (%.4f)^%d = %.4f\n",
                k_val, n, k_val, p, k_val, 1 - p, n - k_val, prob_k))
  }

  cat("\n** P **\n")
  cat("P(A) = Sum of calculated probabilities\n")
  cat(sprintf("     = %.5f\n\n", total_prob))

  invisible(total_prob)
}
