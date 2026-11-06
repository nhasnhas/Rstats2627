# > E = insert_cases()
#
# Ingresando nuevo escenario (Nivel 1):
#   Nombre:
#   > experimento2
# ¿Vas a ingresar probabilidades (P) o conteos totales de elementos (N)? (P/N)
# > P
# Número de casos:
#   > 2
# Nombre para los casos? (*M*anual, *N*umeros, *L*etras)
# > M
# Nombre para el caso 1:
#   > Flu
# Nombre para el caso 2:
#   > No FLu
# Tienen todos los casos la misma probabilidad? (S/N)
# > N
# Probabilidad (0-1, R para el resto) de que ocurra "Flu"
# > 0.1
# Probabilidad (0-1, R para el resto) de que ocurra "No FLu"
# > R
# Probabilidad de que ocurra "No FLu": 0.900000
# Tiene cada evento sub-eventos? (S/N)
# > S
#
# --- Configurando sub-eventos para el caso: Flu ---
#
#   Ingresando nuevo escenario (Nivel 2):
#   Nombre:
#   > resultado
# ¿Vas a ingresar probabilidades (P) o conteos totales de elementos (N)? (P/N)
# > P
# Número de casos:
#   > 2
# Nombre para los casos? (*M*anual, *N*umeros, *L*etras)
# > M
# Nombre para el caso 1:
#   > +
#   Nombre para el caso 2:
#   > -
#   Tienen todos los casos la misma probabilidad? (S/N)
# > N
# Probabilidad (0-1, R para el resto) de que ocurra "+"
# > 0.95
# Probabilidad (0-1, R para el resto) de que ocurra "-"
# > R
# Probabilidad de que ocurra "-": 0.050000
# Tiene cada evento sub-eventos? (S/N)
# > N
#
# --- Configurando sub-eventos para el caso: No FLu ---
#
#   Ingresando nuevo escenario (Nivel 2):
#   Nombre:
#   > resultado
# ¿Vas a ingresar probabilidades (P) o conteos totales de elementos (N)? (P/N)
# > P
# Número de casos:
#   > 2
# Nombre para los casos? (*M*anual, *N*umeros, *L*etras)
# > M
# Nombre para el caso 1:
#   > +
#   Nombre para el caso 2:
#   > -
#   Tienen todos los casos la misma probabilidad? (S/N)
# > N
# Probabilidad (0-1, R para el resto) de que ocurra "+"
# > 0.1
# Probabilidad (0-1, R para el resto) de que ocurra "-"
# > R
# Probabilidad de que ocurra "-": 0.900000
# Tiene cada evento sub-eventos? (S/N)
# > N
#
# Finalizado ingresar evento al universo, desea introducir más? (S/N)
# > N

E = list(list(name = "experimento2", cases = list(
  list(
    name = "Flu",
    p = 0.1,
    sub_events = list(list(
      name = "resultado", cases = list(list(name = "+", p = 0.95), list(name = "-", p = 0.05))
    ))
  ),
  list(
    name = "No FLu",
    p = 0.9,
    sub_events = list(list(
      name = "resultado", cases = list(list(name = "+", p = 0.1), list(name = "-", p = 0.9))
    ))
  )
)))


probability(
  on = E,
  of = doing_n_times(1, "experimento2"),
  geting = exactly_ntimes_exactly_what(n = 1, what = "Flu"),
  given_that = exactly_ntimes_exactly_what(n = 1, what = "+")
) 