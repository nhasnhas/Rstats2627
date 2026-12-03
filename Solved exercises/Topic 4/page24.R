
# > E = insert_cases()
#
# Ingresando nuevo escenario (Nivel 1):
#   Nombre:
#   > experiment1
# ¿Vas a ingresar probabilidades (P) o conteos totales de elementos (N)? (P/N)
# > P
# Número de casos:
#   > 2
# Nombre para los casos? (*M*anual, *N*umeros, *L*etras)
# > M
# Nombre para el caso 1:
#   > Disease
# Nombre para el caso 2:
#   > No Disease
# Tienen todos los casos la misma probabilidad? (S/N)
# > N
# Probabilidad (0-1, R para el resto) de que ocurra "Disease"
# > 0.2
# Probabilidad (0-1, R para el resto) de que ocurra "No Disease"
# > R
# Probabilidad de que ocurra "No Disease": 0.800000
# Tiene cada evento sub-eventos? (S/N)
# > S
#
# --- Configurando sub-eventos para el caso: Disease ---
#
#   Ingresando nuevo escenario (Nivel 2):
#   Nombre:
#   > Has Symptom?
# ¿Vas a ingresar probabilidades (P) o conteos totales de elementos (N)? (P/N)
# > P
# Número de casos:
#   > 2
# Nombre para los casos? (*M*anual, *N*umeros, *L*etras)
# > M
# Nombre para el caso 1:
#   > Symptom
# Nombre para el caso 2:
#   > No Symptom
# Tienen todos los casos la misma probabilidad? (S/N)
# > N
# Probabilidad (0-1, R para el resto) de que ocurra "Symptom"
# > 0.9
# Probabilidad (0-1, R para el resto) de que ocurra "No Symptom"
# > R
# Probabilidad de que ocurra "No Symptom": 0.100000
# Tiene cada evento sub-eventos? (S/N)
# > N
#
# --- Configurando sub-eventos para el caso: No Disease ---
#
#   Ingresando nuevo escenario (Nivel 2):
#   Nombre:
#   > Has Symptom?
# ¿Vas a ingresar probabilidades (P) o conteos totales de elementos (N)? (P/N)
# > P
# Número de casos:
#   > 2
# Nombre para los casos? (*M*anual, *N*umeros, *L*etras)
# > M
# Nombre para el caso 1:
#   > Symptom
# Nombre para el caso 2:
#   > No Symptom
# Tienen todos los casos la misma probabilidad? (S/N)
# > N
# Probabilidad (0-1, R para el resto) de que ocurra "Symptom"
# > 0.4
# Probabilidad (0-1, R para el resto) de que ocurra "No Symptom"
# > R
# Probabilidad de que ocurra "No Symptom": 0.600000
# Tiene cada evento sub-eventos? (S/N)
# > N
#
# Finalizado ingresar evento al universo, desea introducir más? (S/N)
# > N


# la recupere usando dput(E)
E = list(list(name = "experiment1", cases = list(
  list(
    name = "Disease",
    p = 0.2,
    sub_events = list(list(
      name = "Has Symptom?", cases = list(list(name = "Symptom", p = 0.9), list(name = "No Symptom", p = 0.1))
    ))
  ),
  list(
    name = "No Disease",
    p = 0.8,
    sub_events = list(list(
      name = "Has Symptom?", cases = list(list(name = "Symptom", p = 0.4), list(name = "No Symptom", p = 0.6))
    ))
  )
)))


probability(
  on=E,
  of=doing_n_times(n = 1,what = "experiment1"),
  geting = exactly_ntimes_exactly_what(n=1, what="Symptom")
)

# extra, page 26
probability(
  on=E,
  of=doing_n_times(n = 1,what = "experiment1"),
  geting = exactly_ntimes_exactly_what(n=1, what="Disease"),
  given_that = exactly_ntimes_exactly_what(what="Symptom",1)
)