# ==============================================================================
# Guía Práctica 6 - Introducción a la Programación
# ==============================================================================
# Recordar usar las anotaciones de tipado en todas las variables.
# Por ejemplo: def funcion (numero: int) -> bool:
# En los ejercicios se pueden usar funciones matemáticas como por ejemplo: sqrt, round, floor, ceil, %.
# ==============================================================================

# ------------------------------------------------------------------------------
# Ejercicio 1. Definir las siguientes funciones y procedimientos:
# ------------------------------------------------------------------------------
import math 

# 1. problema imprimir_hola_mundo ()
# requiere: { True}
# asegura: {imprime "¡Hola mundo!" por consola}
def imprimir_hola_mundo() -> str: 
    print("Hola mundo!")

# imprimir_hola_mundo()

# 2. imprimir_un_verso(): que imprima un verso de una canción que vos elijas,
# respetando los saltos de línea mediante el caracter \n.
def imprimir_un_verso() -> str: 
    print("Desde lo profundo \nde los cromosomas \nDe los asistentes \na la discoteca \nun mandato transparente")

# imprimir_un_verso()

# 3. raizDe2(): que devuelva la raíz cuadrada de 2 con 4 decimales. Ver función round
def raiz_de_dos(num: int) -> float: 
    sqrtDeNum = math.sqrt(num)
    redondearNum = round(sqrtDeNum, 4)
    print(redondearNum)
    
# 4. factorial_de_dos()
# problema factorial_2(): Z
# requiere: {True}
# asegura: {res=2!}
def factorial_de_dos() -> int:
    return 2*1

# 5. perimetro(): que devuelva el perímetro de la circunferencia de radio 1.
# Utilizar la biblioteca math mediante el comando import math y la constante math.pi
# problema perimetro (): R
# requiere: { True}
# asegura: {res=2*pi}
def perimetro() -> int:
    return 2 * math.pi * 1


# ------------------------------------------------------------------------------
# Ejercicio 2. Definir las siguientes funciones y procedimientos con parámetros:
# ------------------------------------------------------------------------------

# 1. problema imprimir_saludo (in nombre: String)
# requiere: {True}
# asegura: {imprime "Hola < nombre "por pantalla}
def imprimir_saludo() -> str:
    user_input = input("Ingrese su nombre: ")
    print("Hola " + user_input + ", como estas?")

# 2. raiz_cuadrada_de (numero): que devuelva la raíz cuadrada del número.
def raiz_cuadrada_de(num: int) -> float:
    return math.sqrt(num)

# 3. fahrenheit_a_celsius(temp_far): que convierta una temperatura en grados Fahrenheit a grados Celcius.
# problema fahrenheit_a_celsius (in t: R): R
# requiere: { True }
# asegura: {res=((t-32)*5)/9}
def fahrenheit_a_celsius(temp_far: float) -> float: 
    return ((temp_far - 32)* 5)/9

# 4. imprimir_dos_veces(estribillo): que imprima dos veces el estribillo de una canción.
# Nota: Analizar el comportamiento del operador (*) con strings.
def imprimir_dos_veces(estribillo: str) -> str: 
    estribillo_repetido = (estribillo + "\n")*2
    print(estribillo_repetido)

# 5. problema es_multiplo_de (in n: Z, in m:Z): Bool
# requiere: {m != 0}
# asegura: {(res = true) <-> (existe un k E Z tal que n = m*k)}
def es_multiplo_de(x:int, y:int) -> bool: 
    if (x % y == 0):
        return True 
    return False

# 6. es_par (numero): que indique si numero es par (usar la función es_multiplo_de()).
def es_par(num:int) -> bool: 
    if (num % 2 == 0):
        return True
    return False 

# 7. cantidad_de_pizzas(comensales, min_cant_de_porciones): que devuelva la cantidad de pizzas que necesitamos
# para que cada comensal coma como mínimo min_cant_de_porciones porciones de pizza.
# Considere que cada pizza tiene 8 porciones y que se prefiere que sobren porciones.
def cantidad_de_pizzas(comensales:int, min_cant_de_porciones:int) -> int: 
    porcionesTotales = min_cant_de_porciones * comensales 
    pizzasRedondeasHaciaArriba = math.ceil(porcionesTotales / 8)
    return pizzasRedondeasHaciaArriba

# ------------------------------------------------------------------------------
# Ejercicio 3. Resuelva los siguientes ejercicios utilizando los operadores lógicos and, or, not.
# Resolverlos sin utilizar alternativa condicional (if).
# ------------------------------------------------------------------------------

# 1. alguno_es_0(numero1, numero2): dados dos números racionales, decide si alguno de los dos es igual a 0.
def alguno_es_0(x: float, y:float) -> bool: 
    return (x == 0 or y == 0)

# 2. ambos_son_0(numerol, numero2): dados dos números racionales, decide si ambos son iguales a 0.
def ambos_son_0(x:int , y:int) -> bool: 
    return (x == 0 and y == 0)

# 3. problema es_nombre_largo (in nombre: String): Bool
# requiere: { True }
# asegura: {(res=true) <-> (3 <= |nombre| <= 8)}
def es_nombre_largo(nombre:str) -> bool: 
    len_nombre = len(nombre) 
    return (len_nombre <= 8 and len_nombre >= 3 )

# 4. es_bisiesto (año): que indica si un año tiene 366 días.
# Recordar que un año es bisiesto si es múltiplo de 400, o bien es múltiplo de 4 pero no de 100.
def es_bisiesto(anio: int) -> bool: 
    return (anio % 4 == 0 and anio % 100 != 0)

# ------------------------------------------------------------------------------
# Ejercicio 4. Programar usando composición de funciones.
# ------------------------------------------------------------------------------
# En una plantación de pinos, de cada árbol se conoce la altura expresada en metros.
# El peso de un pino se puede estimar a partir de la altura de la siguiente manera:
# - 3 kg por cada centímetro hasta 3 metros,
# - 2 kg por cada centímetro arriba de los 3 metros.
# Los pinos se usan para llevarlos a una fábrica de muebles, a la que le sirven árboles de entre 400 y 1000 kilos.
# Definir las siguientes funciones, deducir qué parámetros tendrán a partir del enunciado.
# Se pueden usar funciones auxiliares si fuese necesario para aumentar la legibilidad.

# 1. Definir la función peso_pino
def peso_pino(altura:float) -> float: 
    alturaEnCM = altura * 100 
    if (alturaEnCM >= 300): 
        return alturaEnCM * 3 + (alturaEnCM - 300) * 2
    return alturaEnCM * 3

# 2. Definir la función es_peso_util, recibe un peso en kg y responde si un pino de ese peso le sirve a la fábrica.
def es_peso_util(peso_pino:float) -> bool: 
    return (peso_pino >= 400 and peso_pino <= 1000)

# 3. Definir la función sirve_pino, recibe la altura de un pino y responde si un pino de ese peso le sirve a la fábrica.
# 4. Definir sirve_pino usando composición de funciones.
def sirve_pino(altura:float) -> float: 
    pesoDelPino = peso_pino(altura)
    esUtilElPeso = es_peso_util(pesoDelPino)
    return esUtilElPeso

# ------------------------------------------------------------------------------
# Ejercicio 5. Implementar los siguientes problemas de alternativa condicional (if/else).
# Los enunciados pueden no ser del todo claros, especificar los problemas en nuestro lenguaje de especificación
# y programar en base a tu propuesta de especificación.
# ------------------------------------------------------------------------------

# 1. devolver_el_doble_si_es_par(numero): que devuelve el doble del número en caso de ser par y el mismo número en
# caso contrario.
def devolver_el_doble_si_es_par(num:int) -> int:
    if (num % 2 == 0): 
        return num * 2
    return num 

# 2. devolver_valor_si_es_par_sino_el_que_sigue(numero): que devuelve el mismo número si es par y sino el siguiente.
def devolver_valor_si_es_par_sino_el_que_sigue(num: int) -> int: 
    if (num % 2 == 0): 
        return num 
    return num + 1

# 3. devolver_el_doble_si_es_multiplo3_el_triple_si_es_multiplo9 (numero). En otro caso devolver el número original.
# Analizar distintas formas de implementación (usando un if-then-else, y 2 if, usando alguna opción de operación
# lógica), ¿todas funcionan? ¿Cuál es el resultado si la entrada es 18?
def devolver_el_doble_si_es_multiplo3_el_triple_si_es_multiplo9(num: int) -> int: 
    if (num % 9 == 0):
        return num * 3 
    elif (num % 3 == 0): 
        return num * 2 
    return num 

# 4. lindo_nombre (nombre) que dado un nombre, si la longitud es igual o mayor a 5 devolver una frase que diga "Tu
# nombre tiene muchas letras!" y sino, "Tu nombre tiene menos de 5 caracteres".
def lindo_nombre(nombre:str) -> str:
    if (len(nombre) >= 5): 
        return "Tu nombre tiene muchas letras!"
    return "Tu nombre tiene menos de 5 caracteres"

# 5. elRango (numero) que imprime por pantalla "Menor a 5" si el número es menor a 5, "Entre 10 y 20 si el número está
# en ese rango y "Mayor a 20" si el número es mayor a 20.
def elRango(num:int) -> str: 
    if (num < 5): 
        return "Menor a 5"
    elif (num >= 5 and num <= 10 ):
        return "Entre 10 y 20"
    elif (num > 20):
        return "Mayor a 20"