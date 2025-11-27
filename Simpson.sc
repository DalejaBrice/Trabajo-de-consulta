//Metodo Simpson 1/3
def integracion(f: Double => Double, a: Double, b: Double): Double =
  val x = (a + b) / 2
  (b - a) * (f(a) + 4 * f(x) + f(b)) / 6

// Función para calcular error

def error(valorEsperado: Double, valorObtenido: Double): Double =
  math.abs(valorEsperado - valorObtenido)
//Integrales
val i1 = integracion(x => -x*x + 8*x - 12, 3, 5)
val e1 = error(7.33, i1)

val i2 = integracion(x => 3*x*x, 0, 2)
val e2 = error(8, i2)

val i3 = integracion(x => x + 2*math.pow(x,2) - math.pow(x,3) + 5*math.pow(x,4), -1, 1)
val e3 = error(3.333, i3)

val i4 = integracion(x => (2*x + 1) / (x*x + x), 1, 2)
val e4 = error(1.09861, i4)

val i5 = integracion(x => math.exp(x), 0, 1)
val e5 = error(1.71828, i5)

val i6 = integracion(x => 1 / (x - 1), 2, 3)
val e6 = error(0.828427, i6)

val i7 = integracion(x => 1 / (1 + x*x), 0, 1)
val e7 = error(0.785398, i7)
