
//Simpson1/3
def integracion(f: Double => Double, a: Double, b: Double): Double = {
  val xMedio = (a + b) / 2.0  // f(x)
  val ancho = b - a

  (ancho / 6.0) * (f(a) + 4 * f(xMedio) + f(b))
  // sin redondear para mayor exactitud en la comprobacion de diferencia.
}

def errorAbs(exacto: Double, aprox: Double): Double =
  math.abs(exacto - aprox)
  //Math.abs = convierte cualquier número en su versión positiva.


@main def ejecutar(): Unit = {

  def mostrar(i: Int, aprox: Double, exacto: Double): Unit = {
    println(s"$i) Aproximación: $aprox   |   Exacto: $exacto   |   Error: ${errorAbs(exacto, aprox)}")
    //Aqui el margen de error se muestra en notacion cientifica ejemplo: 
    // 5.811518765928003E-4 lo que seria 0.0005811518765928003   
  }


  // ∫₃⁵ (-x² + 8x - 12) dx ≈ 7.33
  val i1 = integracion(x => -x*x + 8*x - 12, 3, 5)
  mostrar(1, i1, 7.33)

  // ∫₀² 3x² dx ≈ 8
  val i2 = integracion(x => 3 * x * x, 0, 2)
  mostrar(2, i2, 8.0)

  // ∫₋¹¹ (x + 2x² − x³ + 5x⁴) dx ≈ 3.333
  val i3 = integracion(x => x + 2*x*x - x*x*x + 5*math.pow(x,4), -1, 1)
  mostrar(3, i3, 3.333)

  // ∫₁² (2x + 1) / (x² + x) dx ≈ 1.09861
  val i4 = integracion(x => (2*x + 1) / (x*x + x), 1, 2)
  mostrar(4, i4, 1.09861)

  // ∫₀¹ eˣ dx ≈ 1.71828
  val i5 = integracion(x => math.exp(x), 0, 1)
  mostrar(5, i5, 1.71828)

  // ∫₂³ 1 / √(x − 1) dx ≈ 0.828427
  val i6 = integracion(x => 1.0 / math.sqrt(x - 1), 2, 3)
  mostrar(6, i6, 0.828427)

  // ∫₀¹ 1 / (1 + x²) dx ≈ 0.785398
  val i7 = integracion(x => 1.0 / (1 + x*x), 0, 1)
  mostrar(7, i7, 0.785398)
}
