//> using dep org.scala-lang.modules::scala-parallel-collections:1.3.0
import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._

package object ReconstCadenasPar {
  // Ahora versiones paralelas

  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa paralelismo de tareas
    ???
  }

  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    // Usa paralelismo de tareas y/o datos
    ???
  }

  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    // Usa paralelismo de tareas y/o datos
    ???
  }

  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    // Usa paralelismo de tareas y/o datos
    ???
  }

  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    val alfabeto = Seq('a', 'c', 'g', 't')

    def mientras(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k > n) Nil
      else {
        // se definen como funciones para ejecutarlas en secuencia o en paralelo
        def construirArbol() = arbolDeSufijos(sc)
        def generarPosibles() = for {
          sc1 <- sc
          sc2 <- sc
        } yield sc1 ++ sc2

        val paralelizar = sc.size > umbral

        // Cambio 1: paralelismo de tareas
        val (arbol, posibles) =
          if (paralelizar) parallel(construirArbol(), generarPosibles())
          else (construirArbol(), generarPosibles())

        // todas las ventanas deben estar en sc y el oraculo debe aceptar la cadena
        def esCandidata(w: Seq[Char]): Boolean =
          w.sliding(k / 2).forall(sub => pertenece(sub, arbol)) && o(w)

        // Cambio 2: paralelismo de datos
        val candidatos =
          if (paralelizar) posibles.par.filter(esCandidata).toList
          else posibles.filter(esCandidata)

        if (k == n) candidatos.headOption.getOrElse(Nil)
        else mientras(k * 2, candidatos)
      }
    }

    // caso n = 1: necesario, porque mientras empieza en k = 2
    if (n == 1) alfabeto.filter(c => o(Seq(c)))
    else mientras(2, alfabeto.map(Seq(_)).filter(c => o(c)))
  }
}