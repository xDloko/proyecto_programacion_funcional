import ArbolSufijos._
import Oraculo._

package object ReconstCadenas {

  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    Seq()
  }

  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    Seq()
  }

  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    Seq()
  }



  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    // Usa el filtro para ir mas rapido

    //alfabeto de oraculo
    val alfabeto = Seq('a', 'c', 'g', 't')

    //recursividad while
    def mientras(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      //caso base, k supero el tamaño de n
      if (k > n) Nil 
      //crear los posibles candidatos antes de llamar el oraculo
      else {val posibles = (for {
        //creamos todas las combinaciones sc posibles
          sc1 <- sc
          sc2 <- sc
        } yield sc1 ++ sc2 )
        //filtro antes de llamar al oraculo

        //filtro #1 el que cambia de turbo a turbomejorado
        //Corta los posibles en ventanas contiguas (una frente a la otra) de k/2 es decir si k=2 --> entonces ventanas de 1 (de seq:"ag" a
        //iterando sobre: seq"a", seq"g" ) y forall pregunta si todas las ventanas estan en sc es decir: seq"a" esta en ["a","c","g"]
        //si todas son true forall deja pasar "ag"
        val filtroventanas = posibles.filter(w => w.sliding(k/2).forall(sub => sc.contains(sub)))
        //Filtro #2 de todas las combinaciones filtrmos todas las que realemnte estan en la cadena que buscamos
        val candidatos = filtroventanas.filter(o)

        //parada: si llegamos a k == n y no tenemos una lista vacia devolvemos los candidatos, que para el caso ya debio encontrarse el 
        //candidato que cumple toda la cadena de seq
        if k == n then ( if (candidatos.nonEmpty) candidatos.head else Nil)
        //Sino volvemos al bucle multiplicando k*2 y llevandonos los candidatos que posteriormente sera tranformados en 
        //otras combinaciones seq de n=4 hasta que n == k 
        else mientras(k*2, candidatos)
      }
    }

    //arranque: nos quitamos el caso de n = 1, no es necesario pero lo recomendo la IA
    if n == 1 then alfabeto.filter(c => o(Seq(c)))
    //alfabeto.map(Seq(_)) --> Transformamos cada caracter en una secuencia de un solo elemento Seq(Seq('a'), Seq('c'), Seq('g'), Seq('t')) y con .filter(o)
    //filtramos que letras no estan en la secuencia a encontrar, es decir si no tiene ejemplo "agca": 'a', 'c', 'g' --> true 't' --> false (se filtra)
    //quitamos de una vez ('t'), asi posteriormente no hacemos combinaciones que no existen
    //y iniciamos la primera llamada de mientras
    else mientras(2, alfabeto.map(Seq(_)).filter(o))

  }

  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oraculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 tambien son subsecuencias de s
    // Usa el filtro para ir mas rapido
    // Usa arboles de sufijos para guardar Seq[Seq[Char]]

    //alfabeto de oraculo


    //recursividad while
    def mientras(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      //crear arbol de sufijos de sc
      val arbol = arbolDeSufijos(sc)
      //caso base, k supero el tamaño de n
      if (k > n) Nil 
      //crear los posibles candidatos antes de llamar el oraculo
      else {val posibles = (for {
        //creamos todas las combinaciones sc posibles
          sc1 <- sc
          sc2 <- sc
        } yield sc1 ++ sc2 )

        // print("Candidatas para k="+k)
        // println(posibles)
        //filtro antes de llamar al oraculo

        //filtro #1 el que cambia de turbo a turbomejorado
        //sliding genera todas las ventanas solapadas de tamaño k/2 (avanzando de a un símbolo) que estan en sc es decir si k=2 --> entonces ventanas de 1 (de seq:"ag" a
        //iterando sobre: seq"a", seq"g" ) y forall pregunta si todas las ventanas estan en sc es decir: seq"a" esta en ["a","c","g"]
        //si todas son true forall deja pasar "ag"
        val filtroventanas = posibles.filter(w => w.sliding(k/2).forall(sub => pertenece(sub,arbol)))
        // println("filtroventanas ="+filtroventanas)
        //Filtro #2 de todas las combinaciones filtrmos todas las que realemnte estan en la cadena que buscamos
        val candidatos = filtroventanas.filter(o)

        //parada: si llegamos a k == n y no tenemos una lista vacia devolvemos los candidatos, que para el caso ya debio encontrarse el 
        //candidato que cumple toda la cadena de seq
        if k == n then ( if (candidatos.nonEmpty) candidatos.head else Nil)
        //Sino volvemos al bucle multiplicando k*2 y llevandonos los candidatos que posteriormente sera tranformados en 
        //otras combinaciones seq de n=4 hasta que n == k 
        else mientras(k*2, candidatos)
      }
    }

    //arranque: nos quitamos el caso de n = 1, no es necesario pero lo recomendo la IA
    if n == 1 then alfabeto.filter(c => o(Seq(c)))
    //alfabeto.map(Seq(_)) --> Transformamos cada caracter en una secuencia de un solo elemento Seq(Seq('a'), Seq('c'), Seq('g'), Seq('t')) y con .filter(o)
    //filtramos que letras no estan en la secuencia a encontrar, es decir si no tiene ejemplo "agca": 'a', 'c', 'g' --> true 't' --> false (se filtra)
    //quitamos de una vez ('t'), asi posteriormente no hacemos combinaciones que no existen
    //y iniciamos la primera llamada de mientras
    else mientras(2, alfabeto.map(Seq(_)).filter(o))
    
  }
}