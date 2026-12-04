
import scala.collection.View.TakeRightIterator
package object ArbolSufijos {
  // Definiendo otra estructura para manipular Seq[Seq[Char]]
  abstract class Trie
  case class Nodo(car: Char, marcada: Boolean,
                  hijos: List[Trie]) extends Trie
  case class Hoja(car: Char, marcada: Boolean) extends Trie

  def raiz(t: Trie): Char = {
    t match {
      case Nodo(c, _, _) => c
      case Hoja(c, _) => c
    }
  }

  def cabezas(t: Trie): Seq[Char] = {
    t match {
      case Nodo(_, _, lt) => lt.map(t => raiz(t))
      case Hoja(c, _) => Seq[Char](c)
    }
  }

  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    // Devuelve true si la secuencia s es reconocida por el trie t, y false si no.
    def revisarNodos(s: Seq[Char], t: Trie): Boolean = {
      //recorreremos los nodos con match para saber si la cadena s pertenece a alguna combinacion del arbol
      t match {
        //caso hoja verificamos si s no esta vacio si lo esta y ademas marcada es true, devolvemos true, porque significa que la 
        //sequencia si estaba en todo el arbol, falso si no se cumple 
        case Hoja(_, marcada) => s.isEmpty

        //Caso nodo si s esta vacia devolvemos marcada que nos dice que la secuencia s si pertenece al arbol hasta ese nodo
        case Nodo(car, marcada, hijos) => if (s.isEmpty) marcada else {
          //si s no esta vacia entramos al caso de buscar al hijo del nodo en el que estamos que tenga la siguiente char de s
          val candidatos = hijos.find(h => raiz(h) == s.head)

          //hacemos match a los candidatos
          candidatos match {
            //si el primer valor cumplio la condicion es un hijo entonces hacemos recursividad sobre los s restantes y el hijo
            case Some(hijo) => revisarNodos(s.tail, hijo) 
            //el caso donde ningun hijo cumplio con el char de s devolvemos false que indica que la secuencia no pertenece a el trie
            case None => false
          }
        }
      }
    }
    //iniciamos la revision
    val res = revisarNodos(s,t)
    //devolvemos la respuesta
    res
  }

  def adicionar(s: Seq[Char], t: Trie): Trie = {
    // Adiciona una secuencia de uno o mas caracteres a un trie

    //metodo para crear los nodos a el trie original
    def adicionarNodosFaltantes(s: Seq[Char]): Trie = {
      // si el siguiente elemento de s no existe creamos una hoja con los datos, si no significa que tenemso que crear un nodo y
      // hacer recursividad para seguir armando los nodos con los elementos de s que falten
      if (s.tail.isEmpty) Hoja(car = s.head, marcada = true) else Nodo(car = s.head, marcada = false, hijos=List(adicionarNodosFaltantes(s.tail)))
    }

    //revisa los nodos y hojas para ver si la secuencia s esta y hasta donde llega luego llama a
    // adicionarNodoFaltantes is es encesario y devuelve el nuevo trie con los nodos nuevos adicionados
    def revisarNodosAdicionar(s: Seq[Char], t: Trie): Trie = {
      //hacemos recon de patrones sobre hoja y nodo
      t match {
        //en el caso hoja parecido a pertence verificamso si s esta vacio si lo esta significa que la combinacion ya estaba por
        // lo tanto solo nos aseguramso de que marcada de hoja quede true, si no significa que uan parte de la secuencia no esta en el arbor 
        //y tenemos que agregar la parte de la secuencia que falta, creamos el nodo con los datos pero a sus hijos le adicionamos los faltantes
        // con la funcion previamente creada
        case Hoja(car, marcada) => if (s.isEmpty) Hoja(car, marcada=true) else Nodo(car, marcada,hijos=List(adicionarNodosFaltantes(s)))
        //en el caso nodo verificamso si s esta vacio si lo esta solo marcamos ese nodo como true, del o contrario iniciamos la busqueda
        // de un hijo que prosiga la siguiente s
        case Nodo(car, marcada, hijos) => if (s.isEmpty) Nodo(car, marcada=true, hijos) else {
          //buscamos en sus hijos quien tiene la siguiente s en su car apoyandonos de la funcion raiz
          val candidatos = hijos.find(h => raiz(h) == s.head)
          //hacemos match sobre los candidatos
          candidatos match {
            //si hay un hijo que cumple
            case Some(hijo) => {
              //creamos los nuevos hijos, porque? basicmaente si operamso sobre hijo estariamso eliminando todo lo anterior osea como tenemso que devolver el trie completo
              // entonces desde aqui inciamos una recursividad que espera la sigueinte revision de el hijo que cumplio que el siguiente s que estaba en 
              //el sin matar a sus hermanos
              val nuevosHijos = hijos.map(h => if(raiz(h) == s.head) revisarNodosAdicionar(s.tail, h) else h)
              Nodo(car, marcada, nuevosHijos)
            }
            //dondeno encontro ningun hijo que cumpliera el siguiente s entonces desde hay tenemso que adicionar la secuencia que falta
            //llamamos a nuestra funcion adicionar entregandole los s y los agrege a la lista de hijos del nodo
            case None => Nodo(car,marcada,adicionarNodosFaltantes(s) :: hijos)
          }
        }
      }
    }
    //inciamos 
    val res = revisarNodosAdicionar(s,t)
    //devolvemso la respuesta que es un trie
    res
  }

  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    // dada una secuencia no vacia de secuencias devuelve el arbol de sufijos asociado a esas secuencias
    //generamos el trie con el nodo raiz
    val t: Trie = Nodo(car=' ',marcada = false,hijos = List())
    //Crea los subfijos sin la cadena vacia es decir para coleccion ag, ca, gc donde _ representa cada secuencia de ss una por una, donde .tailts 
    //genera la secuencia completa, y va quitando la primera letra es decir nos quedamso con la cola
    //ejemplo: List(1,2,3).tails = Iterator(List(1,2,3), List(2,3), List(3), Nil)
    //luego con _.nonEmpty elimina el Nil y .toSeq lo tranforma de una lista a una sequencia de sequencias ya que tails devuelve un iterador
    //     Secuencia	Sufijos no vacíos
    // ag	ag, g
    // ca	ca, a
    // gc	gc, c

    // El resultado es:

    // [ag, g, ca, a, gc, c]
    val secuenciasysubfijos = ss.flatMap(_.tails.filter(_.nonEmpty).toSeq)

    //haora vamos a añadir cada secuanciaysubfijos al trie, recorremos secuencias de subfijo de izquierda a derecha pasandole t que es nuestro trie raiz
    //definiendo un arbolacc como acumulador quien llevara el arbol a medida que lo vamos armando, y elemento que representa el elemento actual a añadir al arbol
    //y llamamos a adicionar entregandole el acumulador y la secuencia o combinacion al arbol acumulado
    val trie=secuenciasysubfijos.foldLeft(t){(arbolAcc, elemento) =>  adicionar(elemento,arbolAcc)}
    //devolvemos el trie
    trie
  }
}