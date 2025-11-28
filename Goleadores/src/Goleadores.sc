case class Goleador(pos: Int, nombre: String, equipo: String, partidos: Int, goles: Int)

val goleadores2025: List[Goleador] = List(
  Goleador(1,  "Jorge Valencia",        "Manta F.C.",                  34, 19),
  Goleador(2,  "Rafael Monti",         "Vinotinto",                    35, 18),
  Goleador(2,  "Claudio Spinelli",     "Independiente del Valle",      31, 18),
  Goleador(4,  "Byron Palacios",       "Universidad Católica (Quito)", 36, 17),
  Goleador(4,  "Djorkaeff Reasco",     "El Nacional",                  31, 17),
  Goleador(6,  "Janner Corozo",        "Barcelona SC",                 35, 15),
  Goleador(7,  "Eber Caicedo",         "Libertad (Ecuador)",           33, 14),
  Goleador(8,  "Federico Paz",         "Macará",                       30, 12),
  Goleador(9,  "Bruno Miranda",        "Aucas",                        31, 11),
  Goleador(9,  "Brian Montenegro",     "Aucas",                        30, 11),
  Goleador(9,  "Miguel Parrales",      "Barcelona SC",                 30, 11),
  Goleador(12, "Cristian Tobar",       "Deportivo Cuenca",             36, 10),
  Goleador(12, "Michael Estrada",      "Liga de Quito",                30, 10),
  Goleador(12, "Michael Hoyos",        "Independiente del Valle",      29, 10),
  Goleador(12, "José Fajardo",         "Universidad Católica (Quito)", 24, 10),
  Goleador(16, "Walter Herrera",       "Orense",                       34, 9),
  Goleador(16, "Octavio Rivero",       "Barcelona SC",                 24, 9),
  Goleador(18, "Mauricio Alonso",      "Universidad Católica (Quito)", 34, 8),
  Goleador(18, "Christian Alemán",     "Manta F.C.",                   31, 8),
  Goleador(18, "Erick Mendoza",        "Delfín",                       23, 8),
  Goleador(18, "Michael Carcelen",     "Aucas",                        23, 8),
  Goleador(22, "Nestor Caicedo",       "Libertad (Ecuador)",           35, 7),
  Goleador(22, "Cristian Penilla",     "Mushuc Runa",                  33, 7),
  Goleador(22, "Azarias Londoño",      "Universidad Católica (Quito)", 31, 7),
  Goleador(22, "Lisandro Alzugaray",   "Liga de Quito",                29, 7),
  Goleador(22, "Luis Cano",            "Aucas",                        25, 7),
  Goleador(22, "Ismael Díaz",          "Universidad Católica (Quito)", 16, 7),
  Goleador(28, "Bryan Ramirez",        "Liga de Quito",                32, 6),
  Goleador(28, "Gabriel Villamil",     "Liga de Quito",                30, 6),
  Goleador(28, "Jorge Ordóñez",        "Deportivo Cuenca",             27, 6),
  Goleador(28, "Jeison Medina",        "Liga de Quito",                27, 6),
  Goleador(28, "Pablo Gonzalez",       "Macará",                       20, 6),
  Goleador(28, "Gabriel Cortez",       "Barcelona SC",                 20, 6),
  Goleador(34, "Fernando Cornejo",     "Liga de Quito",                32, 5),
  Goleador(34, "Danny Luna",           "Vinotinto",                    31, 5),
  Goleador(34, "Jose Cevallos",        "Emelec",                       31, 5),
  Goleador(34, "Lucas Mancinelli",     "Deportivo Cuenca",             28, 5),
  Goleador(34, "Alexis Rodríguez",     "Deportivo Cuenca",             28, 5),
  Goleador(34, "Ángel Mena",           "Orense",                       26, 5),
  Goleador(34, "Ángel Ledesma",        "Macará",                       26, 5),
  Goleador(34, "Jaime Ayoví",          "Emelec",                       25, 5),
  Goleador(34, "Jostin Alman",         "Manta F.C.",                   22, 5),
  Goleador(34, "Jean Carlos Blanco",   "Técnico Universitario",        20, 5),
  Goleador(34, "Arón Rodríguez",       "Independiente del Valle",      20, 5),
  Goleador(34, "Facundo Castelli",     "Emelec",                       19, 5),
  Goleador(34, "Jonathan Dos Santos",  "Mushuc Runa",                  16, 5),
  Goleador(47, "Jose Marrufo",         "Macará",                       35, 4),
  Goleador(47, "Carlos Arboleda",      "Libertad (Ecuador)",           34, 4),
  Goleador(47, "Wilter Ayoví",         "Libertad (Ecuador)",           34, 4),
  Goleador(47, "Eddy Mejía",           "Universidad Católica (Quito)", 34, 4)
)
val totalGoles: Int = goleadores2025.map(_.goles).sum
val equipos: List[String] = goleadores2025.map(_.equipo).distinct.sorted
val totalpartidos: Double= goleadores2025.map(_.partidos).sum.toDouble/goleadores2025.size
val efectividad: List[Double] = goleadores2025.map(e => e.goles.toDouble /  e.partidos)

val goleadoresLibertad: List[String] = goleadores2025.filter(_.equipo=="Libertad (Ecuador)").map(_.nombre)

val promedioGoles: Double = goleadores2025.map(_.goles).sum.toDouble / goleadores2025.size
val equiposgoleadores: List[String] = goleadores2025.filter(e => e.goles > promedioGoles)
  .map(_.equipo).distinct

def equipogoleadorsmayor(data: List[Goleador]): List[String] =
  val promGoles = data.map(_.goles).sum / data.size.toDouble
  data.filter(_.goles > promGoles).map(_.equipo)
    .distinct.sorted


def equiposConMasGoleadores(goleadores: List[Goleador]): List[String] = {

  val equipos = goleadores.map(_.equipo).distinct

  val cantidades = equipos.map(eq => goleadores.filter(g => g.equipo == eq).size)

  val maximo = cantidades.max

  equipos.filter(eq =>
    goleadores.filter(g => g.equipo == eq).size == maximo
  )
}


goleadores2025.groupBy(_.equipo).map((eqp, lista) => (eqp, lista.size)).maxBy(_._2)











