// ЛР1 "Теплица", вариант 10
//   Свои монады

trait Monad[M[_]]:
  def pure[A](a: A): M[A]
  def flatMap[A, B](ma: M[A])(f: A => M[B]): M[B]
  def map[A, B](ma: M[A])(f: A => B): M[B] = flatMap(ma)(a => pure(f(a)))

//  Reader
case class Reader[E, A](run: E => A):
  def map[B](f: A => B): Reader[E, B] =
    Reader(e => f(run(e)))

  def flatMap[B](f: A => Reader[E, B]): Reader[E, B] =
    Reader(e => f(run(e)).run(e))

object Reader:
  given [E]: Monad[[x] =>> Reader[E, x]] with
    def pure[A](a: A) = Reader(_ => a)
    def flatMap[A, B](r: Reader[E, A])(f: A => Reader[E, B]) = r.flatMap(f)

//  Writer
type Log = Vector[String]

case class Writer[A](log: Log, value: A):
  def map[B](f: A => B): Writer[B] =
    Writer(log, f(value))

  def flatMap[B](f: A => Writer[B]): Writer[B] =
    val wb = f(value)
    Writer(log ++ wb.log, wb.value)

object Writer:
  given Monad[Writer] with
    def pure[A](a: A) = Writer(Vector.empty, a)
    def flatMap[A, B](w: Writer[A])(f: A => Writer[B]) = w.flatMap(f)

  def tell(msg: String): Writer[Unit] =
    Writer(Vector(msg), ())

//  State
case class State[S, A](run: S => (S, A)):
  def map[B](f: A => B): State[S, B] =
    State { s =>
      val (next, a) = run(s)
      (next, f(a))
    }

  def flatMap[B](f: A => State[S, B]): State[S, B] =
    State { s =>
      val (next, a) = run(s)
      f(a).run(next)
    }

object State:
  given [S]: Monad[[x] =>> State[S, x]] with
    def pure[A](a: A) = State(s => (s, a))
    def flatMap[A, B](s: State[S, A])(f: A => State[S, B]) = s.flatMap(f)

//  IO
case class IO[+A](private val thunk: () => A):
  def unsafeRun(): A = thunk()

  def map[B](f: A => B): IO[B] =
    IO(() => f(thunk()))

  def flatMap[B](f: A => IO[B]): IO[B] =
    IO(() => f(thunk()).unsafeRun())

object IO:
  given Monad[IO] with
    def pure[A](a: A) = IO(() => a)
    def flatMap[A, B](io: IO[A])(f: A => IO[B]) = io.flatMap(f)

// Предметные типы и конфиг

enum PlantType:
  case Tomato, Cucumber, Pepper

case class Plant(
                  kind: PlantType,
                  growth: Double,
                  moisture: Double,
                  light: Double
                )

case class Bed(id: Int, plant: Option[Plant])

case class Config(
                   waterNorm: Map[PlantType, Double],
                   lightMin: Map[PlantType, Double],
                   growthRate: Map[PlantType, Double],
                   maturity: Map[PlantType, Double]
                 )

case class GHState(
                    beds: List[Bed],
                    day: Int,
                    water: Int,
                    fertilizer: Int
                  )

val config: Config = Config(
  waterNorm  = Map(PlantType.Tomato -> 70.0, PlantType.Cucumber -> 80.0, PlantType.Pepper -> 60.0),
  lightMin   = Map(PlantType.Tomato -> 40.0, PlantType.Cucumber -> 30.0, PlantType.Pepper -> 50.0),
  growthRate = Map(PlantType.Tomato -> 2.0,  PlantType.Cucumber -> 3.0,  PlantType.Pepper -> 1.5),
  maturity   = Map(PlantType.Tomato -> 20.0, PlantType.Cucumber -> 15.0, PlantType.Pepper -> 10.0)
)

val initState: GHState = GHState(
  beds = List(
    Bed(0, Some(Plant(PlantType.Tomato, 0.0, 80.0, 50.0))),
    Bed(1, Some(Plant(PlantType.Cucumber, 0.0, 90.0, 40.0))),
    Bed(2, None)
  ),
  day = 1, water = 5, fertilizer = 3
)

//  Reader-функции

def waterNeed(kind: PlantType, moist: Double): Reader[Config, Boolean] =
  Reader(cfg => moist < cfg.waterNorm(kind))

def lightNeed(kind: PlantType, light: Double): Reader[Config, Boolean] =
  Reader(cfg => light < cfg.lightMin(kind))

def growthStep(p: Plant): Reader[Config, Plant] =
  val needW = waterNeed(p.kind, p.moisture)
  val needL = lightNeed(p.kind, p.light)
  for
    w   <- needW
    l   <- needL
    cfg <- Reader[Config, Config](identity)
  yield
    if !w && !l then p.copy(growth = p.growth + cfg.growthRate(p.kind))
    else p

def canHarvest(p: Plant): Reader[Config, Boolean] =
  Reader(cfg => p.growth >= cfg.maturity(p.kind))

// Действия с грядками (State + Writer)

type Action[A] = State[GHState, Writer[A]]

def withBed(idx: Int)(f: (GHState, Bed, Plant) => (GHState, String)): Action[Unit] =
  State { s =>
    if idx < 0 || idx >= s.beds.length then
      (s, Writer.tell(s"Грядка $idx не существует"))
    else s.beds(idx).plant match
      case None =>
        (s, Writer.tell(s"Грядка $idx пуста"))
      case Some(p) =>
        val (newState, msg) = f(s, s.beds(idx), p)
        (newState, Writer.tell(msg))
  }

def waterBed(idx: Int): Action[Unit] =
  withBed(idx) { (s, bed, p) =>
    if s.water <= 0 then (s, "Нет воды!")
    else
      val updated = p.copy(moisture = 100.0)
      val newBed = bed.copy(plant = Some(updated))
      (
        s.copy(
          beds = s.beds.updated(idx, newBed),
          water = s.water - 1
        ),
        s"Полита грядка $idx, влажность 100%"
      )
  }

def fertilizeBed(idx: Int): Action[Unit] =
  withBed(idx) { (s, bed, p) =>
    if s.fertilizer <= 0 then (s, "Нет удобрений!")
    else
      val updated = p.copy(growth = p.growth + 1.0)
      val newBed = bed.copy(plant = Some(updated))
      (
        s.copy(
          beds = s.beds.updated(idx, newBed),
          fertilizer = s.fertilizer - 1
        ),
        s"Удобрена грядка $idx, рост ${updated.growth} см"
      )
  }

def nextDay: Action[Unit] =
  State { s =>
    val newBeds = s.beds.map { bed =>
      bed.copy(plant = bed.plant.map { p =>
        val dried = p.copy(moisture = math.max(0.0, p.moisture - 10.0))
        growthStep(dried).run(config)
      })
    }
    (s.copy(beds = newBeds, day = s.day + 1), Writer.tell(s"День ${s.day + 1}"))
  }

def harvest(idx: Int): Action[Unit] =
  withBed(idx) { (s, bed, p) =>
    if canHarvest(p).run(config) then
      val emptied = bed.copy(plant = None)
      (
        s.copy(beds = s.beds.updated(idx, emptied)),
        s"Грядка $idx собрана! Урожай ${p.kind}"
      )
    else
      (s, s"Грядка $idx не готова (рост ${p.growth} < ${config.maturity(p.kind)})")
  }

// IO-сценарий

def putStr(msg: String): IO[Unit] = IO(() => print(msg))
def readStr: IO[String]          = IO(() => scala.io.StdIn.readLine())

def runAction[A](action: Action[A], state: GHState): IO[GHState] =
  IO { () =>
    val (newState, writer) = action.run(state)
    writer.log.foreach(println)
    newState
  }

val menu: String =
  """|1. Полить
     |2. Удобрить
     |3. Следующий день
     |4. Собрать
     |5. Состояние
     |6. Выход
     |> """.stripMargin

def showState(s: GHState): IO[Unit] =
  putStr(
    s"День: ${s.day}  Вода: ${s.water}  Удобрения: ${s.fertilizer}\n" +
      s.beds.map { b =>
        b.plant.fold(s"  Грядка ${b.id}: пусто")(p =>
          s"  Грядка ${b.id}: ${p.kind} рост=${p.growth} влажность=${p.moisture}%")
      }.mkString("\n") + "\n\n"
  )

def loop(state: GHState): IO[Unit] =
  for
    _   <- putStr(menu)
    cmd <- readStr
    _   <- cmd match
      case "1" => withIndex(waterBed, state)
      case "2" => withIndex(fertilizeBed, state)
      case "3" => runAction(nextDay, state).flatMap(loop)
      case "4" => withIndex(harvest, state)
      case "5" => showState(state).flatMap(_ => loop(state))
      case "6" => putStr("До свидания!\n")
      case _   => putStr("Неизвестная команда\n").flatMap(_ => loop(state))
  yield ()

def withIndex(action: Int => Action[Unit], state: GHState): IO[Unit] =
  for
    _   <- putStr("Номер грядки: ")
    idx <- readStr.map(_.toInt)
    res <- runAction(action(idx), state)
    _   <- loop(res)
  yield ()

@main def run(): Unit =
  putStr(s"=== Теплица ===\nДень: ${initState.day}\n\n").unsafeRun()
  loop(initState).unsafeRun()