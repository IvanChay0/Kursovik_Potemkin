import cats.data.EitherT
import cats.syntax.all._
import java.time.LocalDateTime
import scala.concurrent.{Future, ExecutionContext}

case class Task(
                 id: Int,
                 title: String,
                 description: String,
                 deadline: LocalDateTime,
                 completed: Boolean
               )

case class TaskView(
                     id: Int,
                     title: String,
                     description: String,
                     deadline: String,
                     deadlineStatus: DeadlineStatus,
                     completed: Boolean
                   )

case class TaskState(
                      tasks: List[Task],
                      nextId: Int
                    )

class FunctionalTaskService(implicit ec: ExecutionContext) {
  private val stateRef = new java.util.concurrent.atomic.AtomicReference[TaskState](
    TaskState(List.empty, 1)
  )

  private val priorityMap = Map(
    "overdue"  -> 0,
    "critical" -> 1,
    "warning"  -> 2,
    "today"    -> 3,
    "normal"   -> 4
  )

  def getAllTasks: Future[List[TaskView]] = Future {
    val now = LocalDateTime.now()
    val state = stateRef.get()

    state.tasks
      .map(task => taskToView(task, now))
      .sortBy(sortCriteria)
  }

  private def sortCriteria(taskView: TaskView): (Int, Int, Long, Int) = {
    if (taskView.completed) {
      (1, 999, Long.MaxValue, taskView.id)
    } else {
      val priority = priorityMap.getOrElse(taskView.deadlineStatus.urgencyClass, 5)
      val timeOrder = taskView.deadlineStatus.secondsLeft
      (0, priority, timeOrder, taskView.id)
    }
  }

  private def taskToView(task: Task, now: LocalDateTime): TaskView = {
    val status = TimeUtils.getDeadlineStatus(task.deadline, now)
    TaskView(
      task.id,
      task.title,
      task.description,
      TimeUtils.formatDateTime(task.deadline),
      status,
      task.completed
    )
  }

  
  def addTask(title: String, description: String, deadlineStr: String):
  EitherT[Future, String, TaskView] = {

    
    val parsedDate = TimeUtils.parseDateTime(deadlineStr)

    
    EitherT.fromOption[Future](
      parsedDate,
      "Неверный формат даты. Используйте yyyy-MM-dd HH:mm"
    ).map { deadline =>
      val state = stateRef.get()
      val newTask = Task(state.nextId, title, description, deadline, false)

      stateRef.set(state.copy(
        tasks = state.tasks :+ newTask,
        nextId = state.nextId + 1
      ))

      taskToView(newTask, LocalDateTime.now())
    }
  }

  
  def addTaskAsync(title: String, description: String, deadlineStr: String):
  EitherT[Future, String, TaskView] = {

    
    EitherT.fromOptionF(
      Future(TimeUtils.parseDateTime(deadlineStr)),
      "Неверный формат даты. Используйте yyyy-MM-dd HH:mm"
    ).map { deadline =>
      val state = stateRef.get()
      val newTask = Task(state.nextId, title, description, deadline, false)

      stateRef.set(state.copy(
        tasks = state.tasks :+ newTask,
        nextId = state.nextId + 1
      ))

      taskToView(newTask, LocalDateTime.now())
    }
  }

  def toggleTask(id: Int): Future[Option[TaskView]] = Future {
    val now = LocalDateTime.now()
    val oldState = stateRef.get()

    oldState.tasks.find(_.id == id).map { task =>
      val updated = task.copy(completed = !task.completed)
      stateRef.set(oldState.copy(
        tasks = oldState.tasks.map(t => if (t.id == id) updated else t)
      ))
      taskToView(updated, now)
    }
  }

  def deleteTask(id: Int): Future[Boolean] = Future {
    val oldState = stateRef.get()
    val exists = oldState.tasks.exists(_.id == id)

    if (exists) {
      stateRef.set(oldState.copy(
        tasks = oldState.tasks.filterNot(_.id == id)
      ))
    }

    exists
  }
}