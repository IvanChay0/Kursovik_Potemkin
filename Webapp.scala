import akka.actor.ActorSystem
import akka.http.scaladsl.Http
import akka.http.scaladsl.server.Directives._
import akka.http.scaladsl.server.Route
import akka.http.scaladsl.marshallers.sprayjson.SprayJsonSupport._
import spray.json._
import java.time.LocalDateTime
import scala.concurrent.{ExecutionContext, Future}
import scala.io.Source
import scala.util.{Success, Failure}

trait JsonFormats extends DefaultJsonProtocol {
  implicit val deadlineStatusFormat: RootJsonFormat[DeadlineStatus] =
    jsonFormat4(DeadlineStatus.apply)
  implicit val taskViewFormat: RootJsonFormat[TaskView] =
    jsonFormat6(TaskView.apply)
  implicit val taskRequestFormat: RootJsonFormat[TaskRequest] =
    jsonFormat3(TaskRequest.apply)
}

case class TaskRequest(
                        title: String,
                        description: String,
                        deadline: String
                      )

object WebApp extends App with JsonFormats {
  implicit val system: ActorSystem = ActorSystem("task-system")
  implicit val ec: ExecutionContext = system.dispatcher

  val taskService = new FunctionalTaskService()

  val route: Route = {
    pathEndOrSingleSlash {
      get {
        val html = Source.fromResource("static/index.html").mkString
        complete(
          akka.http.scaladsl.model.HttpEntity(
            akka.http.scaladsl.model.ContentTypes.`text/html(UTF-8)`,
            html
          )
        )
      }
    } ~
      path("api" / "tasks") {
        get {
          onComplete(taskService.getAllTasks) {
            case Success(tasks) => complete(tasks)
            case Failure(ex) => complete(500, s"Ошибка: ${ex.getMessage}")
          }
        } ~
          post {
            entity(as[TaskRequest]) { request =>
              onComplete(taskService.addTask(
                request.title,
                request.description,
                request.deadline
              ).value) {
                case Success(Right(task)) => complete(task)
                case Success(Left(error)) => complete(400, error)
                case Failure(ex) => complete(500, s"Ошибка: ${ex.getMessage}")
              }
            }
          }
      } ~
      path("api" / "tasks" / IntNumber / "toggle") { id =>
        post {
          onComplete(taskService.toggleTask(id)) {
            case Success(Some(task)) => complete(task)
            case Success(None) => complete(404, "Задача не найдена")
            case Failure(ex) => complete(500, s"Ошибка: ${ex.getMessage}")
          }
        }
      } ~
      path("api" / "tasks" / IntNumber) { id =>
        delete {
          onComplete(taskService.deleteTask(id)) {
            case Success(true) => complete("OK")
            case Success(false) => complete(404, "Задача не найдена")
            case Failure(ex) => complete(500, s"Ошибка: ${ex.getMessage}")
          }
        }
      } ~
      path("api" / "time") {
        get {
          complete(JsObject("currentTime" -> JsString(TimeUtils.formatDateTime(LocalDateTime.now()))))
        }
      }
  }

  def bindServer(port: Int): Unit = {
    Http().newServerAt("localhost", port).bind(route)
      .onComplete {
        case Success(binding) =>
          println(s" http://localhost:$port")

          scala.sys.addShutdownHook {
            binding.unbind()
              .onComplete(_ => system.terminate())
          }

        case Failure(ex) =>
          if (port < 8090) {
            bindServer(port + 1)
          } else {
            println(s"Ошибка: ${ex.getMessage}")
            system.terminate()
          }
      }
  }

  bindServer(8080)
}