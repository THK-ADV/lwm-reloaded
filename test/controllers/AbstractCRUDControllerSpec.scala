package controllers

import java.util.UUID

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Failure
import scala.util.Success

import base.DatabaseSpec
import dao.helper.NoEntityFound
import dao.AuthorityDao
import org.scalatestplus.mockito.MockitoSugar
import play.api.inject.guice.GuiceableModule
import play.api.libs.json._
import play.api.mvc._
import play.api.test._
import play.api.test.Helpers._
import security.SecurityActionChain
import slick.jdbc.JdbcProfile

class AbstractCRUDControllerSpec extends DatabaseSpec with MockitoSugar with Results {

  implicit override val profile: JdbcProfile = _root_.slick.jdbc.PostgresProfile

  protected override def bindings: Seq[GuiceableModule] = Seq.empty

  val dao = new FakeAbstractDao(
    db,
    app.injector.instanceOf(classOf[ExecutionContext])
  )

  val controller = new FakeAbstractCRUDController(
    app.injector.instanceOf(classOf[ControllerComponents]),
    dao,
    app.injector.instanceOf(classOf[AuthorityDao]),
    app.injector.instanceOf(classOf[SecurityActionChain]),
  )

  val items = (0 until 10).map(i => FakeDb(i.toString, i)).toList

  private def contentAsJsonMessage(result: Future[Result]) = {
    contentAsJson(result).\("message").get
  }

  implicit val writesP: OWrites[FakeProtocol] = Json.writes[FakeProtocol]

  implicit val writesM: OWrites[FakeModel] = Json.writes[FakeModel]

  protected override def beforeAll(): Unit = {
    super.beforeAll()

    async(dao.createSchema)(_ => ())
    async(dao.createMany(items))(_ => ())
  }

  protected override def afterAll(): Unit = {
    super.afterAll()

    async(dao.dropSchema)(_ => ())
  }

  "A AbstractCRUDControllerSpec" should {

    "return all values" in {
      val request = FakeRequest()
      val result  = controller.all().apply(request)

      status(result) shouldBe OK
      contentAsJson(result) shouldBe a[JsArray]
    }

    "fail a get request if filter are bad" in {
      val request = FakeRequest("GET", "?foo=bar")

      controller.all().apply(request).value.get match {
        case Failure(exception) =>
          exception.getMessage shouldBe "no filter for foo and bar"
        case Success(value) =>
          fail(s"request should throw an error, but was $value")
      }
    }

    "return get a single value" in {
      val request = FakeRequest()
      val result  = controller.get(items.head.id.toString).apply(request)

      status(result) shouldBe OK
      contentAsJson(result) shouldBe a[JsObject]
    }

    "return no value if not found" in {
      val request = FakeRequest()
      val id      = UUID.randomUUID.toString
      val result  = controller.get(id).apply(request)

      status(result) shouldBe NOT_FOUND
      contentAsJsonMessage(result) shouldBe JsString(s"No such element for $id")
    }

    "fail to get a single value if id is broken" in {
      val request = FakeRequest()
      val result  = controller.get("broken").apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result) shouldBe JsString("Invalid UUID string: broken")
    }

    "create a new value" in {
      val request = FakeRequest().withJsonBody(Json.toJson(FakeProtocol("fake", 0)))
      val result  = controller.create().apply(request)

      status(result) shouldBe CREATED

      val createdJson = contentAsJson(result)
      createdJson.\("string").get shouldBe JsString("fake")
      createdJson.\("int").get shouldBe JsNumber(0)
      createdJson.\("id").get shouldBe a[JsString]
    }

    "fail creation if body is bad json" in {
      val request = FakeRequest().withJsonBody(JsString(""))
      val result  = controller.create().apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result).toString() should include("error.expected")
    }

    "fail creation if there is no body " in {
      val request = FakeRequest()
      val result  = controller.create().apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result) shouldBe JsString("json body is required")
    }

    "update a value" in {
      val first   = items.head
      val body    = FakeProtocol(first.string, 3201)
      val request = FakeRequest().withJsonBody(Json.toJson(body))
      val result  = controller.update(first.id.toString).apply(request)

      status(result) shouldBe OK
      contentAsJson(result) shouldBe Json.toJson(FakeModel(body.string, body.int, first.id))
    }

    "fail update if model already exists" in {
      val first   = items.head
      val body    = FakeProtocol("can't update that", -1)
      val request = FakeRequest().withJsonBody(Json.toJson(body))
      val result  = controller.update(first.id.toString).apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result).toString should include("already exists")
    }

    "fail update if json is bad" in {
      val first   = items.head
      val request = FakeRequest().withJsonBody(JsString(""))
      val result  = controller.update(first.id.toString).apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result).toString should include("error.expected")
    }

    "fail update if there is no body" in {
      val first   = items.head
      val request = FakeRequest()
      val result  = controller.update(first.id.toString).apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result).toString should include("json body is required")
    }

    "fail update if value can't be found" in {
      val first   = items.head
      val body    = FakeProtocol(first.string, 3201)
      val request = FakeRequest().withJsonBody(Json.toJson(body))
      val result  = controller.update(UUID.randomUUID.toString).apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result) shouldBe JsString(NoEntityFound.getMessage)
    }

    "fail update if id is broken" in {
      val first   = items.head
      val body    = FakeProtocol(first.string, 3201)
      val request = FakeRequest().withJsonBody(Json.toJson(body))
      val result  = controller.update("broken").apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result) shouldBe JsString("Invalid UUID string: broken")
    }

    "delete a value" in {
      val request = FakeRequest()
      val item    = items(1)
      val result  = controller.invalidate(item.id.toString).apply(request)

      status(result) shouldBe OK
      contentAsJson(result) shouldBe Json.toJson(item.toUniqueEntity)
    }

    "fail delete if value is not found" in {
      val request = FakeRequest()
      val result  = controller.invalidate(UUID.randomUUID.toString).apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result) shouldBe JsString(NoEntityFound.getMessage)
    }

    "fail delete if id is bad" in {
      val request = FakeRequest()
      val result  = controller.invalidate("broken").apply(request)

      status(result) shouldBe BAD_REQUEST
      contentAsJsonMessage(result) shouldBe JsString("Invalid UUID string: broken")
    }
  }
}
