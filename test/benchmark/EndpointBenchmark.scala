package benchmark

import java.lang.management.ManagementFactory
import java.lang.reflect.InvocationHandler
import java.lang.reflect.InvocationTargetException
import java.lang.reflect.Proxy
import java.nio.file.Files
import java.nio.file.Path
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.util.concurrent.atomic.AtomicLong
import java.util.UUID
import javax.sql.DataSource

import scala.concurrent.duration._
import scala.concurrent.Await
import scala.concurrent.Future
import scala.jdk.CollectionConverters._

import auth.OAuthAuthorization
import auth.UserToken
import base.ApplicationConfig
import com.typesafe.config.ConfigFactory
import com.zaxxer.hikari.HikariConfig
import com.zaxxer.hikari.HikariDataSource
import org.apache.pekko.stream.Materializer
import org.postgresql.ds.PGSimpleDataSource
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.JsObject
import play.api.libs.json.JsString
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.mvc.Request
import play.api.test.FakeRequest
import play.api.test.Helpers
import play.api.test.Helpers._
import play.api.Application
import slick.jdbc.PostgresProfile.api._

/**
 * Measures the requests `lwm-ui` sends, through routing, authorization, SQL and JSON. Point it at a disposable copy of
 * representative data, see README. Only aggregated numbers are printed or written.
 */
object EndpointBenchmark {

  private type Call = (String, String, Option[JsValue])

  /** `renewed` replaces `requests` for writes that need new ids on every call. */
  private case class Scenario(
      name: String,
      user: String,
      requests: Seq[Call],
      renewed: Option[() => Seq[Call]] = None
  ) {
    def readsOnly: Boolean = requests.forall(_._1 == GET)
  }

  private case class Sample(
      name: String,
      median: Double,
      p95: Double,
      samples: Int,
      allocatedKb: Long,
      responseKb: Double,
      statements: Long,
      rows: Long
  )

  private[benchmark] val statements = new AtomicLong
  private val rows                  = new AtomicLong

  def main(args: Array[String]): Unit = {
    val url = sys.env.getOrElse("BENCH_DB_URL", sys.error("set BENCH_DB_URL to a disposable database"))
    require(url.takeWhile(_ != '?').endsWith("_bench"), "the database name must end with _bench")
    val only = args.headOption.map(_.r.unanchored)

    val plain     = dataSource(url)
    val all       = Await.result(selectScenarios(Database.forDataSource(plain, Some(10))), 1.minute)
    val scenarios = all.filter(s => only.forall(_.matches(s.name)))

    val counting = dataSource(url)
    val counted  = run(application(url, countingProxy(counting)))(app =>
      scenarios.map { s =>
        call(app, s) // initialises lazy state
        statements.set(0)
        rows.set(0)
        val bytes = call(app, s)
        val count = (bytes, statements.get, rows.get)
        sys.env.get("BENCH_CAPTURE").foreach(capture(app, s, _))
        count
      }
    )

    val results =
      if (sys.env.contains("BENCH_CAPTURE")) Nil
      else
        run(application(url, plain)) { app =>
          def time(selected: Seq[(Scenario, (Long, Long, Long))]) =
            selected.map {
              case (s, (bytes, sql, read)) =>
                val sample = measure(app, s, bytes, sql, read)
                println(format(sample))
                sample
            }

          val (reads, writes) = scenarios.zip(counted).partition(_._1.readsOnly)
          val timedReads      = time(reads)
          // The writes leave other data behind, e.g. ungraded report cards.
          if (only.forall(_.matches("mixed load")))
            println(f"mixed load, 16 clients: ${throughput(app, all)}%.1f requests/s")
          timedReads ++ time(writes)
        }
    plain.close()
    counting.close()

    sys.env.get("BENCH_OUT").foreach { out =>
      val json = Json.toJson(results.map(r => Json.toJson(r)(using Json.writes[Sample])))
      Files.writeString(Path.of(out), Json.prettyPrint(json))
    }
    sys.exit(0)
  }

  private[benchmark] def run[A](app: Application)(f: Application => A): A =
    try f(app)
    finally Await.ready(app.stop(), 1.minute): Unit

  /** Saves the bodies of a read for comparison with another revision. They contain the data as is, so keep them local. */
  private def capture(app: Application, s: Scenario, directory: String): Unit =
    s.requests.zipWithIndex.foreach {
      case ((method, uri, None), i) if method == GET =>
        val fake = FakeRequest(method, uri).withHeaders("X-Bench-User" -> s.user)
        val body = contentAsBytes(Helpers.route(app, fake).get)(using 2.minutes, app.materializer)
        Files.write(Path.of(directory, s"${s.name.replaceAll("\\W+", "-")}-$i.json"), body.toArray)
      case _ =>
    }

  private def measure(app: Application, s: Scenario, bytes: Long, sql: Long, read: Long): Sample = {
    val warmUp = 4.seconds.fromNow
    while (warmUp.hasTimeLeft()) call(app, s)

    val threads = ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean]
    val times   = Vector.newBuilder[Double]
    val limit   = 6.seconds.fromNow
    var n       = 0
    val before  = threads.getTotalThreadAllocatedBytes
    while (n < 3 || (n < 300 && limit.hasTimeLeft())) {
      val start = System.nanoTime
      call(app, s)
      times += (System.nanoTime - start) / 1e6
      n += 1
    }
    val allocated = (threads.getTotalThreadAllocatedBytes - before) / n
    val sorted    = times.result().sorted
    Sample(
      s.name,
      sorted(n / 2),
      sorted((n * 0.95).toInt.min(n - 1)),
      n,
      allocated / 1024,
      bytes / 1024.0,
      sql,
      read
    )
  }

  private def throughput(app: Application, scenarios: Seq[Scenario]): Double = {
    import scala.concurrent.ExecutionContext.Implicits.global
    val reads                        = scenarios.filter(_.readsOnly).toVector
    val deadline                     = 20.seconds.fromNow
    val done                         = new AtomicLong
    def client(i: Int): Future[Unit] =
      if (deadline.isOverdue()) Future.unit
      else
        Future.traverse(reads(i % reads.size).requests)(request(app, reads(i % reads.size).user, _)).flatMap { rs =>
          done.addAndGet(rs.size.toLong)
          client(i + 1)
        }
    Await.result(Future.traverse((0 until 16).toList)(i => client(i * 3)), 2.minutes)
    done.get / 20.0
  }

  private def format(s: Sample) =
    f"${s.name}%-34s median ${s.median}%8.1f ms  p95 ${s.p95}%8.1f ms  n ${s.samples}%3d  alloc ${s.allocatedKb}%8d KB  " +
      f"response ${s.responseKb}%8.1f KB  sql ${s.statements}%4d  rows ${s.rows}%6d"

  /** Reads of one scenario run in parallel, as the browser sends them. Returns the size of all response bodies. */
  private def call(app: Application, s: Scenario): Long = {
    import scala.concurrent.ExecutionContext.Implicits.global
    if (s.readsOnly)
      Await.result(Future.traverse(s.requests)(request(app, s.user, _)), 2.minutes).sum
    else s.renewed.fold(s.requests)(_()).map(r => Await.result(request(app, s.user, r), 2.minutes)).sum
  }

  private def request(app: Application, user: String, r: Call): Future[Long] = {
    import scala.concurrent.ExecutionContext.Implicits.global
    implicit val mat: Materializer = app.materializer
    val (method, uri, body)        = r
    val fake                       = FakeRequest(method, uri).withHeaders("X-Bench-User" -> user)
    val result                     = body match {
      case None                 => Helpers.route(app, fake).get
      case Some(JsString(text)) => Helpers.route(app, fake.withTextBody(text)).get
      case Some(json)           => Helpers.route(app, fake.withJsonBody(json)).get
    }
    result.flatMap { res =>
      res.body.consumeData.map { data =>
        if (res.header.status >= 300) sys.error(s"$method ${uri.take(60)} answered ${res.header.status}")
        data.size.toLong
      }
    }
  }

  private[benchmark] def dataSource(url: String) = {
    val pg = new PGSimpleDataSource
    pg.setUrl(url)
    sys.env.get("BENCH_DB_USER").foreach(pg.setUser)
    sys.env.get("BENCH_DB_PASSWORD").foreach(pg.setPassword)
    val config = new HikariConfig
    config.setDataSource(pg)
    config.setMaximumPoolSize(10)
    new HikariDataSource(config)
  }

  private[benchmark] def application(url: String, source: DataSource): Application =
    new GuiceApplicationBuilder()
      .loadConfig(ApplicationConfig.withDatabase(evolutionsConfig(url)))
      .configure(
        "lwm.backup.localTime"    -> "",
        "lwm.blacklist.localTime" -> "",
        "lwm.semester.localTime"  -> "",
        "keycloak.authUrl"        -> "https://auth.example.invalid",
        "keycloak.realm"          -> "bench",
        "keycloak.clientId"       -> "lwm-backend",
        "keycloak.clientSecret"   -> ""
      )
      .overrides(
        bind(classOf[Database]).toInstance(
          Database.forDataSource(source, Some(10), AsyncExecutor("bench", 10, 10, 1000, 10))
        ),
        bind(classOf[OAuthAuthorization]).to(classOf[BenchmarkAuthorization])
      )
      .build()

  private def evolutionsConfig(url: String) = {
    val credentials = Seq("user" -> "BENCH_DB_USER", "password" -> "BENCH_DB_PASSWORD")
    val settings    = credentials.flatMap { case (key, env) => sys.env.get(env).map(key -> _) } :+ ("url" -> url)
    ConfigFactory.parseMap(settings.toMap.asJava)
  }

  private[benchmark] def countingProxy(source: DataSource): DataSource = {
    def wrap[A](target: A, api: Class[A])(after: (String, Any) => Any): A = {
      val handler: InvocationHandler = (_, method, args) =>
        try after(method.getName, method.invoke(target, args*)).asInstanceOf[AnyRef]
        catch { case e: InvocationTargetException => throw e.getCause }
      api.cast(Proxy.newProxyInstance(api.getClassLoader, Array[Class[?]](api), handler))
    }

    def countRows(value: Any) =
      value match {
        case r: ResultSet =>
          wrap(r, classOf[ResultSet]) { (name, v) =>
            if (name == "next" && v == true) rows.incrementAndGet()
            v
          }
        case other => other
      }

    wrap(source, classOf[DataSource]) {
      case ("getConnection", c: Connection) =>
        wrap(c, classOf[Connection]) {
          case (_, p: PreparedStatement) =>
            wrap(p, classOf[PreparedStatement]) { (name, v) =>
              if (name.startsWith("execute")) statements.incrementAndGet()
              countRows(v)
            }
          case (_, v) => v
        }
      case (_, v) => v
    }
  }

  /** Picks the largest realistic inputs by volume, so the same data always yields the same requests. */
  private def selectScenarios(db: Database): Future[Seq[Scenario]] = {
    import scala.concurrent.ExecutionContext.Implicits.global
    import slick.jdbc.GetResult
    import slick.jdbc.SetParameter
    implicit val uuid: GetResult[UUID]       = GetResult(using r => r.nextObject().asInstanceOf[UUID])
    implicit val setUuid: SetParameter[UUID] = SetParameter(using (id, p) => p.setObject(id, java.sql.Types.OTHER))

    val valid =
      sql"""select s."ID" from "SEMESTERS" s where current_date between s."START" and s."END""""
    val query = for {
      semester <- valid.as[UUID].head
      admin    <- sql"""select u."STATUS" || ':' || u."CAMPUS_ID" from "AUTHORITIES" a join "USERS" u on u."ID" = a."USER"
                        join "ROLES" r on r."ID" = a."ROLE" where r."LABEL" = 'Administrator'
                        and u."CAMPUS_ID" not in ('', '???') and u."DISABLED_AT" is null
                        order by 1 limit 1""".as[String].head
      (labwork, course, labSemester, degree) <-
        sql"""select l."ID", l."COURSE", l."SEMESTER", l."DEGREE" from "LABWORK" l
              join "REPORT_CARD_ENTRY" r on r."LABWORK" = l."ID"
              where exists (select from "SCHEDULE_ENTRY" s where s."LABWORK" = l."ID")
              and exists (select from "REPORT_CARD_EVALUATION" e where e."LABWORK" = l."ID")
              and l."EVALUATION_RULES" <> '[]'
              group by l."ID" order by (l."SEMESTER" = $semester) desc, count(*) desc, 1 limit 1"""
          .as[(UUID, UUID, UUID, UUID)](using GetResult(using r => (uuid(r), uuid(r), uuid(r), uuid(r))))
          .head
      rules <- sql"""select "EVALUATION_RULES" from "LABWORK" where "ID" = $labwork""".as[String].head
      alike <- sql"""select "ID" from "LABWORK" where "COURSE" = $course and "SEMESTER" = $labSemester
                     and "EVALUATION_RULES" = $rules::jsonb order by 1""".as[UUID]
      (bigLabwork, bigCourse) <-
        sql"""select l."ID", l."COURSE" from "LABWORK" l
              join "REPORT_CARD_ENTRY" r on r."LABWORK" = l."ID"
              where exists (select from "SCHEDULE_ENTRY" s where s."LABWORK" = l."ID")
              group by l."ID" order by count(*) desc, 1 limit 1"""
          .as[(UUID, UUID)](using GetResult(using r => (uuid(r), uuid(r))))
          .head
      bigSemester <- sql"""select "SEMESTER" from "LABWORK" where "ID" = $bigLabwork""".as[UUID].head
      together    <- sql"""select "ID" from "LABWORK" where "COURSE" = $bigCourse and "SEMESTER" = $bigSemester
                           order by 1""".as[UUID]
      (scheduleEntry, entryCourse) <-
        sql"""select s."ID", l."COURSE" from "SCHEDULE_ENTRY" s join "LABWORK" l on l."ID" = s."LABWORK"
              join "GROUP_MEMBERSHIP" m on m."GROUP" = s."GROUP"
              join "REPORT_CARD_ENTRY" r on r."STUDENT" = m."STUDENT" and r."LABWORK" = s."LABWORK"
              and (r."DATE", r."START", r."END", r."ROOM") = (s."DATE", s."START", s."END", s."ROOM")
              group by 1, 2 order by count(*) desc, 1 limit 1"""
          .as[(UUID, UUID)](using GetResult(using r => (uuid(r), uuid(r))))
          .head
      student <- sql"""select u."ID"::text, u."STATUS" || ':' || u."CAMPUS_ID" from "USERS" u
                       join "REPORT_CARD_ENTRY" r on r."STUDENT" = u."ID"
                       join "LABWORK" l on l."ID" = r."LABWORK" and l."SEMESTER" = $semester
                       where u."STATUS" = 'student' and u."CAMPUS_ID" not in ('', '???') and u."DISABLED_AT" is null
                       group by u."ID" order by count(*) desc, 1 limit 1"""
        .as[(String, String)]
        .head
      studentLabwork <- sql"""select "LABWORK" from "REPORT_CARD_ENTRY" r join "LABWORK" l on l."ID" = r."LABWORK"
                              where "STUDENT" = ${student._1}::text::uuid and l."SEMESTER" = $semester
                              group by 1 order by count(*) desc, 1 limit 1""".as[UUID].head
      veteran <- sql"""select "STUDENT" from "REPORT_CARD_ENTRY"
                       group by 1 order by count(*) desc, 1 limit 1""".as[UUID].head
      employee <-
        sql"""select u."STATUS" || ':' || u."CAMPUS_ID" from "USERS" u join "AUTHORITIES" a on a."USER" = u."ID"
                        cross join "SCHEDULE_ENTRY" s
                        join "LABWORK" l on l."ID" = s."LABWORK" and l."COURSE" = a."COURSE"
                        and l."SEMESTER" = $semester
                        where u."STATUS" <> 'student' and u."CAMPUS_ID" not in ('', '???') and u."DISABLED_AT" is null
                        group by 1 order by count(*) desc, 1 limit 1""".as[String].head
      entryType <- sql"""select t."ID", t."ENTRY_TYPE", l."COURSE", r."ASSIGNMENT_INDEX" from "REPORT_CARD_ENTRY_TYPE" t
                         join "REPORT_CARD_ENTRY" r on r."ID" = t."REPORT_CARD_ENTRY"
                         join "LABWORK" l on l."ID" = r."LABWORK"
                         where r."LABWORK" = $bigLabwork order by 1 limit 1"""
        .as[(UUID, String, UUID, Int)](using GetResult(using r => (uuid(r), r.nextString(), uuid(r), r.nextInt())))
        .head
      people <- sql"""select "LASTNAME" || ',' || "FIRSTNAME", "CAMPUS_ID" from "USERS" where "STATUS" = 'student'
                      and "CAMPUS_ID" not in ('', '???') and "DISABLED_AT" is null
                      order by "ID" limit 500""".as[(String, String)]
      (plannedLabwork, plannedCourse) <-
        sql"""select l."ID", l."COURSE" from "LABWORK" l join "SCHEDULE_ENTRY" s on s."LABWORK" = l."ID"
              where l."ID" <> $labwork and l."ID" <> $bigLabwork
              and not exists (select from "REPORT_CARD_EVALUATION" e where e."LABWORK" = l."ID")
              and exists (select from "ASSIGNMENT_ENTRY" a where a."LABWORK" = l."ID")
              and l."ID" <> (select "LABWORK" from "SCHEDULE_ENTRY" where "ID" = $scheduleEntry)
              group by l."ID" order by count(*) desc, 1 limit 1"""
          .as[(UUID, UUID)](using GetResult(using r => (uuid(r), uuid(r))))
          .head
      plannedGroups <-
        sql"""select g."ID", g."LABEL", (select string_agg("STUDENT"::text, ',') from "GROUP_MEMBERSHIP" m
                             where m."GROUP" = g."ID") from "GROUP" g
                             where g."LABWORK" = $plannedLabwork"""
          .as[(UUID, String, String)](using GetResult(using r => (uuid(r), r.nextString(), r.nextString())))
      plannedEntries <-
        sql"""select s."DATE"::text, s."START"::text, s."END"::text, s."ROOM", s."GROUP",
              (select string_agg("SUPERVISOR"::text, ',') from "SCHEDULE_ENTRY_SUPERVISOR" v
              where v."SCHEDULE_ENTRY" = s."ID") from "SCHEDULE_ENTRY" s
              where s."LABWORK" = $plannedLabwork"""
          .as[(String, String, String, UUID, UUID, Option[String])](
            using GetResult(
              using r => (r.nextString(), r.nextString(), r.nextString(), uuid(r), uuid(r), r.nextStringOption())
            )
          )
      (moved, srcGroup, destGroup) <-
        sql"""with cards as (
                select m."GROUP", m."STUDENT", count(r."ID") n from "GROUP_MEMBERSHIP" m
                join "GROUP" g on g."ID" = m."GROUP" and g."LABWORK" = $labwork
                left join "REPORT_CARD_ENTRY" r on r."STUDENT" = m."STUDENT" and r."LABWORK" = g."LABWORK"
                and r."ASSIGNMENT_INDEX" >= 0 group by 1, 2
              ), even as (
                select "GROUP", min(n) n, min("STUDENT"::text) student from cards
                group by 1 having min(n) = max(n) and count(*) > 2
              )
              select a.student, a."GROUP", b."GROUP" from even a join even b on a.n = b.n and a."GROUP" <> b."GROUP"
              order by a.n desc, 2, 3 limit 1"""
          .as[(String, UUID, UUID)](using GetResult(using r => (r.nextString(), uuid(r), uuid(r))))
          .head
      newcomer <- sql"""select u."ID"::text from "USERS" u where u."STATUS" = 'student'
                        and not exists (select from "LABWORKAPPLICATIONS" a where a."APPLICANT" = u."ID")
                        and not exists (select from "REPORT_CARD_ENTRY" r where r."STUDENT" = u."ID")
                        and not exists (select from "GROUP_MEMBERSHIP" m where m."STUDENT" = u."ID")
                        order by 1 limit 1""".as[String].head
      (application, applicant, friends) <-
        sql"""select a."ID", a."APPLICANT", string_agg(f."FRIEND"::text, ',') from "LABWORKAPPLICATIONS" a
              join "LABWORKAPPLICATION_FRIEND" f on f."LABWORKAPPLICATION" = a."ID"
              where a."LABWORK" = $bigLabwork
              group by 1 order by count(*) desc, 1 limit 1"""
          .as[(UUID, UUID, String)](using GetResult(using r => (uuid(r), uuid(r), r.nextString())))
          .head
      (upcomingCourse, upcomingSemester) <-
        sql"""select l."COURSE", l."SEMESTER" from "REPORT_CARD_ENTRY" r join "LABWORK" l on l."ID" = r."LABWORK"
               group by 1, 2
              order by count(*) filter (where r."DATE" >= current_date) desc, count(*) desc, 1 limit 1"""
          .as[(UUID, UUID)](using GetResult(using r => (uuid(r), uuid(r))))
          .head
      (annotated, annotatedCourse) <-
        sql"""select r."ID", l."COURSE" from "ANNOTATIONS" a join "REPORT_CARD_ENTRY" r on r."ID" = a."REPORT_CARD_ENTRY"
              join "LABWORK" l on l."ID" = r."LABWORK"
              group by 1, 2 order by count(*) desc, 1 limit 1"""
          .as[(UUID, UUID)](using GetResult(using r => (uuid(r), uuid(r))))
          .head
      bigStudents <- sql"""select distinct "STUDENT" from "REPORT_CARD_ENTRY"
                           where "LABWORK" = $bigLabwork""".as[UUID]
      assignment <- sql"""select "ID" from "ASSIGNMENT_ENTRY" where "LABWORK" = $bigLabwork
                          order by "INDEX" limit 1""".as[UUID].head
      (table, tableCourse, tableBody) <-
        sql"""select t."ID", l."COURSE", json_build_object('labwork', l."ID", 'start', t."START",
                'localBlacklist', array(select "BLACKLIST" from "TIMETABLE_BLACKLIST" where "TIMETABLE" = t."ID"),
                'entries', (select json_agg(json_build_object('room', e."ROOM", 'dayIndex', e."DAY_INDEX",
                  'start', e."START", 'end', e."END", 'supervisor', array(
                    select "SUPERVISOR" from "TIMETABLE_ENTRY_SUPERVISOR" where "TIMETABLE_ENTRY" = e."ID"
                  ))) from "TIMETABLE_ENTRY" e where e."TIMETABLE" = t."ID"))::text
              from "TIMETABLE" t join "LABWORK" l on l."ID" = t."LABWORK"
              where exists (select from "TIMETABLE_ENTRY" e where e."TIMETABLE" = t."ID")
              order by (select count(*) from "TIMETABLE_BLACKLIST" b where b."TIMETABLE" = t."ID") desc, 1 limit 1"""
          .as[(UUID, UUID, JsValue)](using GetResult(using r => (uuid(r), uuid(r), Json.parse(r.nextString()))))
          .head
    } yield {
      def get(uris: String*)    = uris.map((GET, _, None))
      def lab(c: UUID, l: UUID) = s"/courses/$c/labworks/$l"

      def put(uri: String, fields: (String, Json.JsValueWrapper)*): Call = (PUT, uri, Some(Json.obj(fields*)))

      def rulesFor(method: String, path: String, labworks: Seq[UUID]): Call = {
        val rules = Json.arr(
          Json.obj("entryType" -> entryType._2, "min" -> 5),
          Json.obj("entryType" -> entryType._2, "min" -> 1, "entries" -> List(entryType._4))
        )
        (method, s"/courses/$bigCourse/evaluationRules$path", Some(Json.obj("labworks" -> labworks, "rules" -> rules)))
      }

      def evaluation(labworks: Seq[UUID], overwrite: Boolean = false): Call = (
        POST,
        s"/courses/$course/reportCardEvaluations?overwrite=$overwrite",
        Some(Json.obj("labworks" -> labworks, "rules" -> Json.parse(rules)))
      )

      def recreateSchedule(): Seq[Call] = {
        val ids    = plannedGroups.map(_._1 -> UUID.randomUUID).toMap
        val groups = plannedGroups.map {
          case (id, label, members) => Json.obj("id" -> ids(id), "label" -> label, "members" -> members.split(','))
        }
        val entries = plannedEntries.map {
          case (date, start, end, room, group, supervisor) =>
            Json.obj(
              "date"       -> date,
              "start"      -> start,
              "end"        -> end,
              "room"       -> room,
              "supervisor" -> supervisor.fold(Array.empty[String])(_.split(',')),
              "group"      -> ids(group)
            )
        }
        Seq(
          (DELETE, s"${lab(plannedCourse, plannedLabwork)}/scheduleEntries?includeReportCards=true", None),
          (
            POST,
            s"/courses/$plannedCourse/scheduleEntries",
            Some(Json.obj("labwork" -> plannedLabwork, "groups" -> groups, "entries" -> entries))
          )
        )
      }

      def recreateCards(): Seq[Call] =
        recreateSchedule() :+ (POST, s"${lab(plannedCourse, plannedLabwork)}/reportCardEntries", Some(Json.obj()))

      Seq(
        Scenario("student dashboard", student._2, get("/dashboard")),
        Scenario("employee dashboard, own", employee, get("/dashboard?ownEntriesOnly=true")),
        Scenario("employee dashboard, all", employee, get("/dashboard?ownEntriesOnly=false")),
        Scenario("login with authorities", employee, Seq((POST, "/users", Some(Json.obj())))),
        Scenario("refresh authorities", employee, get("/authorities")),
        Scenario("student report card", student._2, get(s"/labworks/$studentLabwork/reportCard")),
        Scenario("student search", admin, get(s"/studentSearch/$veteran")),
        Scenario(
          "schedule entry page",
          admin,
          get(
            s"/courses/$entryCourse/scheduleEntries/$scheduleEntry",
            s"/courses/$entryCourse/reportCardEntries/scheduleEntry/$scheduleEntry"
          )
        ),
        Scenario("courses", admin, get("/courses")),
        Scenario("labworks of course", admin, get(s"/courses/$bigCourse/labworks")),
        Scenario(
          "labwork chain",
          admin,
          get(
            lab(course, labwork),
            s"${lab(course, labwork)}/timetable",
            s"${lab(course, labwork)}/assignmentEntries",
            s"${lab(course, labwork)}/labworkApplications/count",
            s"${lab(course, labwork)}/scheduleEntries",
            s"${lab(course, labwork)}/reportCardEntries/count",
            "/blacklists?global=true"
          )
        ),
        Scenario("labwork applications", admin, get(s"${lab(bigCourse, bigLabwork)}/labworkApplications")),
        Scenario("groups", admin, get(s"${lab(bigCourse, bigLabwork)}/groups")),
        Scenario("evaluations", admin, get(s"${lab(course, labwork)}/reportCardEvaluations")),
        Scenario("evaluation rules", admin, get(s"/courses/$bigCourse/evaluationRules?semester=$bigSemester")),
        Scenario("evaluation preview", admin, Seq(rulesFor(POST, "/preview", Seq(bigLabwork)))),
        Scenario("evaluation preview, semester", admin, Seq(rulesFor(POST, "/preview", together))),
        Scenario("batch update page", admin, get(s"${lab(bigCourse, bigLabwork)}/reportCardEntries/students")),
        Scenario(
          "reschedule candidates",
          admin,
          get(s"/courses/$upcomingCourse/rescheduleCandidates/semesters/$upcomingSemester")
        ),
        Scenario("users", admin, get("/users")),
        Scenario("students", admin, get(s"/courses/$bigCourse/users?status=student")),
        Scenario("students of course", employee, get(s"/courses/$course/users/students")),
        Scenario("buddies", student._2, get(s"/users/buddies/$degree")),
        Scenario(
          "labworks page",
          admin,
          get(s"/courses/$bigCourse", s"/courses/$bigCourse/labworks")
        ),
        Scenario(
          "course authority dialog",
          admin,
          get(
            s"/courses/$bigCourse/authorities",
            s"/courses/$bigCourse/users",
            s"/courses/$bigCourse/roles?atomic=false&select=courseRelated"
          )
        ),
        Scenario(
          "lecturers of course form",
          admin,
          get(s"/courses/$bigCourse/users?status=employee&status=lecturer")
        ),
        Scenario(
          "duplicate students",
          admin,
          get("/service/duplicateUsers", "/service/usersWithoutRegistrationId")
        ),
        Scenario(
          "resolve 500 students by name",
          admin,
          Seq((POST, "/users/resolveByName", Some(JsString(people.map(_._1).mkString("\n")))))
        ),
        Scenario(
          "find 500 users by campus id",
          admin,
          Seq((POST, "/users/byCampusIds", Some(JsString(people.map(_._2).mkString("\n")))))
        ),
        Scenario(
          "annotations of a card",
          admin,
          get(s"/courses/$annotatedCourse/reportCardEntries/$annotated/annotations")
        ),
        Scenario("evaluation sheet", admin, get(s"${lab(course, labwork)}/reportCardEvaluations/sheet")),
        Scenario("report card sheet", admin, get(s"${lab(bigCourse, bigLabwork)}/reportCardEntries/sheet")),
        Scenario("report card csv", admin, get(s"${lab(bigCourse, bigLabwork)}/reportCardEntries/csv")),
        Scenario(
          "schedule preview",
          admin,
          get(
            s"${lab(course, labwork)}/scheduleEntries/preview?count=8&considerSemesterIndex=true&pops=2&gens=1&elites=1"
          )
        ),
        Scenario(
          "schedule preview, defaults",
          admin,
          get(s"${lab(course, labwork)}/scheduleEntries/preview?count=8&considerSemesterIndex=true")
        ),
        Scenario(
          "schedule preview, all semesters",
          admin,
          get(s"${lab(course, labwork)}/scheduleEntries/preview?count=8&considerSemesterIndex=false")
        ),
        Scenario("recreate schedule", admin, recreateSchedule(), Some(() => recreateSchedule())),
        Scenario(
          "move student and back",
          admin,
          Seq((srcGroup, destGroup), (destGroup, srcGroup)).map {
            case (src, dest) =>
              put(
                s"/courses/$course/moveToGroup",
                "labwork"   -> labwork,
                "student"   -> moved,
                "srcGroup"  -> src,
                "destGroup" -> dest
              )
          }
        ),
        Scenario(
          "add and remove student",
          admin,
          Seq("insertIntoGroup", "removeFromGroup").map(action =>
            put(s"/courses/$course/$action", "labwork" -> labwork, "student" -> newcomer, "group" -> srcGroup)
          )
        ),
        Scenario(
          "edit application",
          admin,
          Seq(
            put(
              s"/courses/$bigCourse/labworkApplications/$application",
              "labwork"   -> bigLabwork,
              "applicant" -> applicant,
              "friends"   -> friends.split(',')
            )
          )
        ),
        Scenario("applicant sheet", admin, get(s"${lab(bigCourse, bigLabwork)}/labworkApplications/sheet")),
        Scenario("group sheet", admin, get(s"${lab(bigCourse, bigLabwork)}/groups/sheet")),
        Scenario(
          "grade one entry",
          admin,
          Seq(
            (
              PUT,
              s"/courses/${entryType._3}/reportCardEntryTypes/${entryType._1}",
              Some(Json.obj("entryType" -> entryType._2, "bool" -> true, "int" -> 0): JsObject)
            )
          )
        ),
        Scenario(
          "batch grading",
          admin,
          Seq(
            (
              PUT,
              s"${lab(bigCourse, bigLabwork)}/reportCardEntryTypes",
              Some(
                Json.obj(
                  "users"           -> bigStudents,
                  "assignmentEntry" -> assignment,
                  "entryType"       -> entryType._2,
                  "bool"            -> true
                ): JsObject
              )
            )
          )
        ),
        Scenario("save evaluation rules", admin, Seq(rulesFor(PUT, "", Seq(bigLabwork)))),
        Scenario("save evaluation rules, semester", admin, Seq(rulesFor(PUT, "", together))),
        Scenario("evaluate labwork", admin, Seq(evaluation(Seq(labwork)))),
        Scenario("evaluate labwork, overwrite", admin, Seq(evaluation(Seq(labwork), overwrite = true))),
        Scenario("evaluate labwork, semester", admin, Seq(evaluation(alike))),
        Scenario(
          "decide on a student and withdraw",
          admin,
          Seq(
            put(s"${lab(course, labwork)}/reportCardEvaluations/$moved", "passed" -> true),
            (DELETE, s"${lab(course, labwork)}/reportCardEvaluations/$moved", None)
          )
        ),
        Scenario("recreate schedule and cards", admin, recreateCards(), Some(() => recreateCards())),
        Scenario("save timetable", admin, Seq((PUT, s"/courses/$tableCourse/timetables/$table", Some(tableBody))))
      )
    }
    db.run(query)
  }
}

private class BenchmarkAuthorization extends OAuthAuthorization {
  def authorized[R](request: Request[R]): Future[UserToken] = {
    val identity = request.headers("X-Bench-User").split(":", 2)
    val status   = database.helper.UserStatus(identity.head).get
    val id       = identity.last
    Future.successful(UserToken("", keycloakapi.KeycloakUser("Max", "Muster", "mail", id, status, Nil, None)))
  }
}
