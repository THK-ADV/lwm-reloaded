package di

import javax.inject.Inject
import javax.inject.Provider
import javax.inject.Singleton

import org.apache.pekko.actor.ActorRef
import org.apache.pekko.actor.ActorSystem
import play.api.Configuration
import service.actor.NaturalDescribableYear
import service.actor.SemesterCreationActor
import service.SemesterService

@Singleton
class SemesterCreationActorProvider @Inject() (
    private val system: ActorSystem,
    private val semesterService: SemesterService,
    private implicit val config: Configuration
) extends Provider[ActorRef]
    with ConfigReader {

  lazy val get = {
    val year = nonEmptyConfig("lwm.semester.year").flatMap(NaturalDescribableYear.parse)

    /* throwing providers seems to be complicated to support.
    thus, optionality has to be handled internally.
    see https://github.com/google/guice/wiki/ThrowingProviders */

    system.actorOf(SemesterCreationActor.props(semesterService, year))
  }
}
