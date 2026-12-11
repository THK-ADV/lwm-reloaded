package di

import javax.inject.Inject
import javax.inject.Provider
import javax.inject.Singleton

import play.api.Configuration
import service.ScheduleService
import service.ScheduleServiceImpl

@Singleton
class ScheduleServiceProvider @Inject() (config: Configuration) extends Provider[ScheduleService] {
  lazy val get = {
    val pops   = config.getOptional[Int]("lwm.schedule.populations").getOrElse(20)
    val gens   = config.getOptional[Int]("lwm.schedule.generations").getOrElse(100)
    val elites = config.getOptional[Int]("lwm.schedule.elites").getOrElse(10)

    new ScheduleServiceImpl(pops, gens, elites)
  }
}
