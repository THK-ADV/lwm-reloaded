package security

sealed abstract class LWMRole(val label: String)

object LWMRole {

  sealed abstract class BasicRole(label: String) extends LWMRole(label)

  sealed abstract class CourseRelatedRole(label: String) extends LWMRole(label)

  case object God          extends BasicRole("God")
  case object Admin        extends BasicRole("Administrator")
  case object EmployeeRole extends BasicRole("Mitarbeiter")
  case object StudentRole  extends BasicRole("Student")

  case object CourseEmployee  extends CourseRelatedRole("Modulmitarbeiter")
  case object CourseAssistant extends CourseRelatedRole("Hilfskraft")
  case object CourseManager   extends CourseRelatedRole("Modulverantwortlicher")

  val courseRelated: List[CourseRelatedRole] = List(CourseEmployee, CourseAssistant, CourseManager)

  val all: List[LWMRole] = List(Admin, EmployeeRole, StudentRole) ++ courseRelated
}
