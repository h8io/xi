package h8io.xi.core

/** Finds a builder by reflection from its FQN, and does nothing else by reflection.
  *
  * The FQN comes from config, which is outside input, so the class is loaded without being initialized and checked to
  * be a [[StageBuilder]] before its `MODULE$` is read, which is what runs its initializer.
  */
private[core] object Builders {
  private val Segment = """\p{javaJavaIdentifierStart}\p{javaJavaIdentifierPart}*"""
  private val Fqn = s"$Segment(?:\\.$Segment)*".r

  /** The thread's context classloader, which under Spark sees user jars, or with none the one that loaded xi. */
  def contextClassLoader: ClassLoader =
    Option(Thread.currentThread.getContextClassLoader).getOrElse(getClass.getClassLoader)

  /** Whether `name` is shaped as the FQN of a top-level class, without looking for it. */
  def isFqn(name: String): Boolean = Fqn.matches(name)

  /** The builder object named `fqn`, or why there is none, to be said after the FQN. */
  def load(fqn: String, loader: ClassLoader): Either[String, StageBuilder] =
    try {
      val cls = Class.forName(fqn + "$", false, loader)
      if (classOf[StageBuilder].isAssignableFrom(cls))
        Right(cls.getField("MODULE$").get(null).asInstanceOf[StageBuilder])
      else Left("is not a StageBuilder")
    } catch {
      case _: ClassNotFoundException =>
        Left(if (exists(fqn, loader)) "is a class without a companion object" else "is not on the class path")
      case e: ReflectiveOperationException => Left(s"is not an object: ${e.toString}")
      case e: LinkageError => Left(s"cannot be loaded: ${Option(e.getCause).getOrElse(e).toString}")
    }

  private def exists(fqn: String, loader: ClassLoader): Boolean =
    try Class.forName(fqn, false, loader) ne null
    catch { case _: ClassNotFoundException => false }
}
