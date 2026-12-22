package app.models.document

import hydro.common.time.JavaTimeImplicits._
import app.models.document.DelayedTasksHelper.TaskUpdateCreator
import hydro.common.time.LocalDateTime
import hydro.common.CollectionUtils
import hydro.common.OrderToken

import scala.collection.immutable.Seq

case class DelayedTasksHelper[TaskT, UpdateT](
    tasks: Seq[TaskT],
    taskIndentation: TaskT => Int,
    taskDelayedUntil: TaskT => Option[LocalDateTime],
    taskTags: TaskT => Seq[String],
    taskOrderToken: TaskT => OrderToken,
    taskCollapsed: TaskT => Boolean,
    taskUpdateCreator: TaskUpdateCreator[TaskT, UpdateT],
    taskDescription: TaskT => String = (t: TaskT) => t.toString,
) {

  def containsDelayedTasks(): Boolean = {
    tasks.exists(_.delayedUntil.isDefined)
  }

  def missingTags(): Seq[String] = {
    Seq("#todo_unsorted", "#delayed_tasks").filter(tag => !tasks.exists(_.tags.contains(tag)))
  }

  lazy val delayedRootTasks: Seq[TaskT] = {
    delayedTasksIndices.map(tasks).filter { t =>
      t.delayedUntil.isDefined && t.indentation == delayedTasksParent.indentation + 1
    }
  }

  def validateTasks(): Unit = {
    def check(condition: Boolean, message: => String): Unit = {
      if (!condition) {
        throw new IllegalArgumentException(message)
      }
    }
    def formatList(items: Seq[String], maxToShow: Int = 5): String = {
      val shown = items.take(maxToShow).map(item => s"- $item")
      val remainder =
        if (items.size > maxToShow) Seq(s"- ... and ${items.size - maxToShow} more")
        else Seq()
      (shown ++ remainder).mkString("\n")
    }

    if (containsDelayedTasks()) {
      val missing = missingTags()
      check(
        missing.isEmpty,
        s"Document contains delayed tasks but is missing required tag(s): ${missing.mkString(", ")}.",
      )

      val delayedOutsideSection =
        for {
          (task, taskIndex) <- tasks.zipWithIndex
          if task.delayedUntil.isDefined && !delayedTasksIndices.contains(taskIndex)
        } yield task
      check(
        delayedOutsideSection.isEmpty,
        s"Found ${delayedOutsideSection.size} task(s) with a 'Delayed until' date outside #delayed_tasks:\n" +
          formatList(delayedOutsideSection.map(taskDescription)),
      )

      val expectedIndentation = delayedTasksParent.indentation + 1
      val delayedAtWrongIndentation =
        for {
          taskIndex <- delayedTasksIndices
          task = tasks(taskIndex)
          if task.delayedUntil.isDefined && task.indentation != expectedIndentation
        } yield task
      check(
        delayedAtWrongIndentation.isEmpty,
        s"Found ${delayedAtWrongIndentation.size} task(s) with a 'Delayed until' date nested too deeply under #delayed_tasks (expected indentation $expectedIndentation):\n" +
          formatList(delayedAtWrongIndentation.map(taskDescription)),
      )

      val directChildrenMissingDate =
        for {
          taskIndex <- delayedTasksIndices
          task = tasks(taskIndex)
          if task.indentation == expectedIndentation && task.delayedUntil.isEmpty
        } yield task
      check(
        directChildrenMissingDate.isEmpty,
        s"Found ${directChildrenMissingDate.size} direct child task(s) under #delayed_tasks missing a 'Delayed until' date:\n" +
          formatList(directChildrenMissingDate.map(taskDescription)),
      )

      val outOfOrderPairs = delayedRootTasks
        .sliding(2)
        .collect {
          case Seq(prev, next) if prev.delayedUntil.get.toLocalDate < next.delayedUntil.get.toLocalDate =>
            s"${taskDescription(prev)} comes before ${taskDescription(next)}"
        }
        .toVector
      check(
        outOfOrderPairs.isEmpty,
        s"Delayed tasks under #delayed_tasks are not in reverse chronological order (latest date should come first; found ${outOfOrderPairs.size} out-of-order pair(s)):\n" +
          formatList(outOfOrderPairs),
      )
    }
  }

  def toTodoUnsorted(rootTasks: Seq[TaskT]): Seq[UpdateT] = {
    val todoUnsortedChildIndices = indicesIncludingChildren(todoUnsortedParent)

    // Gather all tasks to move
    val tasksToMove = rootTasks.flatMap(t => indicesIncludingChildren(t)).map(tasks)

    // Generate new OrderTokens for them, appending to #todo_unsorted
    val newOrderTokens = OrderToken.evenlyDistributedValuesBetween(
      numValues = tasksToMove.size,
      lowerExclusive = Some(tasks(todoUnsortedChildIndices.max).orderToken),
      higherExclusive = CollectionUtils.maybeGet(tasks, todoUnsortedChildIndices.max + 1).map(_.orderToken),
    )

    for ((task, newOrderToken) <- tasksToMove zip newOrderTokens) yield {
      taskUpdateCreator.createUpdate(
        task,
        orderToken = newOrderToken,
        indentation = task.indentation - delayedTasksParent.indentation + todoUnsortedParent.indentation,
        delayedUntil = None,
        collapsed = task.collapsed,
      )
    }
  }

  def toDelayedTasks(rootTask: TaskT, delayedUntil: LocalDateTime): Seq[UpdateT] = {
    val tasksToMove = indicesIncludingChildren(rootTask).map(tasks)
    val maybeNextRootTask = delayedRootTasks.find(_.delayedUntil.get.toLocalDate <= delayedUntil.toLocalDate)
    val previousTaskIndex = maybeNextRootTask match {
      case Some(task) => tasks.indexOf(task) - 1
      case None       => indicesIncludingChildren(delayedTasksParent).max // Insert at the end of the list
    }
    val newOrderTokens = OrderToken.evenlyDistributedValuesBetween(
      numValues = tasksToMove.size,
      lowerExclusive = Some(tasks(previousTaskIndex).orderToken),
      higherExclusive = CollectionUtils.maybeGet(tasks, previousTaskIndex + 1).map(_.orderToken),
    )

    for ((task, newOrderToken) <- tasksToMove zip newOrderTokens)
      yield {
        taskUpdateCreator.createUpdate(
          task = task,
          orderToken = newOrderToken,
          indentation = task.indentation - rootTask.indentation + delayedTasksParent.indentation + 1,
          delayedUntil = if (task == rootTask) Some(delayedUntil) else None,
          collapsed = if (task == rootTask) tasksToMove.size > 1 else task.collapsed,
        )
      }
  }

  private lazy val maybeTodoUnsortedParent: Option[TaskT] = tasks.find(_.tags.contains("#todo_unsorted"))
  private lazy val maybeDelayedTasksParent: Option[TaskT] = tasks.find(_.tags.contains("#delayed_tasks"))
  private lazy val todoUnsortedParent: TaskT = maybeTodoUnsortedParent.get
  private lazy val delayedTasksParent: TaskT = maybeDelayedTasksParent.get

  private lazy val delayedTasksIndices: Range = indicesIncludingChildren(delayedTasksParent).drop(1)

  private def indicesIncludingChildren(task: TaskT): Range = {
    val endIndex =
      tasks.indexWhere(_.indentation <= task.indentation, from = tasks.indexOf(task) + 1) match {
        case -1 => tasks.size
        case i  => i
      }
    tasks.indexOf(task) until endIndex
  }

  implicit private class TaskWrapper(task: TaskT) {
    def indentation: Int = taskIndentation(task)
    def delayedUntil: Option[LocalDateTime] = taskDelayedUntil(task)
    def tags: Seq[String] = taskTags(task)
    def orderToken: OrderToken = taskOrderToken(task)
    def collapsed: Boolean = taskCollapsed(task)
  }
}
object DelayedTasksHelper {
  trait TaskUpdateCreator[TaskT, UpdateT] {
    def createUpdate(
        task: TaskT,
        orderToken: OrderToken,
        indentation: Int,
        delayedUntil: Option[LocalDateTime],
        collapsed: Boolean,
    ): UpdateT
  }
}
