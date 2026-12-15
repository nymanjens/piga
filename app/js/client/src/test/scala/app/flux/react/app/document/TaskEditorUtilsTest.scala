package app.flux.react.app.document

import app.common.testing.JsTestObjects._
import app.common.testing.TestObjects._
import app.flux.react.app.document.TaskEditorUtils.TaskInSeq
import app.models.document.Document.IndexedCursor
import app.models.document.Document.IndexedSelection
import utest._

import scala.collection.immutable.Seq

object TaskEditorUtilsTest extends TestSuite {

  override def tests = TestSuite {

    "applyCollapsedProperty" - {
      "empty Seq" - {
        TaskEditorUtils.applyCollapsedProperty(Seq()) ==> Stream.empty
      }
      "no collapsed tasks" - {
        val task1 = taskA.copyForTests(indentation = 0)
        val task2 = taskB.copyForTests(indentation = 2)
        val task3 = taskC.copyForTests(indentation = 0)
        TaskEditorUtils.applyCollapsedProperty(Seq(task1, task2, task3)).toVector ==> Seq(
          TaskInSeq(task1, index = 0, maybeAmountCollapsed = None, isRoot = true, isLeaf = false),
          TaskInSeq(task2, index = 1, maybeAmountCollapsed = None, isRoot = false, isLeaf = true),
          TaskInSeq(task3, index = 2, maybeAmountCollapsed = None, isRoot = true, isLeaf = true),
        )
      }
      "collapsed tasks" - {
        val task1 = taskA.copyForTests(indentation = 0, collapsed = true)
        val task2 = taskB.copyForTests(indentation = 0, collapsed = true)
        val task3 = taskC.copyForTests(indentation = 2)
        val task4 = taskD.copyForTests(indentation = 0)
        TaskEditorUtils.applyCollapsedProperty(Seq(task1, task2, task3, task4)).toVector ==> Seq(
          TaskInSeq(task1, index = 0, maybeAmountCollapsed = Some(0), isRoot = true, isLeaf = true),
          TaskInSeq(task2, index = 1, maybeAmountCollapsed = Some(1), isRoot = true, isLeaf = false),
          TaskInSeq(task4, index = 3, maybeAmountCollapsed = None, isRoot = true, isLeaf = true),
        )
      }
    }

    "indicesToDelete" - {
      "empty task without tags does not delete children" - {
        implicit val document = newDocument(
          newTask("", orderToken = orderTokenA, indentation = 0, delayedUntil = None, tags = Seq()),
          newTask("child", orderToken = orderTokenB, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask("grandchild", orderToken = orderTokenC, indentation = 2, delayedUntil = None, tags = Seq()),
          newTask("sibling", orderToken = orderTokenD, indentation = 0, delayedUntil = None, tags = Seq()),
        )
        TaskEditorUtils.indicesToDelete(IndexedSelection.atStartOfTask(0)) ==> (0 to 0)
      }
      "empty task with at least one tag deletes children" - {
        implicit val document = newDocument(
          newTask("", orderToken = orderTokenA, indentation = 0, delayedUntil = None, tags = Seq("tag")),
          newTask("child", orderToken = orderTokenB, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask("grandchild", orderToken = orderTokenC, indentation = 2, delayedUntil = None, tags = Seq()),
          newTask("sibling", orderToken = orderTokenD, indentation = 0, delayedUntil = None, tags = Seq()),
        )
        TaskEditorUtils.indicesToDelete(IndexedSelection.atStartOfTask(0)) ==> (0 to 2)
      }
      "empty collapsed task with tag deletes children" - {
        implicit val document = newDocument(
          newTask(
            "",
            orderToken = orderTokenA,
            indentation = 0,
            collapsed = true,
            delayedUntil = None,
            tags = Seq("tag"),
          ),
          newTask("child", orderToken = orderTokenB, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask("sibling", orderToken = orderTokenC, indentation = 0, delayedUntil = None, tags = Seq()),
        )
        TaskEditorUtils.indicesToDelete(IndexedSelection.atStartOfTask(0)) ==> (0 to 1)
      }
      "empty task with delayedUntil deletes children" - {
        implicit val document = newDocument(
          newTask("", orderToken = orderTokenA, indentation = 0, delayedUntil = Some(testDate), tags = Seq()),
          newTask("child", orderToken = orderTokenB, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask("sibling", orderToken = orderTokenC, indentation = 0, delayedUntil = None, tags = Seq()),
        )
        TaskEditorUtils.indicesToDelete(IndexedSelection.atStartOfTask(0)) ==> (0 to 1)
      }
      "non-empty task without tags deletes children" - {
        implicit val document = newDocument(
          newTask("parent", orderToken = orderTokenA, indentation = 0, delayedUntil = None, tags = Seq()),
          newTask("child", orderToken = orderTokenB, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask("sibling", orderToken = orderTokenC, indentation = 0, delayedUntil = None, tags = Seq()),
        )
        TaskEditorUtils.indicesToDelete(IndexedSelection.singleton(IndexedCursor(0, 3))) ==> (0 to 1)
      }
      "multi-task selection deletes children" - {
        implicit val document = newDocument(
          newTask("first", orderToken = orderTokenA, indentation = 0, delayedUntil = None, tags = Seq()),
          newTask("", orderToken = orderTokenB, indentation = 0, delayedUntil = None, tags = Seq()),
          newTask("child", orderToken = orderTokenC, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask("sibling", orderToken = orderTokenD, indentation = 0, delayedUntil = None, tags = Seq()),
        )
        TaskEditorUtils.indicesToDelete(
          IndexedSelection(IndexedCursor(0, 2), IndexedCursor(1, 0))
        ) ==> (0 to 2)
      }
    }
  }
}
