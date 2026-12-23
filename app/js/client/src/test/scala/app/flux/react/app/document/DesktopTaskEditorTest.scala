package app.flux.react.app.document

import app.common.testing.JsTestObjects._
import app.common.testing.TestObjects._
import app.flux.stores.document.DocumentStore
import app.models.document.Document
import app.models.document.Document.IndexedCursor
import app.models.document.Document.IndexedSelection
import app.models.document.TextWithMarkup
import app.models.document.TextWithMarkup.Formatting
import hydro.common.DomNodeUtils
import hydro.common.time.LocalDateTime
import japgolly.scalajs.react.ReactDOM
import japgolly.scalajs.react.ReactDOMServer
import japgolly.scalajs.react.test.Simulate
import org.scalajs.dom
import org.scalajs.dom.raw.HTMLInputElement
import utest._

import java.time.Month.JANUARY

import scala.collection.immutable.Seq
import scala.collection.mutable
import scala.scalajs.js

object DesktopTaskEditorTest extends TestSuite {

  override def tests = TestSuite {
    val testModule = new Module
    val editor = testModule.desktopTaskEditor

    "convertToMarkdown" - {
      "single task" - {
        "with formatting" - {
          editor.convertToMarkdown(Seq(newTask(content = textWithMarkup("a") + italic("b")))) ==>
            "a*b*"
        }
      }
      "multiple tasks" - {
        "with formatting" - {
          editor.convertToMarkdown(
            Seq(
              newTask(content = textWithMarkup("a") + italic("b")),
              newTask(content = textWithMarkup("a") + italic("b")),
            )
          ) ==>
            """- a*b*
              |- a*b*
              |""".stripMargin
        }
        "Handles newline in task" - {
          editor.convertToMarkdown(
            Seq(
              newTask("a\nb"),
              newTask("c\nd"),
            )
          ) ==>
            s"""- a${"  " /* Suffix via code to avoid triming whitespace*/}
               |  b
               |- c${"  " /* Suffix via code to avoid triming whitespace*/}
               |  d
               |""".stripMargin
        }
        "handles indentation" - {
          editor.convertToMarkdown(
            Seq(
              newTask("a", indentation = 2),
              newTask("b\nB", indentation = 4),
              newTask("c", indentation = 1),
            )
          ) ==>
            s"""  - a
               |      - b${"  " /* Suffix via code to avoid triming whitespace*/}
               |        B
               |- c
               |""".stripMargin
        }
      }
    }

    "convertToClipboardData" - {
      "covers multiple lines" - {
        editor.convertToClipboardData(
          newDocument(
            newTask("abc", tags = Seq()),
            newTask("defg", tags = Seq()),
            newTask("hij", tags = Seq()),
          ),
          IndexedSelection(start = IndexedCursor(0, 1), end = IndexedCursor(2, 2)),
        ) ==>
          editor.ClipboardData(
            htmlText = removeFormattingWhitespace("""
              <ul>
                <li piga="true">bc</li>
                <li piga="true">defg</li>
                <li piga="true">hi</li>
              </ul>
            """),
            plainText = "bc\ndefg\nhi",
          )
      }
      "with formatting" - {
        editor.convertToClipboardData(
          newDocument(
            newTask(content = textWithMarkup("a") + italic("b"), tags = Seq())
          ),
          IndexedSelection(start = IndexedCursor(0, 0), end = IndexedCursor(0, 2)),
        ) ==>
          editor.ClipboardData(
            htmlText = removeFormattingWhitespace("""
              <span piga="true">
                a<i>b</i>
              </span>
            """),
            plainText = "ab",
          )
      }
      "collapsed and with tasks" - {
        "single task" - {
          "whole task is selected" - {
            editor.convertToClipboardData(
              newDocument(
                newTask("ABC", collapsed = true, checked = true, tags = Seq("XX", "YY"))
              ),
              IndexedSelection(start = IndexedCursor(0, 0), end = IndexedCursor(0, 3)),
            ) ==>
              editor.ClipboardData(
                htmlText = removeFormattingWhitespace("""
                    <span piga="true" piga-checked="true" piga-tags="XX,YY">
                      ABC
                    </span>
                  """),
                plainText = "ABC",
              )
          }
        }
        "multiple tasks" - {
          "whole tasks are selected" - {
            editor.convertToClipboardData(
              newDocument(
                newTask("ABC", collapsed = true, tags = Seq("XX", "YY")),
                newTask("DEF", collapsed = true, tags = Seq()),
              ),
              IndexedSelection(start = IndexedCursor(0, 0), end = IndexedCursor(1, 3)),
            ) ==>
              editor.ClipboardData(
                htmlText = removeFormattingWhitespace("""
                    <ul>
                      <li piga="true" piga-collapsed="true" piga-tags="XX,YY">
                        ABC
                      </li>
                      <li piga="true" piga-collapsed="true">
                        DEF
                      </li>
                    </ul>
                  """),
                plainText = "ABC\nDEF",
              )
          }
          "tasks are partially selected" - {
            editor.convertToClipboardData(
              newDocument(
                newTask("ABC", collapsed = true, tags = Seq("XX", "YY")),
                newTask("DEF", collapsed = true, tags = Seq()),
              ),
              IndexedSelection(start = IndexedCursor(0, 1), end = IndexedCursor(1, 2)),
            ) ==>
              editor.ClipboardData(
                htmlText = removeFormattingWhitespace("""
                    <ul>
                      <li piga="true" piga-collapsed="true">
                        BC
                      </li>
                      <li piga="true" piga-collapsed="true">
                        DE
                      </li>
                    </ul>
                  """),
                plainText = "BC\nDE",
              )
          }
        }
      }
      "escapes html" - {
        editor.convertToClipboardData(
          newDocument(
            newTask("a<b>cd", tags = Seq())
          ),
          IndexedSelection(start = IndexedCursor(0, 0), end = IndexedCursor(0, 5)),
        ) ==>
          editor.ClipboardData(
            htmlText = removeFormattingWhitespace("""
              <span piga="true">
                a&lt;b&gt;c
              </span>
            """),
            plainText = "a<b>c",
          )
      }
      "converts newline to <br>" - {
        editor.convertToClipboardData(
          newDocument(
            newTask("a\nb", tags = Seq())
          ),
          IndexedSelection(start = IndexedCursor(0, 0), end = IndexedCursor(0, 3)),
        ) ==>
          editor.ClipboardData(
            htmlText = removeFormattingWhitespace("""
              <span piga="true">
                a<br />b
              </span>
            """),
            plainText = "a\nb",
          )
      }
      "handles indentation" - {
        editor.convertToClipboardData(
          newDocument(
            newTask("a", indentation = 2, tags = Seq()),
            newTask("b", indentation = 4, tags = Seq()),
            newTask("c", indentation = 1, tags = Seq()),
          ),
          IndexedSelection(start = IndexedCursor(0, 0), end = IndexedCursor(2, 1)),
        ) ==>
          editor.ClipboardData(
            htmlText = removeFormattingWhitespace("""
              <ul>
                <ul>
                  <li piga="true">a</li>
                  <ul>
                    <ul>
                      <li piga="true">b</li>
                    </ul>
                  </ul>
                </ul>
                <li piga="true">c</li>
              </ul>
            """),
            plainText = "a\nb\nc",
          )
      }
    }
    "clipboardStringToReplacement" - {
      def replacement(firstPartContent: TextWithMarkup, parts: editor.Replacement.Part*) =
        editor.Replacement.create(firstPartContent, parts: _*)
      def replacementFromParts(parts: editor.Replacement.Part*) = editor.Replacement(parts.toList)
      def replacementPart(
          content: String,
          indentation: Int = 0,
          collapsed: Boolean = false,
          checked: Boolean = false,
          tags: Seq[String] = Seq(),
      ) =
        editor.Replacement.Part(textWithMarkup(content), indentation, collapsed, checked, tags)
      def replacementPartFormatted(
          content: TextWithMarkup,
          indentation: Int = 0,
          collapsed: Boolean = false,
          checked: Boolean = false,
          tags: Seq[String] = Seq(),
      ) =
        editor.Replacement.Part(content, indentation, collapsed, checked, tags)
      def asHtml(s: String) = editor.ClipboardData(htmlText = s, plainText = "")
      def asText(s: String) = editor.ClipboardData(htmlText = "", plainText = s)

      "htmlText input from piga" - {
        "without list tags" - {
          "br" - {
            editor.clipboardStringToReplacement(
              asHtml(removeFormattingWhitespace("""
                <span piga="true">
                  abc<br />def
                </span>
              """)),
              baseFormatting = Formatting.none,
            ) ==>
              replacement(textWithMarkup("abc\ndef"))
          }
          "applies formatting" - {
            editor.clipboardStringToReplacement(
              asHtml(removeFormattingWhitespace("""
                <span piga="true">
                  a<i>b</i>c
                </span>
              """)),
              baseFormatting = Formatting.none,
            ) ==>
              replacement(textWithMarkup("a") + italic("b") + textWithMarkup("c"))
          }
          "with tags and collapsed" - {
            editor.clipboardStringToReplacement(
              asHtml(removeFormattingWhitespace("""
                <span piga="true" piga-collapsed="true" piga-tags="XX,YY">
                  a<i>b</i>c
                </span>
              """)),
              baseFormatting = Formatting.none,
            ) ==>
              replacementFromParts(
                replacementPartFormatted(
                  textWithMarkup("a") + italic("b") + textWithMarkup("c"),
                  collapsed = true,
                  tags = Seq("XX", "YY"),
                )
              )
          }
        }
        "with list tags" - {
          editor.clipboardStringToReplacement(
            asHtml(removeFormattingWhitespace("""
           <ul>
             <li piga="true">
               a<br />b
             </li>
             <li piga="true" piga-collapsed="true" piga-checked="true" piga-tags="XX,YY">
               xyz
             </li>
           </ul>
          """)),
            baseFormatting = Formatting.none,
          ) ==>
            replacement(
              textWithMarkup("a\nb"),
              replacementPart("xyz", collapsed = true, checked = true, tags = Seq("XX", "YY")),
            )
        }
      }
      "htmlText input from outside piga" - {
        "without list tags" - {
          "p and div" - {
            editor.clipboardStringToReplacement(
              asHtml(removeFormattingWhitespace("""
              <p>a<br />b</p>
              <div>c</div>
              d
            """)),
              baseFormatting = Formatting.none,
            ) ==>
              replacement(
                textWithMarkup("a"),
                replacementPart("b"),
                replacementPart("c"),
                replacementPart("d"),
              )
          }
          "br" - {
            editor.clipboardStringToReplacement(asHtml("abc<br/>def"), baseFormatting = Formatting.none) ==>
              replacement(textWithMarkup("abc"), replacementPart("def"))
          }
          "newline" - {
            editor.clipboardStringToReplacement(asHtml("abc\ndef"), baseFormatting = Formatting.none) ==>
              replacement(textWithMarkup("abc"), replacementPart("def"))
          }
          "applies formatting" - {
            editor.clipboardStringToReplacement(asHtml("a<i>b</i>c"), baseFormatting = Formatting.none) ==>
              replacement(textWithMarkup("a") + italic("b") + textWithMarkup("c"))
          }
          "ignores html comments" - {
            editor.clipboardStringToReplacement(
              asHtml("<!-- comment -->abc"),
              baseFormatting = Formatting.none,
            ) ==>
              replacement(textWithMarkup("abc"))
          }
          "ignores style tags" - {
            editor.clipboardStringToReplacement(
              asHtml("""<style type="text/css">STYLE</style>abc"""),
              baseFormatting = Formatting.none,
            ) ==>
              replacement(textWithMarkup("abc"))
          }
        }
        "with list tags" - {
          "single level" - {
            editor.clipboardStringToReplacement(
              asHtml(removeFormattingWhitespace("""
                <ul>
                  <li>
                    <p>a<br />b</p>
                    <div>c</div>
                  </li>
                  <li>xy<i>z</i></li>
                </ul>
              """)),
              baseFormatting = Formatting.none,
            ) ==>
              replacement(
                textWithMarkup("a\nb\nc"),
                replacementPartFormatted(textWithMarkup("xy") + italic("z"), indentation = 0),
              )
          }
          "nested level" - {
            editor.clipboardStringToReplacement(
              asHtml(removeFormattingWhitespace("""
                <ul>
                  <li>abc</li>
                  <ul>
                    <li>def</li>
                    <li>
                      ghi
                      <ul>
                        <li>klm</li>
                      </ul>
                    </li>
                  </ul>
                </ul>
              """)),
              baseFormatting = Formatting.none,
            ) ==>
              replacement(
                textWithMarkup("abc"),
                replacementPart("def", indentation = 1),
                replacementPart("ghi", indentation = 1),
                replacementPart("klm", indentation = 2),
              )
          }
        }
        "inside and outside list tags" - {
          editor.clipboardStringToReplacement(
            asHtml(removeFormattingWhitespace("""
             a<i>b</i>c
             <ul>
               <li>
                 d<i>e</i>f
               </li>
             </ul>
            """)),
            baseFormatting = Formatting.none,
          ) ==>
            replacement(
              textWithMarkup("a") + italic("b") + textWithMarkup("c"),
              replacementPartFormatted(textWithMarkup("d") + italic("e") + textWithMarkup("f")),
            )
        }
        "with baseFormatting" - {
          editor
            .clipboardStringToReplacement(asHtml("abc"), baseFormatting = Formatting(italic = true)) ==>
            replacement(italic("abc"))
        }
      }
      "plainText input" - {
        "newline" - {
          editor.clipboardStringToReplacement(asText("abc\ndef"), baseFormatting = Formatting.none) ==>
            replacement(textWithMarkup("abc"), replacementPart("def"))
        }
        "with HTML tag" - {
          editor
            .clipboardStringToReplacement(asText("abc<br/>def"), baseFormatting = Formatting.none) ==>
            replacement(textWithMarkup("abc<br/>def"))
        }
        "with baseFormatting" - {
          editor
            .clipboardStringToReplacement(asText("abc"), baseFormatting = Formatting(italic = true)) ==>
            replacement(italic("abc"))
        }
      }
    }
    "convertToClipboardData(clipboardStringToReplacement)" - {
      def asHtml(s: String) = editor.ClipboardData(htmlText = s, plainText = "")
      def roundTrip(html: String): Unit = {
        val replacement =
          editor.clipboardStringToReplacement(asHtml(html), baseFormatting = Formatting.none)
        val clipboardData = editor.convertToClipboardData(
          newDocument(
            replacement.parts.map(p =>
              newTask(
                content = p.content,
                orderToken = orderTokenA,
                indentation = 10 + p.indentationRelativeToCurrent,
                collapsed = p.collapsed,
                checked = p.checked,
                tags = p.tags,
              )
            ): _*
          ),
          IndexedSelection(
            start = IndexedCursor(0, 0),
            end = IndexedCursor(replacement.parts.length - 1, replacement.parts.last.contentString.length),
          ),
        )
        clipboardData.htmlText ==> html
      }
      "covers multiple lines" - {
        roundTrip(removeFormattingWhitespace("""
          <ul>
            <li piga="true">bc</li>
            <li piga="true" piga-checked="true">defg</li>
            <li piga="true">hi</li>
          </ul>
        """))
      }
      "with formatting and tags" - {
        roundTrip(removeFormattingWhitespace("""
          <span piga="true" piga-checked="true" piga-tags="XX,YY">
            <b>this is bold</b>
            <i>this is italic</i>
            <code>this is code</code>
            <s>striked through</s>
            <a href="http://example.com">this is a link</a>
          </span>
        """))
      }
      "escapes html" - {
        roundTrip(removeFormattingWhitespace("""
          <span piga="true">
            a&lt;b&gt;c
          </span>
        """))
      }
      "converts newline to <br>" - {
        roundTrip(removeFormattingWhitespace("""
          <span piga="true">
            a<br />b
          </span>
        """))
      }
      "handles indentation, collapsed and tags" - {
        roundTrip(removeFormattingWhitespace("""
          <ul>
            <ul>
              <li piga="true" piga-collapsed="true" piga-tags="XX,YY">a</li>
              <ul>
                <ul>
                  <li piga="true">b</li>
                </ul>
              </ul>
            </ul>
            <li piga="true">c</li>
          </ul>
        """))
      }
    }

    "collapsed task rendering and findCursorInDom" - {
      def renderEditorDom(document: Document): dom.raw.Element = {
        implicit val entityAccess = testModule.fakeEntityAccess
        implicit val clock = testModule.fakeClock
        implicit val router = testModule.fakeRouterContext
        val documentStore = new DocumentStore(document)
        val container = dom.document.createElement("div")
        container.innerHTML = ReactDOMServer.renderToStaticMarkup(editor(documentStore))
        container
      }

      case class DomCursor(node: dom.raw.Node, offset: Int)
      def findCursor(taskElement: dom.raw.Element, offsetInTask: Int): DomCursor = {
        var result: DomCursor = null
        editor.findCursorInDom(taskElement, offsetInTask) { (node, offset) =>
          result = DomCursor(node, offset)
        }
        result
      }

      def childTagNames(element: dom.raw.Element): Seq[String] =
        DomNodeUtils.children(element).map(n => DomNodeUtils.asElement(n).map(_.tagName).getOrElse("TEXT"))

      "empty collapsed task with tag renders inline-block <br> wrapper before li:after suffix" - {
        val document = newDocument(
          newTask("A", orderToken = orderTokenA, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask(
            "",
            orderToken = orderTokenB,
            indentation = 1,
            collapsed = true,
            delayedUntil = None,
            tags = Seq("tag"),
          ),
          newTask("child 1", orderToken = orderTokenC, indentation = 2, delayedUntil = None, tags = Seq()),
          newTask("child 2", orderToken = orderTokenD, indentation = 2, delayedUntil = None, tags = Seq()),
          newTask("B", orderToken = orderTokenE, indentation = 1, delayedUntil = None, tags = Seq()),
        )
        val domRoot = renderEditorDom(document)

        val li = domRoot.querySelector("#teli-1")
        val childNodes = DomNodeUtils.children(li)
        childTagNames(li) ==> Seq("SPAN", "SPAN")
        DomNodeUtils.asElement(childNodes(0)).get.classList.contains("tag") ==> true
        val caretSpan = DomNodeUtils.asElement(childNodes(1)).get
        caretSpan.classList.contains("empty-collapsed-task-caret") ==> true
        childTagNames(caretSpan) ==> Seq("BR")

        // renderToStaticMarkup HTML-escapes quotes inside <style>, which innerHTML preserves as raw text
        val stylesText =
          (0 until domRoot.querySelectorAll("style").length)
            .map(domRoot.querySelectorAll("style").item(_).textContent)
            .mkString("\n")
            .replace("&quot;", "\"")
        assert(stylesText.contains("""#tag-1-0:after {content: "tag";}"""))
        assert(stylesText.contains("""#teli-1:after {content: "  {+ 2}";}"""))

        findCursor(li, offsetInTask = 0) ==> DomCursor(li, 1)
      }

      "empty collapsed task without tag renders inline-block <br> wrapper" - {
        val document = newDocument(
          newTask("A", orderToken = orderTokenA, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask(
            "",
            orderToken = orderTokenB,
            indentation = 1,
            collapsed = true,
            delayedUntil = None,
            tags = Seq(),
          ),
          newTask("child 1", orderToken = orderTokenC, indentation = 2, delayedUntil = None, tags = Seq()),
          newTask("B", orderToken = orderTokenD, indentation = 1, delayedUntil = None, tags = Seq()),
        )
        val domRoot = renderEditorDom(document)

        val li = domRoot.querySelector("#teli-1")
        val childNodes = DomNodeUtils.children(li)
        childTagNames(li) ==> Seq("SPAN")
        val caretSpan = DomNodeUtils.asElement(childNodes(0)).get
        caretSpan.classList.contains("empty-collapsed-task-caret") ==> true
        childTagNames(caretSpan) ==> Seq("BR")

        findCursor(li, offsetInTask = 0) ==> DomCursor(li, 0)
      }

      "non-empty collapsed task with tag renders text without caret wrapper" - {
        val document = newDocument(
          newTask("A", orderToken = orderTokenA, indentation = 1, delayedUntil = None, tags = Seq()),
          newTask(
            "Hello",
            orderToken = orderTokenB,
            indentation = 1,
            collapsed = true,
            delayedUntil = None,
            tags = Seq("tag"),
          ),
          newTask("child 1", orderToken = orderTokenC, indentation = 2, delayedUntil = None, tags = Seq()),
          newTask("B", orderToken = orderTokenD, indentation = 1, delayedUntil = None, tags = Seq()),
        )
        val domRoot = renderEditorDom(document)

        val li = domRoot.querySelector("#teli-1")
        val childNodes = DomNodeUtils.children(li)
        childTagNames(li) ==> Seq("SPAN", "TEXT")
        DomNodeUtils.asElement(childNodes(0)).get.classList.contains("tag") ==> true
        childNodes(1).nodeValue ==> "Hello"

        findCursor(li, offsetInTask = 0) ==> DomCursor(childNodes(1), 0)
        findCursor(li, offsetInTask = 5) ==> DomCursor(childNodes(1), 5)
      }
    }

    "DOM desync prevention and self-healing" - {
      "expectedDomText accounts for empty tasks, plain text, and trailing newlines" - {
        editor.expectedDomText(newTask("")) ==> ""
        editor.expectedDomText(newTask("Hello")) ==> "Hello"
        editor.expectedDomText(newTask("Hello\n")) ==> "Hello\n "
        editor.expectedDomText(newTask("Hello\nWorld")) ==> "Hello\nWorld"
      }

      "recovers when React's Text node inside <li> is detached and replaced with same-text node" - {
        withMountedEditor(newDocument(newTask("Hello", delayedUntil = None, tags = Seq()))) { harness =>
          val li = harness.taskLi(0)
          // Simulate browser contentEditable detaching React's Text node and inserting a new Text node
          // with the exact same text. Selection remains inside <li> (so tupleFromSelection returns Some).
          val browserTextNode = dom.document.createTextNode("Hello")
          while (li.firstChild != null) {
            li.removeChild(li.firstChild)
          }
          li.appendChild(browserTextNode)
          harness.setDomSelection(browserTextNode, 5)

          harness.typeKey("!")
          harness.documentStore.state.document.tasks(0).contentString ==> "Hello!"
          harness.taskLi(0).textContent ==> "Hello!"

          // Subsequent typing continues to update the live DOM normally
          harness.typeKey("?")
          harness.documentStore.state.document.tasks(0).contentString ==> "Hello!?"
          harness.taskLi(0).textContent ==> "Hello!?"
        }
      }

      "recovers when browser replaces React's Text node with <br> before next edit" - {
        withMountedEditor(newDocument(newTask("A", delayedUntil = None, tags = Seq()))) { harness =>
          val li = harness.taskLi(0)
          while (li.firstChild != null) {
            li.removeChild(li.firstChild)
          }
          li.appendChild(dom.document.createElement("br"))
          harness.setDomSelection(li, 0)

          harness.typeKey("x")
          harness.documentStore.state.document.tasks(0).contentString ==> "xA"
          harness.taskLi(0).textContent ==> "xA"
          assert(harness.taskLi(0).querySelector("br") == null)
        }
      }

      "composition on an empty task where browser removes <br> does not throw or duplicate text" - {
        withMountedEditor(newDocument(newTask("", delayedUntil = None, tags = Seq()))) { harness =>
          val li = harness.taskLi(0)
          harness.setDomSelection(li, 0)

          Simulate.compositionStart(harness.editorDiv)
          // Simulate browser removing <br> and inserting composition text directly into <li>
          while (li.firstChild != null) {
            li.removeChild(li.firstChild)
          }
          val composedText = dom.document.createTextNode("ë")
          li.appendChild(composedText)
          harness.setDomSelection(composedText, 1)

          Simulate.compositionEnd(harness.editorDiv, eventData = js.Dynamic.literal(data = "ë"))

          harness.documentStore.state.document.tasks(0).contentString ==> "ë"
          harness.taskLi(0).textContent ==> "ë"

          // Subsequent typing works on the freshly mounted React Text node
          harness.typeKey("a")
          harness.documentStore.state.document.tasks(0).contentString ==> "ëa"
          harness.taskLi(0).textContent ==> "ëa"
        }
      }

      "composition replacing selected text does not freeze subsequent typing" - {
        withMountedEditor(newDocument(newTask("Hello", delayedUntil = None, tags = Seq()))) { harness =>
          val li = harness.taskLi(0)
          val initialText = harness.taskTextNode(0)
          harness.setDomSelection(initialText, 0, initialText, 5)

          Simulate.compositionStart(harness.editorDiv)
          // Simulate browser replacing React's Text("Hello") with a new browser-owned Text("é")
          li.removeChild(initialText)
          val composedText = dom.document.createTextNode("é")
          li.appendChild(composedText)
          harness.setDomSelection(composedText, 1)

          Simulate.compositionEnd(harness.editorDiv, eventData = js.Dynamic.literal(data = "é"))
          harness.documentStore.state.document.tasks(0).contentString ==> "é"
          harness.taskLi(0).textContent ==> "é"

          // Subsequent typing must appear in the live DOM (previously stayed stuck at "é")
          harness.typeKey("s")
          harness.documentStore.state.document.tasks(0).contentString ==> "és"
          harness.taskLi(0).textContent ==> "és"
        }
      }

      "cancelled composition restores clean React DOM" - {
        withMountedEditor(newDocument(newTask("Hello", delayedUntil = None, tags = Seq()))) { harness =>
          val li = harness.taskLi(0)
          val initialText = harness.taskTextNode(0)
          harness.setDomSelection(initialText, 5)

          Simulate.compositionStart(harness.editorDiv)
          li.textContent = "Hello'"
          Simulate.compositionEnd(harness.editorDiv, eventData = js.Dynamic.literal(data = ""))

          harness.documentStore.state.document.tasks(0).contentString ==> "Hello"
          harness.taskLi(0).textContent ==> "Hello"

          harness.typeKey("!")
          harness.documentStore.state.document.tasks(0).contentString ==> "Hello!"
          harness.taskLi(0).textContent ==> "Hello!"
        }
      }

      "Shift+Backspace and Shift+Delete are handled via React instead of falling through to contentEditable" - {
        withMountedEditor(newDocument(newTask("Hello", delayedUntil = None, tags = Seq()))) { harness =>
          harness.setDomSelection(harness.taskTextNode(0), 5)

          harness.typeKey("Backspace", shiftKey = true)
          harness.documentStore.state.document.tasks(0).contentString ==> "Hell"
          harness.taskLi(0).textContent ==> "Hell"

          harness.setDomSelection(harness.taskTextNode(0), 0)
          harness.typeKey("Delete", shiftKey = true)
          harness.documentStore.state.document.tasks(0).contentString ==> "ell"
          harness.taskLi(0).textContent ==> "ell"
        }
      }

      "native beforeinput prevents browser DOM mutations and inserts non-composition insertText via React" - {
        withMountedEditor(newDocument(newTask("Hello", delayedUntil = None, tags = Seq()))) { harness =>
          harness.setDomSelection(harness.taskTextNode(0), 5)

          val deleteEvent = harness.dispatchBeforeInput(inputType = "deleteContentBackward")
          deleteEvent.defaultPrevented ==> true
          harness.taskLi(0).textContent ==> "Hello"

          val insertEvent = harness.dispatchBeforeInput(inputType = "insertText", data = "€")
          insertEvent.defaultPrevented ==> true
          harness.documentStore.state.document.tasks(0).contentString ==> "Hello€"
          harness.taskLi(0).textContent ==> "Hello€"

          val compositionEvent =
            harness.dispatchBeforeInput(inputType = "insertCompositionText", data = "ë", isComposing = true)
          compositionEvent.defaultPrevented ==> false
        }
      }

      "recovers via <ul> remount when a <li> was removed from <ul> by browser mutation" - {
        withMountedEditor(
          newDocument(
            newTask("First", orderToken = orderTokenA, delayedUntil = None, tags = Seq()),
            newTask("Second", orderToken = orderTokenB, delayedUntil = None, tags = Seq()),
          )
        ) { harness =>
          val li1 = harness.taskLi(1)
          // Simulate browser removing <li> 1 directly from <ul>
          li1.parentNode.removeChild(li1)
          harness.setDomSelection(harness.taskTextNode(0), 5)

          // Deleting across the task boundary touches removed task 1; must not throw NotFoundError
          harness.typeKey("Delete")
          harness.documentStore.state.document.tasks.map(_.contentString) ==> Seq("FirstSecond")
          harness.taskLi(0).textContent ==> "FirstSecond"
        }
      }

      "unexpected onInput mutation heals DOM immediately" - {
        withMountedEditor(newDocument(newTask("Hello", delayedUntil = None, tags = Seq()))) { harness =>
          val li = harness.taskLi(0)
          li.textContent = "CORRUPTED"
          harness.setDomSelection(harness.taskTextNode(0), 5)

          Simulate.input(harness.editorDiv)
          harness.taskLi(0).textContent ==> "Hello"

          harness.typeKey("!")
          harness.documentStore.state.document.tasks(0).contentString ==> "Hello!"
          harness.taskLi(0).textContent ==> "Hello!"
        }
      }

      "recovers detached Text node in a task with tags without losing the tags" - {
        withMountedEditor(newDocument(newTask("Hello", delayedUntil = None, tags = Seq("mytag")))) {
          harness =>
            val li = harness.taskLi(0)
            val origText = harness.taskTextNode(0)
            val browserTextNode = dom.document.createTextNode("Hello")
            li.replaceChild(browserTextNode, origText)
            harness.setDomSelection(browserTextNode, 5)

            harness.typeKey("!")
            harness.documentStore.state.document.tasks(0).contentString ==> "Hello!"
            harness.taskLi(0).textContent ==> "Hello!"
            assert(harness.taskLi(0).querySelector(".tag") != null)
        }
      }
    }

    "clipboard copy behavior" - {
      def withFakeExecCommandCopy[A](
          targetNode: => dom.raw.Node
      )(body: (() => Option[Map[String, String]]) => A): A = {
        val docDyn = dom.document.asInstanceOf[js.Dynamic]
        val origExecCommand = docDyn.execCommand
        var lastClipboardData: Option[Map[String, String]] = None

        docDyn.execCommand = ((command: String) => {
          if (command == "copy") {
            val dataMap = mutable.Map[String, String]()
            val fakeClipboardData = js.Dynamic.literal(
              setData = ((tpe: String, value: String) => {
                dataMap.put(tpe, value)
                ()
              }): js.Function2[String, String, Unit],
              getData = ((tpe: String) => dataMap.getOrElse(tpe, "")): js.Function1[String, String],
            )
            val copyEvent = js.Dynamic
              .newInstance(dom.window.asInstanceOf[js.Dynamic].Event)(
                "copy",
                js.Dynamic.literal(bubbles = true, cancelable = true),
              )
              .asInstanceOf[dom.raw.Event]
            copyEvent.asInstanceOf[js.Dynamic].clipboardData = fakeClipboardData
            targetNode.dispatchEvent(copyEvent)
            assert(copyEvent.defaultPrevented)
            lastClipboardData = Some(dataMap.toMap)
            true
          } else {
            false
          }
        }): js.Function1[String, Boolean]

        try {
          body(() => lastClipboardData)
        } finally {
          docDyn.execCommand = origExecCommand
        }
      }

      def withFakeNavigatorClipboard[A](
          writeTextFn: Option[String => js.Promise[Unit]]
      )(body: => A): A = {
        val nav = dom.window.navigator.asInstanceOf[js.Object]
        val hadOwnClipboard = nav.hasOwnProperty("clipboard")
        val origDescriptor = js.Object.getOwnPropertyDescriptor(nav, "clipboard")
        val fakeClipboard: js.Any = writeTextFn match {
          case Some(fn) =>
            js.Dynamic.literal(
              writeText = (fn: js.Function1[String, js.Promise[Unit]])
            )
          case None =>
            js.undefined
        }
        js.Object.defineProperty(
          nav,
          "clipboard",
          js.Dynamic
            .literal(
              configurable = true,
              writable = true,
              value = fakeClipboard,
            )
            .asInstanceOf[js.PropertyDescriptor],
        )
        try {
          body
        } finally {
          if (hadOwnClipboard && !js.isUndefined(origDescriptor)) {
            js.Object.defineProperty(nav, "clipboard", origDescriptor)
          } else {
            js.Dynamic.global.Reflect.deleteProperty(nav, "clipboard")
          }
        }
      }

      "Alt+Shift+M copies full task and children as plain-text markdown only via execCommand fallback" - {
        withMountedEditor(
          newDocument(
            newTask(
              content = textWithMarkup("Parent ") + italic("task"),
              indentation = 0,
              orderToken = orderTokenA,
              delayedUntil = None,
              tags = Seq(),
            ),
            newTask(
              content = textWithMarkup("Child task"),
              indentation = 1,
              orderToken = orderTokenB,
              delayedUntil = None,
              tags = Seq(),
            ),
          )
        ) { harness =>
          // Select only a substring ("Parent") of the first task
          val firstTextNode = harness.taskTextNode(0)
          harness.setDomSelection(firstTextNode, 0, firstTextNode, 6)

          withFakeNavigatorClipboard(None) {
            withFakeExecCommandCopy(harness.taskLi(0)) { getLastClipboardData =>
              harness.typeKey("M", shiftKey = true, altKey = true)

              val clipboardData = getLastClipboardData().get
              clipboardData.get("text/plain") ==> Some("- Parent *task*\n  - Child task\n")
              clipboardData.get("text/html") ==> None
            }
          }
        }
      }

      "Alt+Shift+M uses navigator.clipboard.writeText when available" - {
        withMountedEditor(
          newDocument(
            newTask(
              content = textWithMarkup("Parent ") + italic("task"),
              indentation = 0,
              orderToken = orderTokenA,
              delayedUntil = None,
              tags = Seq(),
            ),
            newTask(
              content = textWithMarkup("Child task"),
              indentation = 1,
              orderToken = orderTokenB,
              delayedUntil = None,
              tags = Seq(),
            ),
          )
        ) { harness =>
          val firstTextNode = harness.taskTextNode(0)
          harness.setDomSelection(firstTextNode, 0, firstTextNode, 6)

          var writtenPlainText: Option[String] = None
          withFakeNavigatorClipboard(
            Some(text => {
              writtenPlainText = Some(text)
              js.Promise.resolve[Unit](())
            })
          ) {
            withFakeExecCommandCopy(harness.taskLi(0)) { getLastClipboardData =>
              harness.typeKey("M", shiftKey = true, altKey = true)

              writtenPlainText ==> Some("- Parent *task*\n  - Child task\n")
              getLastClipboardData() ==> None
            }
          }
        }
      }

      "Ctrl+Shift+C copies full task and children as HTML and plain text" - {
        withMountedEditor(
          newDocument(
            newTask(
              content = textWithMarkup("Parent ") + italic("task"),
              indentation = 0,
              orderToken = orderTokenA,
              delayedUntil = None,
              tags = Seq(),
            ),
            newTask(
              content = textWithMarkup("Child task"),
              indentation = 1,
              orderToken = orderTokenB,
              delayedUntil = None,
              tags = Seq(),
            ),
          )
        ) { harness =>
          val firstTextNode = harness.taskTextNode(0)
          harness.setDomSelection(firstTextNode, 0, firstTextNode, 6)

          withFakeExecCommandCopy(harness.taskLi(0)) { getLastClipboardData =>
            harness.typeKey("C", ctrlKey = true, shiftKey = true)

            val clipboardData = getLastClipboardData().get
            clipboardData.get("text/plain") ==> Some("Parent task\nChild task")
            clipboardData.get("text/html") ==> Some(
              removeFormattingWhitespace("""
                <ul>
                  <li piga="true">Parent <i>task</i></li>
                  <ul>
                    <li piga="true">Child task</li>
                  </ul>
                </ul>
              """)
            )
          }
        }
      }

      "regular copy event still sets HTML and plain text after Alt+Shift+M" - {
        withMountedEditor(
          newDocument(
            newTask(
              content = textWithMarkup("Parent ") + italic("task"),
              indentation = 0,
              orderToken = orderTokenA,
              delayedUntil = None,
              tags = Seq(),
            )
          )
        ) { harness =>
          val firstTextNode = harness.taskTextNode(0)
          harness.setDomSelection(firstTextNode, 0, firstTextNode, 6)

          withFakeNavigatorClipboard(None) {
            withFakeExecCommandCopy(harness.taskLi(0)) { getLastClipboardData =>
              harness.typeKey("M", shiftKey = true, altKey = true)
              getLastClipboardData().get.get("text/html") ==> None

              // Simulate a normal user Ctrl+C copy event afterwards
              val normalDataMap = mutable.Map[String, String]()
              val normalClipboardData = js.Dynamic.literal(
                setData = ((tpe: String, value: String) => {
                  normalDataMap.put(tpe, value)
                  ()
                }): js.Function2[String, String, Unit],
                getData = ((tpe: String) => normalDataMap.getOrElse(tpe, "")): js.Function1[String, String],
              )
              val normalCopyEvent = js.Dynamic
                .newInstance(dom.window.asInstanceOf[js.Dynamic].Event)(
                  "copy",
                  js.Dynamic.literal(bubbles = true, cancelable = true),
                )
                .asInstanceOf[dom.raw.Event]
              normalCopyEvent.asInstanceOf[js.Dynamic].clipboardData = normalClipboardData
              harness.taskLi(0).dispatchEvent(normalCopyEvent)

              normalDataMap.get("text/plain") ==> Some("Parent")
              normalDataMap.get("text/html") ==> Some("""<span piga="true">Parent</span>""")
            }
          }
        }
      }
    }

    "delay task date picker (Alt+Shift+D)" - {
      def newDelayableDocument(): Document = newDocument(
        newTask(
          "Unsorted",
          indentation = 0,
          orderToken = orderTokenA,
          delayedUntil = None,
          tags = Seq("#todo_unsorted"),
        ),
        newTask(
          "Buy milk",
          indentation = 1,
          orderToken = orderTokenB,
          delayedUntil = None,
          tags = Seq(),
        ),
        newTask(
          "Delayed",
          indentation = 0,
          orderToken = orderTokenC,
          delayedUntil = None,
          tags = Seq("#delayed_tasks"),
        ),
      )

      def dispatchBeforeInputOn(
          target: dom.raw.Element,
          inputType: String,
          data: String = null,
          isComposing: Boolean = false,
      ): dom.raw.Event = {
        val event = js.Dynamic
          .newInstance(dom.window.asInstanceOf[js.Dynamic].Event)(
            "beforeinput",
            js.Dynamic.literal(bubbles = true, cancelable = true),
          )
          .asInstanceOf[dom.raw.Event]
        val dyn = event.asInstanceOf[js.Dynamic]
        dyn.inputType = inputType
        dyn.data = data
        dyn.isComposing = isComposing
        target.dispatchEvent(event)
        event
      }

      "renders outside contentEditable editor so typing in the input box does not edit the document" - {
        withMountedEditor(newDelayableDocument()) { harness =>
          harness.setDomSelection(harness.taskTextNode(1), 8)

          harness.typeKey("D", shiftKey = true, altKey = true)

          val dateInput =
            harness.container.querySelector(".bootbox-input-text").asInstanceOf[HTMLInputElement]
          assert(dateInput != null)
          assert(!harness.editorDiv.contains(dateInput))

          // Native beforeinput events from typing/deleting in the input must NOT be prevented
          // or routed to the document editor.
          val insertEvent = dispatchBeforeInputOn(dateInput, inputType = "insertText", data = "2")
          insertEvent.defaultPrevented ==> false
          harness.documentStore.state.document.tasks(1).contentString ==> "Buy milk"

          val deleteEvent = dispatchBeforeInputOn(dateInput, inputType = "deleteContentBackward")
          deleteEvent.defaultPrevented ==> false
          harness.documentStore.state.document.tasks(1).contentString ==> "Buy milk"

          // React keyboard, change, input, and composition events on the date picker input
          // must update the input without modifying the document.
          Simulate.keyDown(
            dateInput,
            eventData =
              js.Dynamic.literal(key = "2", keyCode = 50, shiftKey = false, ctrlKey = false, altKey = false),
          )
          Simulate.change(
            dateInput,
            eventData = js.Dynamic.literal(target = js.Dynamic.literal(value = "2000-01-10")),
          )
          Simulate.input(dateInput)
          Simulate.compositionStart(dateInput)
          Simulate.compositionEnd(dateInput, eventData = js.Dynamic.literal(data = "x"))

          dateInput.value ==> "2000-01-10"
          harness.documentStore.state.document.tasks(1).contentString ==> "Buy milk"

          // Typing on another element inside the modal (e.g. dialog container) must also not edit the document.
          val modalDiv = harness.container.querySelector(".bootbox.modal")
          assert(modalDiv != null)
          Simulate.keyDown(
            modalDiv,
            eventData =
              js.Dynamic.literal(key = "a", keyCode = 65, shiftKey = false, ctrlKey = false, altKey = false),
          )
          harness.documentStore.state.document.tasks(1).contentString ==> "Buy milk"
        }
      }

      "confirming with Enter delays the task and closes the input box" - {
        withMountedEditor(newDelayableDocument()) { harness =>
          harness.setDomSelection(harness.taskTextNode(1), 0)

          harness.typeKey("D", shiftKey = true, altKey = true)

          val dateInput =
            harness.container.querySelector(".bootbox-input-text").asInstanceOf[HTMLInputElement]
          assert(dateInput != null)

          Simulate.change(
            dateInput,
            eventData = js.Dynamic.literal(target = js.Dynamic.literal(value = "2000-01-10")),
          )
          Simulate.keyDown(
            dateInput,
            eventData = js.Dynamic
              .literal(key = "Enter", keyCode = 13, shiftKey = false, ctrlKey = false, altKey = false),
          )

          assert(harness.container.querySelector(".bootbox-input-text") == null)
          val delayedTask = harness.documentStore.state.document.tasks.find(_.contentString == "Buy milk").get
          delayedTask.delayedUntil ==> Some(LocalDateTime.of(2000, JANUARY, 10, 0, 0))
        }
      }

      "cancelling with Escape closes the input box without modifying the document" - {
        withMountedEditor(newDelayableDocument()) { harness =>
          harness.setDomSelection(harness.taskTextNode(1), 0)

          harness.typeKey("D", shiftKey = true, altKey = true)

          val dateInput =
            harness.container.querySelector(".bootbox-input-text").asInstanceOf[HTMLInputElement]
          assert(dateInput != null)

          Simulate.keyDown(
            dateInput,
            eventData = js.Dynamic
              .literal(key = "Escape", keyCode = 27, shiftKey = false, ctrlKey = false, altKey = false),
          )

          assert(harness.container.querySelector(".bootbox-input-text") == null)
          harness.documentStore.state.document.tasks(1).contentString ==> "Buy milk"
          harness.documentStore.state.document.tasks(1).delayedUntil ==> None
        }
      }
    }
  }

  private final class MountedEditorHarness(
      val container: dom.raw.Element,
      val documentStore: DocumentStore,
      setSelectionFn: (dom.raw.Node, Int, dom.raw.Node, Int) => Unit,
  ) {
    def editorDiv: dom.raw.Element = container.querySelector(".desktop-task-editor")
    def taskLi(index: Int): dom.raw.Element = container.querySelector(s"#teli-$index")
    def taskTextNode(index: Int): dom.raw.Node =
      DomNodeUtils.children(taskLi(index)).find(_.nodeType == dom.raw.Node.TEXT_NODE).get

    def setDomSelection(node: dom.raw.Node, offset: Int): Unit = {
      setSelectionFn(node, offset, node, offset)
    }

    def setDomSelection(
        anchorNode: dom.raw.Node,
        anchorOffset: Int,
        focusNode: dom.raw.Node,
        focusOffset: Int,
    ): Unit = {
      setSelectionFn(anchorNode, anchorOffset, focusNode, focusOffset)
    }

    private var nextEventTimestamp: Double = 1000.0

    def typeKey(
        key: String,
        shiftKey: Boolean = false,
        ctrlKey: Boolean = false,
        altKey: Boolean = false,
    ): Unit = {
      nextEventTimestamp += 10.0
      Simulate.keyDown(
        editorDiv,
        eventData = js.Dynamic.literal(
          key = key,
          keyCode = 0,
          shiftKey = shiftKey,
          ctrlKey = ctrlKey,
          altKey = altKey,
          metaKey = false,
          timeStamp = nextEventTimestamp,
          nativeEvent = js.Dynamic.literal(
            timeStamp = nextEventTimestamp,
            `type` = "keydown",
            isComposing = false,
          ),
        ),
      )
    }

    def dispatchBeforeInput(
        inputType: String,
        data: String = null,
        isComposing: Boolean = false,
    ): dom.raw.Event = {
      val event = js.Dynamic
        .newInstance(dom.window.asInstanceOf[js.Dynamic].Event)(
          "beforeinput",
          js.Dynamic.literal(bubbles = true, cancelable = true),
        )
        .asInstanceOf[dom.raw.Event]
      val dyn = event.asInstanceOf[js.Dynamic]
      dyn.inputType = inputType
      dyn.data = data
      dyn.isComposing = isComposing
      editorDiv.dispatchEvent(event)
      event
    }
  }

  private def withMountedEditor(document: Document)(body: MountedEditorHarness => Unit): Unit = {
    val testModule = new Module
    implicit val entityAccess = testModule.fakeEntityAccess
    implicit val clock = testModule.fakeClock
    implicit val router = testModule.fakeRouterContext
    val editor = testModule.desktopTaskEditor
    val documentStore = new DocumentStore(document)

    val winDyn = dom.window.asInstanceOf[js.Dynamic]
    val docDyn = dom.document.asInstanceOf[js.Dynamic]
    val origGetSelection = winDyn.getSelection
    val origCreateRange = docDyn.createRange
    val origLocalStorage = winDyn.localStorage

    var anchorNode: dom.raw.Node = null
    var anchorOffset: Int = 0
    var focusNode: dom.raw.Node = null
    var focusOffset: Int = 0

    def setSelectionState(aNode: dom.raw.Node, aOff: Int, fNode: dom.raw.Node, fOff: Int): Unit = {
      anchorNode = aNode
      anchorOffset = aOff
      focusNode = fNode
      focusOffset = fOff
    }

    val fakeSelection = js.Dynamic.literal(
      removeAllRanges = (() => {
        anchorNode = null
        anchorOffset = 0
        focusNode = null
        focusOffset = 0
      }): js.Function0[Unit],
      addRange = ((range: js.Dynamic) => {
        anchorNode = range.startContainer.asInstanceOf[dom.raw.Node]
        anchorOffset = range.startOffset.asInstanceOf[Int]
        focusNode = range.endContainer.asInstanceOf[dom.raw.Node]
        focusOffset = range.endOffset.asInstanceOf[Int]
      }): js.Function1[js.Dynamic, Unit],
    )
    js.Object.defineProperties(
      fakeSelection.asInstanceOf[js.Object],
      js.Dictionary(
        "anchorNode" -> js.Dynamic.literal(get = (() => anchorNode): js.Function0[dom.raw.Node]),
        "anchorOffset" -> js.Dynamic.literal(get = (() => anchorOffset): js.Function0[Int]),
        "focusNode" -> js.Dynamic.literal(get = (() => focusNode): js.Function0[dom.raw.Node]),
        "focusOffset" -> js.Dynamic.literal(get = (() => focusOffset): js.Function0[Int]),
      ),
    )

    def createFakeRange(): js.Dynamic = {
      var startContainer: dom.raw.Node = null
      var startOffset: Int = 0
      var endContainer: dom.raw.Node = null
      var endOffset: Int = 0

      def textBeforeEnd(root: dom.raw.Node, target: dom.raw.Node, targetOff: Int): String = {
        val sb = new StringBuilder
        var reached = false
        def walk(node: dom.raw.Node): Unit = {
          if (!reached) {
            if (node == target) {
              if (node.nodeType == dom.raw.Node.TEXT_NODE) {
                val text = Option(node.nodeValue).getOrElse("")
                sb.append(text.substring(0, Math.min(targetOff, text.length)))
              } else {
                val kids = DomNodeUtils.children(node)
                for (i <- 0 until Math.min(targetOff, kids.length)) {
                  sb.append(Option(kids(i).textContent).getOrElse(""))
                }
              }
              reached = true
            } else if (node.nodeType == dom.raw.Node.TEXT_NODE) {
              sb.append(Option(node.nodeValue).getOrElse(""))
            } else {
              for (child <- DomNodeUtils.children(node)) {
                walk(child)
              }
            }
          }
        }
        walk(root)
        sb.toString
      }

      val range = js.Dynamic.literal(
        selectNodeContents = ((node: dom.raw.Node) => {
          startContainer = node
          startOffset = 0
          endContainer = node
          endOffset = node.childNodes.length
        }): js.Function1[dom.raw.Node, Unit],
        setStart = (
            (
                node: dom.raw.Node,
                offset: Int,
            ) => {
              startContainer = node
              startOffset = offset
            },
        ): js.Function2[dom.raw.Node, Int, Unit],
        setEnd = (
            (
                node: dom.raw.Node,
                offset: Int,
            ) => {
              endContainer = node
              endOffset = offset
            },
        ): js.Function2[dom.raw.Node, Int, Unit],
        toString = (() => {
          if (startContainer != null && endContainer != null) {
            textBeforeEnd(startContainer, endContainer, endOffset)
          } else {
            ""
          }
        }): js.Function0[String],
      )
      js.Object.defineProperties(
        range.asInstanceOf[js.Object],
        js.Dictionary(
          "startContainer" -> js.Dynamic.literal(get = (() => startContainer): js.Function0[dom.raw.Node]),
          "startOffset" -> js.Dynamic.literal(get = (() => startOffset): js.Function0[Int]),
          "endContainer" -> js.Dynamic.literal(get = (() => endContainer): js.Function0[dom.raw.Node]),
          "endOffset" -> js.Dynamic.literal(get = (() => endOffset): js.Function0[Int]),
        ),
      )
      range
    }

    val fakeStorageMap = mutable.Map[String, String]()
    val fakeLocalStorage = js.Dynamic.literal(
      getItem = ((k: String) => fakeStorageMap.getOrElse(k, null)): js.Function1[String, String],
      setItem =
        ((k: String, v: String) => fakeStorageMap.put(k, v): Unit): js.Function2[String, String, Unit],
      removeItem = ((k: String) => fakeStorageMap.remove(k): Unit): js.Function1[String, Unit],
    )

    winDyn.getSelection = (() => fakeSelection): js.Function0[js.Dynamic]
    docDyn.createRange = (() => createFakeRange()): js.Function0[js.Dynamic]
    if (js.isUndefined(origLocalStorage) || origLocalStorage == null) {
      winDyn.localStorage = fakeLocalStorage
    }

    val container = dom.document.createElement("div")
    dom.document.body.appendChild(container)
    try {
      editor(documentStore).renderIntoDOM(container)
      body(new MountedEditorHarness(container, documentStore, setSelectionState))
    } finally {
      ReactDOM.unmountComponentAtNode(container)
      dom.document.body.removeChild(container)
      winDyn.getSelection = origGetSelection
      docDyn.createRange = origCreateRange
      winDyn.localStorage = origLocalStorage
    }
  }

  private def italic(string: String): TextWithMarkup = textWithMarkup(string, Formatting(italic = true))

  private def removeFormattingWhitespace(s: String): String = {
    s.split('\n').map(_.trim).mkString("")
  }

  private class Module extends app.common.testing.TestModule {
    val desktopTaskEditor = new DesktopTaskEditor
  }
}
