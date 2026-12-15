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
import japgolly.scalajs.react.ReactDOMServer
import org.scalajs.dom
import utest._

import scala.collection.immutable.Seq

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
  }

  private def italic(string: String): TextWithMarkup = textWithMarkup(string, Formatting(italic = true))

  private def removeFormattingWhitespace(s: String): String = {
    s.split('\n').map(_.trim).mkString("")
  }

  private class Module extends app.common.testing.TestModule {
    val desktopTaskEditor = new DesktopTaskEditor
  }
}
