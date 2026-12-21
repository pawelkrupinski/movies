package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * THE iOS SOURCES BUILD ON THE CI RUNNERS' OLDER XCODE. CI's `latest-stable` Xcode is 26.6 (the iOS 26.5 SDK, Swift
 * 6.3), the laptop's 27. A symbol only the iOS 27 SDK declares compiles here and fails there, so each use sits under
 * `#if compiler(>=6.4)`, the Swift of the Xcode 27 SDKs (`FoldableScreen.swift`'s header; its `#available` decides at
 * run time, this at build time). iOS #580 found the app's uses; Order independence #154 found the UI tests' three
 * `XCUIDevice.shared.hinge` reads (`TEST BUILD FAILED`, exit 65), now one guarded read in `Foldable.swift`. The laptop
 * has no Xcode 26, so this source rule is the test that reaches it; a new iOS 27 symbol joins `Symbols`.
 */
class IosNewSdkSymbolsSpec extends AnyFlatSpec with Matchers {

  /** The iOS 27 SDK's symbols the sources use: the foldable's hinge and its strip, the toolbar's vertical behaviour. */
  private val Symbols = """\.hinge\b|\bUIHingeInteraction\b|\btoolbarVerticalBehavior\b|\breservedRegions\b""".r

  private def unguarded(source: String): Seq[Int] = SwiftBranches.linesOutside(source, "compiler(>=6.4)", Symbols)

  "the rule" should "tell a compiler(>=6.4) branch from the older compiler's" in {
    unguarded(
      """let a = XCUIDevice.shared.hinge != nil
        |#if compiler(>=6.4)
        |if #available(iOS 27.1, *) { view.addInteraction(UIHingeInteraction { _, update in _ = update.hinge }) }
        |#else
        |let b = view.reservedRegions(kind: .occlusion)
        |#endif
        |// XCUIDevice.shared.hinge in a comment
        |content.toolbarVerticalBehavior(.disabled)
        |""".stripMargin) shouldBe Seq(1, 5, 8)
  }

  "ios" should "name an iOS 27 SDK symbol only under #if compiler(>=6.4)" in {
    val sources = SwiftBranches.sources(new java.io.File("ios"))
    sources should not be empty
    val offenders = sources.flatMap(f => unguarded(RepoFile.read(f.getPath)).map(n => s"${f.getPath}:$n"))
    withClue("an iOS 27 SDK symbol outside #if compiler(>=6.4) does not compile on CI's Xcode 26: ") {
      offenders shouldBe empty
    }
  }
}
