package services.titles.billing

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.titles.billing.Credits.AuthorCredit

class CreditsSpec extends AnyFlatSpec with Matchers {

  "bracketedName" should "read two to four capitalised words a closing bracket holds" in {
    Credits.bracketedName("ES (ULRICH SCHAMONI)") shouldBe Some("ULRICH SCHAMONI")
    Credits.bracketedName("Film (Wim Wenders)") shouldBe Some("Wim Wenders")
    Credits.bracketedName("Film (Jean-Luc Godard)") shouldBe Some("Jean-Luc Godard")
    Credits.bracketedName("Film (Ang Lee Wong Kar)") shouldBe Some("Ang Lee Wong Kar")
    Credits.bracketedName("  Film ( Wim Wenders )  ") shouldBe Some("Wim Wenders")
    Credits.bracketedName("Film (Patrick O'Brien)") shouldBe Some("Patrick O'Brien")
    Credits.bracketedName("Film (Patrick O’Brien)") shouldBe Some("Patrick O’Brien")
    Credits.bracketedName("Film (J. Smith)") shouldBe Some("J. Smith")
    Credits.bracketedName("Film (Éric Rohmer)") shouldBe Some("Éric Rohmer")
  }

  it should "accept a name's lower-case particles" in {
    Credits.bracketedName("Film (Wim van der Wenders)") shouldBe Some("Wim van der Wenders")
    Credits.bracketedName("Film (Manoel de Oliveira)") shouldBe Some("Manoel de Oliveira")
    Seq("van", "von", "der", "den", "de", "di", "da", "del", "della", "du", "le", "la", "ten", "ter", "zu", "y", "al", "bin").foreach { particle =>
      Credits.bracketedName(s"Film (Anna $particle Berg)") shouldBe Some(s"Anna $particle Berg")
    }
    Credits.bracketedName("Film (Anna of Berg)") shouldBe None
  }

  it should "refuse a bracket of one word, five words, a number, a note, an event, an edition or a format" in {
    Credits.bracketedName("Film (OmU)") shouldBe None
    Credits.bracketedName("Film (Wenders)") shouldBe None
    Credits.bracketedName("Film (Anna Berg Cruz Diaz Lopez)") shouldBe None
    Credits.bracketedName("Film (1966)") shouldBe None
    Credits.bracketedName("Film (Anna 2)") shouldBe None
    Credits.bracketedName("Film (Live Score)") shouldBe None
    Credits.bracketedName("Film (mit Untertiteln)") shouldBe None
    Credits.bracketedName("Film (With Subtitles)") shouldBe None
    Credits.bracketedName("Film (Anna Anniversary)") shouldBe None
    Credits.bracketedName("Film (Director's Cut)") shouldBe None
    Credits.bracketedName("Film (Anna 3D)") shouldBe None
    Credits.bracketedName("Film (anna berg)") shouldBe None
    Credits.bracketedName("Film (Anna berg)") shouldBe None
  }

  it should "need a title before the bracket, and the bracket closing it" in {
    Credits.bracketedName("(Wim Wenders)") shouldBe None
    Credits.bracketedName("1234 (Wim Wenders)") shouldBe None
    Credits.bracketedName("Film (Wim Wenders) extra") shouldBe None
    Credits.bracketedName("") shouldBe None
  }

  "billsOnlyAName" should "say yes for two to four capitalised words and nothing else" in {
    Credits.billsOnlyAName("Helmut Schleich") shouldBe true
    Credits.billsOnlyAName("  Patrick Monahan ") shouldBe true
    Credits.billsOnlyAName("Ang Lee Wong Kar") shouldBe true
    Credits.billsOnlyAName("Wim van der Wenders") shouldBe true
    Credits.billsOnlyAName("Jean-Luc Godard") shouldBe true
    Credits.billsOnlyAName("J. Smith") shouldBe true
    Credits.billsOnlyAName("Anna Berg Cruz Diaz Lopez") shouldBe false
    Credits.billsOnlyAName("Helmut") shouldBe false
    Credits.billsOnlyAName("Helmut Schleich 2") shouldBe false
    Credits.billsOnlyAName("Helmut Schleich Live") shouldBe false
    Credits.billsOnlyAName("helmut schleich") shouldBe false
    Credits.billsOnlyAName("Helmut Schleich: Show") shouldBe false
    Credits.billsOnlyAName("Helmut Schleich 3D") shouldBe false
    Credits.billsOnlyAName("") shouldBe false
  }

  "authorCredited" should "read the author an authorship word closing the title credits" in {
    Credits.authorCredited("Fallen Angels by Noël Coward") shouldBe Some(AuthorCredit("Fallen Angels", "Noël Coward"))
    Credits.authorCredited("Die Physiker von Friedrich Dürrenmatt") shouldBe Some(AuthorCredit("Die Physiker", "Friedrich Dürrenmatt"))
    Credits.authorCredited("Wesele autorstwa Stanisława Wyspiańskiego") shouldBe Some(AuthorCredit("Wesele", "Stanisława Wyspiańskiego"))
    Credits.authorCredited("Les Fleurs de Charles Baudelaire") shouldBe Some(AuthorCredit("Les Fleurs", "Charles Baudelaire"))
    Credits.authorCredited("Fallen Angels BY Noël Coward") shouldBe Some(AuthorCredit("Fallen Angels", "Noël Coward"))
    Credits.authorCredited("Play by Ludwig van Beethoven") shouldBe Some(AuthorCredit("Play", "Ludwig van Beethoven"))
    Credits.authorCredited("Play by Ludwig von der Mark") shouldBe Some(AuthorCredit("Play", "Ludwig von der Mark"))
    Credits.authorCredited("Play by Juan de la Cruz") shouldBe Some(AuthorCredit("Play", "Juan de la Cruz"))
    Credits.authorCredited("Play by Anna da Silva") shouldBe Some(AuthorCredit("Play", "Anna da Silva"))
    Credits.authorCredited("Play by Anna del Rio") shouldBe Some(AuthorCredit("Play", "Anna del Rio"))
    Credits.authorCredited("Play by Anna della Rio") shouldBe Some(AuthorCredit("Play", "Anna della Rio"))
    Credits.authorCredited("Play by Anna di Rio") shouldBe Some(AuthorCredit("Play", "Anna di Rio"))
    Credits.authorCredited("Play by Anna du Rio") shouldBe Some(AuthorCredit("Play", "Anna du Rio"))
    Credits.authorCredited("Play by Anna la Rio") shouldBe Some(AuthorCredit("Play", "Anna la Rio"))
    Credits.authorCredited("Play by Anna le Rio") shouldBe Some(AuthorCredit("Play", "Anna le Rio"))
    Credits.authorCredited("Play by Anna von Rio") shouldBe Some(AuthorCredit("Play", "Anna von Rio"))
    Credits.authorCredited("Play by Anna van den Rio") shouldBe Some(AuthorCredit("Play", "Anna van den Rio"))
    Credits.authorCredited("Play by Anna Mary-Ann Rio") shouldBe Some(AuthorCredit("Play", "Anna Mary-Ann Rio"))
    Credits.authorCredited("Play by J. K. Rowling") shouldBe Some(AuthorCredit("Play", "J. K. Rowling"))
  }

  it should "let a closing note follow the name" in {
    Credits.authorCredited("Play by Anna Berg (OmU)") shouldBe Some(AuthorCredit("Play", "Anna Berg"))
    Credits.authorCredited("Play by Anna Berg [live] (OmU)") shouldBe Some(AuthorCredit("Play", "Anna Berg"))
    Credits.authorCredited("Play by Anna Berg   ") shouldBe Some(AuthorCredit("Play", "Anna Berg"))
  }

  it should "credit nobody for one name, a lower-case name or a work-less billing" in {
    Credits.authorCredited("Vertigo by Hitchcock") shouldBe None
    Credits.authorCredited("Play by anna berg") shouldBe None
    Credits.authorCredited("by Anna Berg") shouldBe None
    Credits.authorCredited(" by Anna Berg") shouldBe None
    Credits.authorCredited("Play by Anna Berg and more") shouldBe None
    Credits.authorCredited("Plain title") shouldBe None
    Credits.authorCredited("Playby Anna Berg") shouldBe None
    Credits.authorCredited("") shouldBe None
  }

  it should "find each authorship word anywhere in the title, whatever the word's position" in {
    Credits.authorCredited("a by Anna Berg") shouldBe Some(AuthorCredit("a", "Anna Berg"))
    Credits.authorCredited("a de Anna Berg") shouldBe Some(AuthorCredit("a", "Anna Berg"))
    Credits.authorCredited("a autorstwa Anna Berg") shouldBe Some(AuthorCredit("a", "Anna Berg"))
    Credits.authorCredited("a von Anna Berg") shouldBe Some(AuthorCredit("a", "Anna Berg"))
    Credits.authorCredited("a AUTORSTWA Anna Berg") shouldBe Some(AuthorCredit("a", "Anna Berg"))
    Credits.authorCredited("a bY Anna Berg") shouldBe Some(AuthorCredit("a", "Anna Berg"))
    Credits.authorCredited("Shortest by Jo Li") shouldBe Some(AuthorCredit("Shortest", "Jo Li"))
    Credits.authorCredited("x" * 40 + " by Anna Berg") shouldBe Some(AuthorCredit("x" * 40, "Anna Berg"))
  }

  it should "read an authorship word only as a spaced one, not another blank around it" in {
    Credits.authorCredited("Play\tby Anna Berg") shouldBe None
    Credits.authorCredited("Play by\tAnna Berg") shouldBe None
    Credits.authorCredited("Play by  Anna Berg") shouldBe Some(AuthorCredit("Play", "Anna Berg"))
  }

  it should "not read an authorship word the title's end cuts short" in {
    Credits.authorCredited("Anna Berg by") shouldBe None
    Credits.authorCredited("Anna Berg by ") shouldBe None
    Credits.authorCredited("Anna Berg autorstwa") shouldBe None
    Credits.authorCredited("Anna Berg autorstwa ") shouldBe None
    Credits.authorCredited("Anna Berg de") shouldBe None
  }
}
