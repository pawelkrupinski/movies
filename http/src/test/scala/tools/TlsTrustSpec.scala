package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.security.MessageDigest
import java.security.cert.{CertificateFactory, X509Certificate}
import scala.util.Using
import ratchets.testsupport.ThePoint.thePoint

class TlsTrustSpec extends AnyFlatSpec with Matchers {

  // The published SHA-256 fingerprint of Certum Trusted Root CA. Asserting it
  // proves the EXACT right root is bundled (not some other cert that happens to
  // parse), independent of whatever the running JDK's cacerts contains.
  private val CertumRootSha256 =
    "FE7696573855773E37A95E7AD4D9CC96C30157C15D31765BA9B15704E1AE78FD"

  // SHA-256 of the `home pl DV TLS G2 R35 CA` intermediate — artmuseum.pl's leaf
  // issuer, bundled so its broken chain validates without an AIA network fetch.
  private val HomePlIntermediateSha256 =
    "CA1A6E0BC3B1C2ED099D42D7030577578D13F63B4B9680A6BAA274DF17C9DE58"

  // Published SHA-256 of Certum EC-384 CA — the ECC Certum root the JDK also
  // omits, that nazwa.pl's `nazwaSSL DV TLS G2 E29 CA` sub-CA chains to (Kryterium
  // Koszalin, Kozienice, Świt Zwoleń, Chemik/Twierdza). Pins the exact root.
  private val CertumEc384Sha256 =
    "6B328085625318AA50D173C98D8BDA09D57E27413D114CF787A0F5D06C030CF6"

  // SHA-256 of the `Certum OV TLS G2 R39 CA` intermediate — ec1lodz.pl's leaf
  // issuer (Kino NCKF EC1). That host ships ONLY its leaf, so without this cert
  // the path builder has nothing to bridge leaf -> Certum Trusted Root CA with.
  private val CertumOvR39IntermediateSha256 =
    "F54CE21EA0F79548F1201A619049CA15F065E49A69F26FB9CF1282C7EECF9C4C"

  // Published SHA-256 of Certum TLS RSA Root CA (2023) — a THIRD Certum root the
  // JDK omits. cyber_Folks' `cyber_Folks DV TLS G3 R31 CA` sub-CA (issued
  // 2026-09-16) chains to it, so every cyber_Folks-hosted venue that renews onto
  // that sub-CA fails PKIX; the first was kinoikar.mok-jar.pl (Kino Ikar), 2026-11-12.
  private val CertumTlsRsaRootSha256 =
    "ED12A6E9289239D66CA1D244CE90C623AC305AD05602DA352BCFC5FEF2C4458D"

  // SHA-256 of each expired leaf pinned per case 5 of the class doc, by the
  // host it was captured from. Asserting it proves the exact right cert is
  // bundled, not some other cert that happens to parse.
  private val PinnedExpiredLeafSha256 = Seq(
    "kinoroma.zabrze.pl" -> "E004E5D26B31632D71D4A19E9C9F8691584B82F565E4D74C53D615262EB2F565",  // notAfter 2026-09-14
    "miastoilawa.pl"     -> "EB80A76A953F52665E3F38900ECBBA75AB148466F0428DE0F3F2E2C2E12FDCA8",  // notAfter 2026-09-26
    "bilety.kinoszczytno.pl" -> "FBD6D23C934A9531BED8A6C104E33116F0142C23220D508B412F72DDBC859741",  // notAfter 2026-11-05
  )

  private def pinnedLeafFor(host: String) =
    TlsTrust.pinnedExpiredLeafs.find(_.getSubjectX500Principal.getName.contains(host))
      .getOrElse(fail(s"$host expired leaf not pinned"))

  private def sha256(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map("%02X".format(_)).mkString

  private def bySubject(fragment: String) =
    TlsTrust.bundledCerts.find(_.getSubjectX500Principal.getName.contains(fragment))

  "TlsTrust" should "bundle the Certum Trusted Root CA the JDK omits" in {
    val c = bySubject("Certum Trusted Root CA")
      .getOrElse(fail("Certum root not bundled"))
    sha256(c.getEncoded) shouldBe CertumRootSha256
  }

  it should "bundle the home.pl intermediate so artmuseum.pl's broken chain needs no AIA fetch" in {
    val root = bySubject("Certum Trusted Root CA")
      .getOrElse(fail("Certum root not bundled"))
    val intermediate = bySubject("home pl DV TLS G2 R35 CA")
      .getOrElse(fail("home.pl intermediate not bundled"))

    sha256(intermediate.getEncoded) shouldBe HomePlIntermediateSha256
    // The load-bearing property: the bundled intermediate is signed by the
    // bundled root, so leaf -> intermediate -> root is a complete OFFLINE path.
    // verify() throws on a bad signature; passing proves the chain link holds.
    noException should be thrownBy intermediate.verify(root.getPublicKey)
  }

  it should "bundle the Certum OV R39 intermediate so ec1lodz.pl's leaf-only chain needs no AIA fetch" in {
    val root = bySubject("Certum Trusted Root CA")
      .getOrElse(fail("Certum root not bundled"))
    val intermediate = bySubject("Certum OV TLS G2 R39 CA")
      .getOrElse(fail("Certum OV R39 intermediate not bundled"))

    sha256(intermediate.getEncoded) shouldBe CertumOvR39IntermediateSha256
    // Same load-bearing property as the home.pl case: the bundled intermediate
    // is signed by the bundled root, so leaf -> intermediate -> root is a
    // complete OFFLINE path and no per-handshake AIA fetch is needed.
    noException should be thrownBy intermediate.verify(root.getPublicKey)
  }

  it should "bundle the Certum EC-384 CA root so the nazwa.pl ticketing hosts validate" in {
    val c = bySubject("Certum EC-384 CA")
      .getOrElse(fail("Certum EC-384 CA not bundled"))
    sha256(c.getEncoded) shouldBe CertumEc384Sha256
    // It's a self-signed root: it verifies under its own public key. Proves we
    // bundled the genuine anchor, not an intermediate masquerading as one.
    noException should be thrownBy c.verify(c.getPublicKey)
  }

  it should "bundle the Certum TLS RSA Root CA so cyber_Folks' G3 R31 sub-CA validates" in {
    val root = bySubject("Certum TLS RSA Root CA")
      .getOrElse(fail("Certum TLS RSA Root CA not bundled"))
    sha256(root.getEncoded) shouldBe CertumTlsRsaRootSha256
    noException should be thrownBy root.verify(root.getPublicKey)
    // The intermediate kinoikar.mok-jar.pl serves (captured 2026-11-14) is signed
    // by this root, so its complete leaf+intermediate chain now closes on an anchor.
    val intermediate = Using.resource(getClass.getResourceAsStream("/certs/cyber-folks-dv-tls-g3-r31-ca.pem")) { in =>
      CertificateFactory.getInstance("X.509").generateCertificate(in).asInstanceOf[X509Certificate]
    }
    noException should be thrownBy intermediate.verify(root.getPublicKey)
  }

  it should "expose a trust manager that accepts the Certum root AND keeps the JDK defaults" in {
    val accepted = TlsTrust.augmentedTrustManager.getAcceptedIssuers.toSeq
    val subjects = accepted.map(_.getSubjectX500Principal.getName)
    subjects.exists(_.contains("Certum Trusted Root CA")) shouldBe true
    // Still the full default store underneath, not a replacement of it.
    subjects.size should be > 50
  }

  for (host, fingerprint) <- PinnedExpiredLeafSha256 do
    it should s"pin $host's exact expired leaf" in {
      val leaf = pinnedLeafFor(host)
      sha256(leaf.getEncoded) shouldBe fingerprint
      // Documents WHY the pin exists: this cert really is expired, not a stale fixture.
      leaf.getNotAfter.before(new java.util.Date()) shouldBe true
    }

  "matchesPinnedLeaf" should "match a chain whose leaf is byte-identical to a pinned cert" in {
    val pinned = TlsTrust.pinnedExpiredLeafs
    val leaf = pinned.headOption.getOrElse(fail("no pinned leaves loaded"))
    TlsTrust.matchesPinnedLeaf(Array(leaf), pinned) shouldBe true
  }

  it should "reject a chain whose leaf isn't one of the pinned certs" in {
    val unrelated = bySubject("Certum Trusted Root CA").getOrElse(fail("Certum root not bundled"))
    TlsTrust.matchesPinnedLeaf(Array(unrelated), TlsTrust.pinnedExpiredLeafs) shouldBe false
  }

  it should "reject an empty chain" in {
    TlsTrust.matchesPinnedLeaf(Array.empty, TlsTrust.pinnedExpiredLeafs) shouldBe false
  }

  for (host, _) <- PinnedExpiredLeafSha256 do
    "TlsTrust's trust manager" should s"accept $host's pinned expired leaf despite it being past notAfter" in {
      // Fails before the pin: the default JDK trust manager throws
      // CertificateExpiredException on this exact chain. Passes via the
      // byte-exact pin, bypassing only that one certificate's expiry.
      noException should be thrownBy TlsTrust.augmentedTrustManager.checkServerTrusted(Array(pinnedLeafFor(host)), "RSA")
    }

  "loadCerts" should "skip a resource the classpath lacks" in {
    // An ERROR line the services' error alerts count: the trust store silently lacks a certificate a venue's TLS needs.
    var loaded = Seq.empty[java.security.cert.X509Certificate]
    val logged = ClassLog.of(TlsTrust.getClass).addedBy("no-such-cert-for-the-load-spec") {
      loaded = TlsTrust.loadCerts(Seq("/certs/no-such-cert-for-the-load-spec.pem"))
    }
    loaded shouldBe empty
    logged shouldBe List("error" -> "TlsTrust: bundled cert resource not found: /certs/no-such-cert-for-the-load-spec.pem")
  }

  "contextOrDefault" should "hand back the platform default when the build failed" in {
    var context: javax.net.ssl.SSLContext = null
    val logged = ClassLog.of(TlsTrust.getClass).addedBy("the build broke") {
      context = TlsTrust.contextOrDefault(scala.util.Failure(new IllegalStateException("the build broke")))
    }
    context should be theSameInstanceAs javax.net.ssl.SSLContext.getDefault
    logged shouldBe List("error" -> "TlsTrust: falling back to default SSLContext (the build broke)")
  }

  it should "hand back what was built" in {
    val built = javax.net.ssl.SSLContext.getInstance("TLS")
    TlsTrust.contextOrDefault(scala.util.Success(built)) should be theSameInstanceAs built
  }

  "x509Of" should "refuse a factory that offers no X509TrustManager" in {
    the[IllegalStateException] thrownBy TlsTrust.x509Of(Array.empty[javax.net.ssl.TrustManager]) should
      have message "no X509TrustManager from default factory"
  }

  "the augmented trust manager" should "hold every bundled root as an anchor, each under an alias of its own" in {
    val issuers = TlsTrust.augmentedTrustManager.getAcceptedIssuers.map(c => sha256(c.getEncoded)).toSet
    TlsTrust.bundledCerts.map(c => sha256(c.getEncoded)).foreach(fingerprint => issuers should contain (fingerprint))
  }

  "compositeTrustManager" should "judge a client chain as the platform does: an empty one is no chain" in {
    an[IllegalArgumentException] should be thrownBy TlsTrust.compositeTrustManager(Nil, Nil).checkClientTrusted(Array.empty[X509Certificate], "RSA")
  }

  "compositeTrustManager" should "refuse an expired leaf it has no pinned copy of, with or without extra roots" in {
    val expired = Array(pinnedLeafFor("kinoroma.zabrze.pl"))
    a[java.security.cert.CertificateException] should be thrownBy TlsTrust.compositeTrustManager(Nil, Nil).checkServerTrusted(expired, "RSA")
    thePoint {
      a[java.security.cert.CertificateException] should be thrownBy
        TlsTrust.compositeTrustManager(TlsTrust.bundledCerts, Nil).checkServerTrusted(expired, "RSA")
    }
  }

  "compositeTrustManager" should "build with no extra roots, no pinned leaves, or both, trusting what the platform does" in {
    val platform = TlsTrust.compositeTrustManager(Nil, Nil).getAcceptedIssuers
    platform should not be empty
    TlsTrust.compositeTrustManager(Nil, TlsTrust.pinnedExpiredLeafs).getAcceptedIssuers.length shouldBe platform.length
    TlsTrust.compositeTrustManager(TlsTrust.bundledCerts, Nil).getAcceptedIssuers.length shouldBe platform.length + TlsTrust.bundledCerts.length
  }
}
