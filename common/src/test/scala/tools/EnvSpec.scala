package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/**
 * `Env` resolves an installed admin override first, then its static source.
 * Most cases drive an instance over a fixed map ([[Env.of]]); the process
 * source's precedence (env var → system property → `.env.local`) is driven through
 * [[Env.layered]] over maps and a temp vars file — [[Env.fromProcess]] is that same
 * precedence bound to the real process, which a spec must not mutate.
 */
class EnvSpec extends AnyFlatSpec with Matchers {

  "Env.positiveInt" should "use the default when unset" in {
    thePoint {
      Env.of().positiveInt("KINOWO_TEST_UNSET_INT", 8) shouldBe 8
    }
  }

  it should "parse a positive value" in {
    thePoint {
      Env.of("KINOWO_TEST_INT" -> "3").positiveInt("KINOWO_TEST_INT", 8) shouldBe 3
    }
  }

  it should "fall back to the default for non-positive or unparseable values" in {
    thePoint {
      Env.of("KINOWO_TEST_INT" -> "0").positiveInt("KINOWO_TEST_INT", 8)   shouldBe 8
      Env.of("KINOWO_TEST_INT" -> "-4").positiveInt("KINOWO_TEST_INT", 8)  shouldBe 8
      Env.of("KINOWO_TEST_INT" -> "abc").positiveInt("KINOWO_TEST_INT", 8) shouldBe 8
    }
  }

  "Env.flag" should "be off when unset, so a switch nobody set stays off" in {
    thePoint {
      Env.of().flag("KINOWO_TEST_UNSET_FLAG") shouldBe false
    }
  }

  // Both spellings, because both are what a deployment surface produces: whoever
  // sets a Fly secret or a Kubernetes env value writes whichever of the two they
  // think in, and neither should be a silent no-op.
  it should "accept either spelling of on" in {
    thePoint {
      Env.of("KINOWO_TEST_FLAG" -> "true").flag("KINOWO_TEST_FLAG") shouldBe true
      Env.of("KINOWO_TEST_FLAG" -> "1").flag("KINOWO_TEST_FLAG")    shouldBe true
    }
  }

  it should "treat anything else as off rather than as set" in {
    thePoint {
      Env.of("KINOWO_TEST_FLAG" -> "false").flag("KINOWO_TEST_FLAG") shouldBe false
      Env.of("KINOWO_TEST_FLAG" -> "yes").flag("KINOWO_TEST_FLAG")   shouldBe false
      Env.of("KINOWO_TEST_FLAG" -> "0").flag("KINOWO_TEST_FLAG")     shouldBe false
    }
  }

  "Env.positiveLong" should "use the default when unset" in {
    thePoint {
      Env.of().positiveLong("KINOWO_TEST_UNSET_LONG", 300L) shouldBe 300L
    }
  }

  it should "parse a positive value and reject non-positive / unparseable ones" in {
    thePoint {
      Env.of("KINOWO_TEST_LONG" -> "30").positiveLong("KINOWO_TEST_LONG", 300L)  shouldBe 30L
      Env.of("KINOWO_TEST_LONG" -> "0").positiveLong("KINOWO_TEST_LONG", 300L)   shouldBe 300L
      Env.of("KINOWO_TEST_LONG" -> "xyz").positiveLong("KINOWO_TEST_LONG", 300L) shouldBe 300L
    }
  }

  it should "treat an empty static value as unset" in {
    thePoint {
      Env.of("KINOWO_TEST_EMPTY" -> "").get("KINOWO_TEST_EMPTY") shouldBe None
    }
  }

  // ── admin override source ─────────────────────────────────────────────────────
  // Installed by EnvConfigService; wins over the static source so an admin flip
  // takes effect, and is read live (so a per-use read changes mid-flight).
  "An installed override" should "win over the static value and apply live" in {
    val env = Env.of("KINOWO_TEST_OVR" -> "5")
    env.positiveInt("KINOWO_TEST_OVR", 1) shouldBe 5            // no override yet
    env.installOverrides(Map("KINOWO_TEST_OVR" -> "9").get)
    env.positiveInt("KINOWO_TEST_OVR", 1) shouldBe 9            // override wins over the static value
    env.installOverrides(_ => None)
    thePoint {
      env.positiveInt("KINOWO_TEST_OVR", 1) shouldBe 5            // removed → back to the static value
    }
  }

  it should "fall back to the default when the override value is non-positive" in {
    val env = Env.of()
    env.installOverrides(Map("KINOWO_TEST_OVR2" -> "-3").get)
    thePoint {
      env.positiveInt("KINOWO_TEST_OVR2", 7) shouldBe 7
    }
  }

  // The reason Env is an instance: an override installed into one process's (or
  // one spec's) Env must not leak into another's.
  it should "reach only the instance it was installed into" in {
    val flipped = Env.of("KINOWO_TEST_ISO" -> "2")
    val other   = Env.of("KINOWO_TEST_ISO" -> "2")
    flipped.installOverrides(Map("KINOWO_TEST_ISO" -> "8").get)
    thePoint {
      flipped.positiveInt("KINOWO_TEST_ISO", 1) shouldBe 8
      other.positiveInt("KINOWO_TEST_ISO", 1)   shouldBe 2
    }
  }

  "currentValue" should "report the post-override value the process is using" in {
    val env = Env.of("KINOWO_TEST_CUR" -> "2")
    env.currentValue("KINOWO_TEST_UNSET_NONE") shouldBe None
    env.currentValue("KINOWO_TEST_CUR") shouldBe Some("2")
    env.installOverrides(Map("KINOWO_TEST_CUR" -> "4").get)
    thePoint {
      env.currentValue("KINOWO_TEST_CUR") shouldBe Some("4")
    }
  }

  "Reading a knob" should "self-register its key, kind and default" in {
    val env = Env.of()
    env.positiveLong("KINOWO_TEST_REG", 42L)
    val knob = env.knobs.find(_.key == "KINOWO_TEST_REG")
    thePoint {
      knob.map(_.kind)        shouldBe Some(Env.Kind.Long)
      knob.flatMap(_.default) shouldBe Some("42")
    }
  }

  it should "register into the reading instance only" in {
    val reader = Env.of()
    val other  = Env.of()
    reader.positiveInt("KINOWO_TEST_REG_ISO", 1)
    thePoint {
      reader.knobs.map(_.key) should contain("KINOWO_TEST_REG_ISO")
      other.knobs shouldBe empty
    }
  }

  // ── process source ────────────────────────────────────────────────────────────
  // `Env.fromProcess` is `Env.layered` bound to System.getenv / System.getProperty, so
  // the precedence is proven over maps here — never by setting a real system property,
  // which every suite sharing this JVM would see.
  private def layered(environment: Map[String, String], properties: Map[String, String]): Env =
    Env.layered(environment.get, properties.get)

  "Env.layered" should "let an environment variable win over a system property" in {
    thePoint {
      layered(Map("KINOWO_TEST_PROC" -> "env"), Map("KINOWO_TEST_PROC" -> "prop")).get("KINOWO_TEST_PROC") shouldBe Some("env")
    }
  }

  it should "fall through to the system property when the environment lacks the key" in {
    thePoint {
      layered(Map.empty, Map("KINOWO_TEST_PROC" -> "prop")).get("KINOWO_TEST_PROC") shouldBe Some("prop")
    }
  }

  it should "treat an empty environment value as unset, so the system property answers" in {
    thePoint {
      layered(Map("KINOWO_TEST_PROC" -> ""), Map("KINOWO_TEST_PROC" -> "prop")).get("KINOWO_TEST_PROC") shouldBe Some("prop")
    }
  }

  it should "answer None when neither process source has the key" in {
    thePoint {
      layered(Map.empty, Map.empty).get("KINOWO_TEST_MISSING") shouldBe None
    }
  }
}
