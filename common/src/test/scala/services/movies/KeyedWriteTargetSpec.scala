package services.movies

import models.{MovieRecord, StoredMovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer

class KeyedWriteTargetSpec extends AnyFlatSpec with Matchers {

  private val row = StoredMovieRecord.synthesised("Foo", Some(2024), MovieRecord(), titleNormalizer)

  "a write by key" should "keep the id of the row already under the key" in {
    KeyedWriteTarget.of(tools.ReadOutcome.Answered(row)) shouldBe KeyedWriteTarget.Existing(row.id)
  }

  it should "create the row when the key is absent" in {
    KeyedWriteTarget.of(tools.ReadOutcome.none("no row under the key")) shouldBe KeyedWriteTarget.Create
  }

  it should "write nothing when the read failed, a failed read being no absence" in {
    KeyedWriteTarget.of(tools.ReadOutcome.fromFailure(new RuntimeException("mongo down"))) shouldBe KeyedWriteTarget.Unreadable
  }
}
