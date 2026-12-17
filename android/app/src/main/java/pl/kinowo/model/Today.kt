package pl.kinowo.model

import java.time.Clock
import java.time.LocalDate

/** The calendar date on [this] clock in its zone: the clock read once, the date a value. */
fun Clock.today(): LocalDate = instant().atZone(zone).toLocalDate()
