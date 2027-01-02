import Foundation

/// Formats a `DayShowings.date` (`YYYY-MM-DD`) into the long weekday + day +
/// month label the web renders for the same date (`DateFormatter.format` in
/// `web/src/main/scala/controllers/DateFormatter.scala`), e.g.
/// "Czwartek 4 czerwca" / "Thursday 4 June" — in the CALLER'S locale, never
/// baked server-side.
///
/// `DayShowings.label` used to be shown directly, but it's rendered ONCE by
/// the server in the deployment's fixed default language and never changes
/// when the visitor picks a different in-app language (`LanguageSelection`,
/// independent of the deployment/country) — the weekday/month text stayed
/// stuck in the old language after a switch while every other string on
/// screen followed the pick. Deriving it here, from the raw `date`, in
/// whatever `Locale` the caller passes (typically `@Environment(\.locale)`,
/// which `KinowoApp` keeps in step with the pick) fixes that the same way
/// the web's client-side `formatDateLabel` (`js/shared/dates.js`) does.
enum DateLabel {
    private static let polishDays = [
        "poniedziałek", "wtorek", "środa", "czwartek", "piątek", "sobota", "niedziela",
    ]
    private static let polishMonths = [
        "", "stycznia", "lutego", "marca", "kwietnia", "maja", "czerwca",
        "lipca", "sierpnia", "września", "października", "listopada", "grudnia",
    ]

    private static let isoCalendar: Calendar = {
        var calendar = Calendar(identifier: .gregorian)
        calendar.timeZone = .gmt
        return calendar
    }()

    /// The calendar year `now` falls in, as `format` reads it.
    static func year(of now: Date) -> Int { isoCalendar.component(.year, from: now) }

    /// `isoDate` is `YYYY-MM-DD`; the year is spelled out unless it is `currentYear`. Returns `isoDate` itself if it doesn't parse
    /// or names a day that doesn't exist (defensive only — every `date` this
    /// app decodes comes from the API's own ISO-formatted field).
    static func format(isoDate: String, locale: Locale, currentYear: Int) -> String {
        let parts = isoDate.split(separator: "-").compactMap { Int($0) }
        guard parts.count == 3 else { return isoDate }
        let (year, month, day) = (parts[0], parts[1], parts[2])
        // `Calendar` rolls an out-of-range month/day over (month 13 → next
        // January) rather than failing, so round-trip it: only a date whose
        // components survive unchanged is real — and month-indexes safely.
        guard let date = isoCalendar.date(from: DateComponents(year: year, month: month, day: day)),
              isoCalendar.dateComponents([.year, .month, .day], from: date) == DateComponents(year: year, month: month, day: day)
        else { return isoDate }

        let yearSuffix  = year == currentYear ? "" : " \(year)"

        // `locale.language.languageCode` isn't available on Linux's
        // swift-corelibs-foundation — KinowoCore's `swift test` runs there in
        // CI's mobile-local-server job (Apple-only Foundation APIs compile
        // fine on local macOS `swift test`/`xcodebuild` but fail there; see
        // the Linux-Foundation-gap memory). Every `Locale` this app ever
        // builds is a bare 2-letter code (`LanguageSelection.supported`:
        // "pl"/"en"/"de"/"es"), so a plain prefix is both portable and
        // sufficient — no platform-specific API needed at all.
        let languageCode = locale.identifier.prefix(2).lowercased()
        let dayName: String
        let monthName: String
        if languageCode == "pl" {
            // Sunday=1…Saturday=7 → Monday-first index into `polishDays`.
            let mondayFirstIndex = (isoCalendar.component(.weekday, from: date) + 5) % 7
            dayName   = polishDays[mondayFirstIndex].capitalized
            monthName = polishMonths[month]
        } else {
            let formatter = Foundation.DateFormatter()
            formatter.locale = locale
            dayName   = formatter.weekdaySymbols[isoCalendar.component(.weekday, from: date) - 1].capitalized
            monthName = formatter.monthSymbols[month - 1]
        }
        return "\(dayName) \(day) \(monthName)\(yearSuffix)"
    }
}
