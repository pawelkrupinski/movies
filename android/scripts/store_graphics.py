#!/usr/bin/env python3
"""Generate the Play listing's per-language feature graphic (1024×500), and fan the one shared app icon out.

Every locale gets its FEATURE GRAPHIC, and the one APP ICON copied in.

  android/scripts/store-graphics.sh              # every locale
  android/scripts/store-graphics.sh de-DE        # just one

Play keys both assets per LANGUAGE, but only one of them actually differs by
language. The icon is identical everywhere, so it lives ONCE at
android/store/icon/1.png and is copied into each
listings/<locale>/graphics/icon/ at generation time — the copies are gitignored
derivatives, the master is the tracked original. Keeping three byte-identical
icons under version control was the alternative, and they drift.

The feature graphic DOES differ: it carries the brand name and the tagline, both
of which are per-language, plus that locale's own first screenshot — so the
German card shows German UI. The brand comes from the listing itself (title.txt
before the colon), so the card can never disagree with the listing it sits above.

Rendered with headless Chrome rather than an image library: the layout is CSS,
which is far easier to adjust than hand-placed rectangles, and Chrome is already
a dependency of the page tests. CHROME=<path> names another Chrome.

Env (its test): STORE_NAPS=0 skips the render wait's pauses (the wait stays bounded by its count)."""
from __future__ import annotations

import base64
import os
import subprocess
import sys
from string import Template
from typing import Callable, List, Mapping, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
REPO_ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, os.path.join(REPO_ROOT, "scripts", "lib"))
from processes import machine  # noqa: E402
from seams.tool_clock import Clock, SystemClock  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from mobile.store_screenshots_common import COUNTRY, Died, Output, png_size  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402

LISTINGS = os.path.join(REPO_ROOT, "android/app/src/main/play/listings")
# Deliberately OUTSIDE app/src/main/play: gradle-play-publisher validates that
# whole tree and fails the build on any path it does not recognise ("Unknown Play
# resource file"), so the shared master cannot live inside it. android/store/
# mirrors ios/store/ instead.
SHARED_ICON = os.path.join(REPO_ROOT, "android/store/icon/1.png")
DEFAULT_CHROME = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
# Play's exact slot size. Anything else is rejected at upload, so it is checked
# after rendering rather than trusted.
WIDTH, HEIGHT = 1024, 500
# How long Chrome gets to write the card, in one-second pauses.
RENDER_WAIT = 90

# The one-line tagline under the wordmark. NOT short-description.txt: that is the
# store blurb, which in English and German spends its 80 characters listing rating
# sources and reads as a paragraph on a card. These are the same strings the web
# share-cards use — OgCardGenerator.homeTagline — so the card, the OG image and the
# site all say the same thing in each language (store_graphics_test.py holds them to it).
TAGLINES = {
    "pl-PL": "Repertuar kin w Twoim mieście",
    "de-DE": "Kinoprogramm in deiner Stadt",
    "es-ES": "Cartelera de cine en tu ciudad",
}
ENGLISH_TAGLINE = "Cinema listings in your city"

# App palette, straight from ui/theme/Theme.kt so the card matches the product;
# the rating-badge colours too, so the pills are the app's, not an approximation of
# them. RtFresh really is the red one (>=60) — that is the app's mapping.
PALETTE = {
    "BG": "#0B0B12", "CARD": "#1E1E2E", "ELEVATED": "#2A2A3E",
    "IMDB": "#F5C518", "META_GOOD": "#66CC66", "RT_FRESH": "#FA320A",
    "FW_ORANGE": "#FF6C00", "FW_LIGHT": "#FF9C4A",
}

CARD = Template("""<!doctype html><meta charset="utf-8">
<style>
  * { margin:0; padding:0; box-sizing:border-box; }
  html, body { width:${WIDTH}px; height:${HEIGHT}px; overflow:hidden; }
  body {
    background:
      radial-gradient(900px 420px at 78% 50%, rgba(107,171,222,.20), transparent 70%),
      radial-gradient(600px 400px at 8% 20%, rgba(170,212,255,.10), transparent 65%),
      $BG;
    font-family: "Helvetica Neue", Helvetica, Arial, sans-serif;
    color:#fff; display:flex; align-items:center; gap:44px; padding:0 56px;
  }
  .copy { flex:1 1 auto; min-width:0; }
  .row { display:flex; align-items:center; gap:18px; margin-bottom:22px; }
  .icon { width:92px; height:92px; border-radius:21px; box-shadow:0 10px 30px rgba(0,0,0,.55); }
  h1 { font-size:62px; font-weight:700; letter-spacing:-1.5px; line-height:1; }
  /* One line, always. The copy column is ~650px wide and the longest tagline
     ("Repertuar kin w Twoim mieście", 29 chars) sets ~435px at this size, so
     nowrap cannot clip — but keep that headroom in mind before lengthening one. */
  p  { font-size:30px; line-height:1.3; color:rgba(255,255,255,.82); white-space:nowrap; }
  /* The app's LabelValuePill, at card scale: a bold label chip on the source's
     colour, then the value on CardElevated in that same colour. Same 3dp-ish
     corner, same label-Black / value-SemiBold weights. */
  .pills { display:flex; gap:9px; margin-top:30px; align-items:center; }
  .pill { display:flex; border-radius:5px; overflow:hidden; font-size:20px; line-height:1; }
  .pill .l { font-weight:900; padding:8px 9px; }
  .pill .v { font-weight:600; padding:8px 9px; background:$ELEVATED; }
  /* Metacritic is the label-less solid one — just the score on its band colour. */
  .pill.solid { font-weight:900; padding:8px 10px; color:#0B0B12; background:$META_GOOD; }
  .imdb .l { background:$IMDB; color:#000; }   .imdb .v { color:$IMDB; }
  .rt   .l { background:$RT_FRESH; color:#fff; } .rt   .v { color:$RT_FRESH; }
  .fw   .l { background:$FW_ORANGE; color:#fff; } .fw .v { color:$FW_LIGHT; }
  /* The locale's OWN first screenshot: the German card must show German UI. */
  .phone {
    flex:0 0 auto; width:216px; height:396px; border-radius:28px; overflow:hidden;
    border:5px solid $CARD; box-shadow:0 26px 60px rgba(0,0,0,.6);
    transform: rotate(3deg);
  }
  .phone img { width:100%; height:100%; object-fit:cover; object-position:top center; display:block; }
</style>
<div class="copy">
  <div class="row">
    <img class="icon" src="$icon">
    <h1>$brand</h1>
  </div>
  <p>$tagline</p>
  <!-- Real ratings rather than bare source names: this is how a film actually
       reads in the app. Filmweb is a POLISH site and the app only carries it for
       Poland (Country.filmwebEnabled), so the FW pill is Poland's alone — every
       other card would be advertising a rating source that listing never shows. -->
  <div class="pills">
    <span class="pill imdb"><span class="l">IMDb</span><span class="v">7.9</span></span>
    <span class="pill solid">81</span>
    <span class="pill rt"><span class="l">RT</span><span class="v">91%</span></span>
$filmweb
  </div>
</div>
$phone
""")
FILMWEB_PILL = '    <span class="pill fw"><span class="l">FW</span><span class="v">7.4</span></span>'


def brand_from(title: str) -> str:
    """Whatever the listing title says before the colon — "Kinowo" in Poland, "Showtimes" everywhere else (see
    Country.brandName). Deriving it beats a second copy of that rule here."""
    return title.split(":", 1)[0].replace("\n", "")


def feature_html(locale: str, icon: str, shot: str, brand: str) -> str:
    """The card for `locale`: `icon` and `shot` are data URIs, `shot` empty for a card without a phone."""
    return CARD.substitute(PALETTE, WIDTH=WIDTH, HEIGHT=HEIGHT, icon=icon, brand=brand,
                           tagline=TAGLINES.get(locale, ENGLISH_TAGLINE),
                           filmweb=FILMWEB_PILL if locale == "pl-PL" else "",
                           phone=f'<div class="phone"><img src="{shot}"></div>' if shot else "")


def chrome_argv(chrome: str, html: str, out: str, profile: str) -> List[str]:
    return [chrome, "--headless", "--disable-gpu", "--hide-scrollbars", "--no-first-run", "--no-default-browser-check",
            "--disable-extensions", "--force-device-scale-factor=1", f"--window-size={WIDTH},{HEIGHT}",
            f"--user-data-dir={profile}", f"--screenshot={out}", f"file://{html}"]


def png_settled(size: Optional[int], last: Optional[int], ended: bool, parses: bool) -> bool:
    """Whether the card is done: a file that has stopped growing (or whose Chrome has ended) and parses as a PNG."""
    return size is not None and (size == last or ended) and parses


def non_empty(size: int) -> Optional[int]:
    return size if size > 0 else None


def card_size_refusal(locale: str, size: Optional[Tuple[int, int]]) -> str:
    """Why a rendered card is no Play slot ("" when it is the exact size)."""
    width, height = size or ("", "")
    if (width, height) != (WIDTH, HEIGHT):
        return f"{locale} card is {width}×{height}; Play requires exactly {WIDTH}×{HEIGHT}"
    return ""


class Studio:
    """The disk, the processes and the clock the generator touches, one effect a call: it decides, this does."""

    def __init__(self, env: Mapping[str, str], files: Files, runner: Runner, clock: Clock) -> None:
        self.env, self.files, self.runner, self.clock = env, files, runner, clock

    def read_text(self, path: str) -> str:
        return self.files.read_text(path)

    def data_uri(self, png: str) -> str:
        """A base64 data URI for an image, so the HTML is self-contained and Chrome needs no file-access flags."""
        return "data:image/png;base64," + base64.b64encode(self.files.read_bytes(png)).decode("ascii")

    def is_file(self, path: str) -> bool:
        return self.files.is_file(path)

    def is_dir(self, path: str) -> bool:
        return self.files.is_dir(path)

    def is_runnable(self, path: str) -> bool:
        return self.files.is_file(path) and os.access(path, os.X_OK)

    def size(self, path: str) -> Optional[int]:
        """The bytes of the file at `path`; None when it is missing or empty."""
        try:
            return non_empty(self.files.size(path))
        except OSError:
            return None

    def kilobytes(self, path: str) -> int:
        return self.files.size(path) // 1024

    def dimensions(self, path: str) -> Optional[Tuple[int, int]]:
        """The PNG's width and height; None when there is no file or no header yet."""
        return png_size(self.files, path) if self.files.is_file(path) else None

    def place_icon(self, graphics: str) -> None:
        """The one shared icon copied into the locale's graphics (derived, gitignored)."""
        self.files.copy_file(SHARED_ICON, os.path.join(graphics, "icon", "1.png"))

    def write_page(self, html: str) -> str:
        return self.files.temporary_file("feature-", ".html", html)

    def make_parent(self, path: str) -> None:
        self.files.make_directories(os.path.dirname(path))

    def remove(self, path: str) -> None:
        self.files.remove(path, missing_ok=False)

    def fresh_profile(self, out: str) -> str:
        """A new Chrome profile directory, with any stale card at `out` removed."""
        profile = self.files.make_scratch("chrome-profile-")
        self.files.remove(out)
        return profile

    def start_chrome(self, argv: List[str]) -> "subprocess.Popen[bytes]":
        return machine.spawn(argv, machine.Ran(out=machine.QUIET, err=machine.QUIET), stdin=None)

    def has_ended(self, chrome: "subprocess.Popen[bytes]") -> bool:
        return chrome.poll() is not None

    def end_chrome(self, chrome: "subprocess.Popen[bytes]", profile: str) -> None:
        chrome.kill()
        chrome.wait()
        self.files.remove_tree(profile)

    def downscaled_uri(self, source: str) -> Optional[str]:
        """`source` downscaled (the card shows it 236px wide, and a 3MB PNG in the HTML made Chrome crawl) as a data
        URI; None when sips could not."""
        small = self.files.temporary_file("shot-", ".png")
        try:
            made = self.runner.run(Command(["sips", "-Z", "560", source, "--out", small], self.env, log=os.devnull))
            return self.data_uri(small) if made == 0 else None
        finally:
            self.files.remove(small, missing_ok=False)

    def pause(self) -> None:
        self.clock.sleep(nap_seconds(self.env))


class Generator:
    def __init__(self, env: Mapping[str, str], output: Output, studio: Studio) -> None:
        self.output = output
        self.studio = studio
        self.chrome = env.get("CHROME") or DEFAULT_CHROME

    def render(self, html: str, out: str) -> None:
        """Chrome's new headless mode does not reliably EXIT after --screenshot: it writes the file and then sits at 0%
        CPU forever. So it runs in the background until the PNG has appeared, and is then ended — the artefact is the
        completion signal, not the process."""
        profile = self.studio.fresh_profile(out)
        chrome = self.studio.start_chrome(chrome_argv(self.chrome, html, out, profile))
        waited = self.wait_for_png(out, chrome)
        self.studio.end_chrome(chrome, profile)
        if self.studio.size(out) is None:
            raise self.output.die(f"Chrome produced no image for {out} after {waited}s")

    def wait_for_png(self, out: str, chrome: "subprocess.Popen[bytes]") -> int:
        """Seconds waited for `out` to be a PNG that parses AND has stopped growing: Chrome writes it progressively,
        and a size read off a header not yet landed failed a card that was in fact perfect. A Chrome that has ended
        writes nothing more, so its last state is the answer."""
        last: Optional[int] = None
        for waited in range(RENDER_WAIT):
            ended = self.studio.has_ended(chrome)
            size = self.studio.size(out)
            if png_settled(size, last, ended, bool(self.studio.dimensions(out))) or ended:
                return waited
            last = size
            self.studio.pause()
        return RENDER_WAIT

    def phone_shot(self, locale: str, graphics: str) -> str:
        """This locale's own first published screenshot as a data URI, downscaled first; "" with a warning when there
        is none yet."""
        source = os.path.join(graphics, "phone-screenshots", "001.png")
        if not self.studio.is_file(source):
            self.output.warn(f"{locale}: no 001.png yet — rendering the card without a phone")
            return ""
        uri = self.studio.downscaled_uri(source)
        if uri is None:
            raise self.output.die(f"{locale}: sips could not downscale {source}")
        return uri

    def generate(self, locale: str) -> None:
        if not self.studio.is_dir(os.path.join(LISTINGS, locale)):
            raise self.output.die(f"no listing dir for '{locale}'")
        graphics = os.path.join(LISTINGS, locale, "graphics")
        self.studio.place_icon(graphics)
        brand = brand_from(self.studio.read_text(os.path.join(LISTINGS, locale, "title.txt")))
        html = feature_html(locale, self.studio.data_uri(SHARED_ICON), self.phone_shot(locale, graphics), brand)
        page = self.studio.write_page(html)
        out = os.path.join(graphics, "feature-graphic", "1.png")
        self.studio.make_parent(out)
        self.output.step(f"{locale} feature graphic")
        try:
            self.render(page, out)
        finally:
            self.studio.remove(page)
        size = self.studio.dimensions(out)
        refusal = card_size_refusal(locale, size)
        if refusal:
            raise self.output.die(refusal)
        self.output.done()
        self.output.ok(f"{locale} → {out} ({WIDTH}×{HEIGHT}, {self.studio.kilobytes(out)}KB)")


def nap_seconds(env: Mapping[str, str]) -> float:
    """One second of the render wait; under STORE_NAPS=0 (its test) a twentieth, as Chrome still needs real time."""
    return 1 if env.get("STORE_NAPS", "1") != "0" else 0.05


def run(generator: Generator, output: Output, locales: Sequence[str]) -> None:
    refusal = startup_refusal(generator.studio.is_file(SHARED_ICON), generator.chrome, generator.studio.is_runnable)
    if refusal:
        raise output.die(refusal)
    rendered, said = render_plan(locales)
    if said:
        output.say(said)
    for locale in rendered:
        generator.generate(locale)


def startup_refusal(icon_found: bool, chrome: str, runs: Callable[[str], bool]) -> str:
    """Why nothing can render ("" when something can): no shared icon, or no Chrome `runs` at its path."""
    if not icon_found:
        return f"no shared icon at {SHARED_ICON}"
    if not runs(chrome):
        return f"no Chrome at {chrome} — set CHROME=<path>"
    return ""


def render_plan(locales: Sequence[str]) -> Tuple[List[str], str]:
    """The locales to render and what to say first: with none asked for, every locale the apps carry, in the store
    screenshots' order (store_screenshots_common.COUNTRY)."""
    if locales:
        return list(locales), ""
    return [country.locale for country in COUNTRY.values()], "feature graphics + icon for every locale"


def main(argv: List[str], env: Mapping[str, str]) -> int:
    files = Files(LocalDisk(), os.sep)
    output = Output("", files)
    try:
        run(Generator(env, output, Studio(env, files, SubprocessRunner(), SystemClock())), output, argv)
    except Died:
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
