# Publishing to Google Play, programmatically

The app ships to Google Play via the [Gradle Play Publisher][gpp] (GPP) plugin —
no clicking around `play.google.com/console`. There is **no public API for the
Console web UI**; GPP drives the supported **Google Play Android Developer API**
under the hood (service-account auth, atomic "edit" transactions), which is the
sanctioned way to upload builds, move tracks, and edit the store listing.

## One-time setup (outside CI)

1. **The app must already exist in the Console** with its **first AAB uploaded
   manually once** — the API updates an existing app, it doesn't create one.
2. **Service account:** in Google Cloud, create a service account, enable the
   *Google Play Android Developer API*, and download its JSON key. In the Play
   Console (*Users & permissions*) invite that service account and grant it
   release permission for `net.pawel.kinowo`.
3. **Store the key:**
   - **CI does not publish.** `android.yml` builds and signs, but never uploads to Play:
     a CI run number is far below the epoch-second versionCodes releases use, so Play
     would refuse it. Releases go through `scripts/mobile-ship.sh` below.
   - **Locally** — the key lives ONLY in the Touch ID vault, as
     `PLAY_SERVICE_ACCOUNT_JSON` (beside the upload keystore and its passwords,
     `KINOWO_RELEASE_*`); there is no key or keystore file in the checkout, and the
     Gradle build reads none. Run every `./gradlew` command below from `android/`
     through `../scripts/android-signed`, which writes both to an owner-only temp
     dir for the length of that one command and exports `KINOWO_PLAY_CREDENTIALS_FILE`
     and `KINOWO_RELEASE_*` (the same code signs `scripts/mobile-ship.sh`).

## Releasing both stores in one command

`scripts/mobile-ship.sh` (from the main checkout) is the normal release: it picks the
version from what main and both stores say (bumping and pushing main when the current
one is already out), builds the signed AAB **and** the iOS archive from one commit,
uploads both, submits iOS for review and then promotes Android to production, reading
production back to prove it landed. `--dry-run` prints the plan and changes nothing. The
steps below are what it automates, for doing one by hand.

## Deploying a build

**⚠️ The CI lane below can no longer publish.** Since 2.0.9 every release has been built
locally with `KINOWO_VERSION_CODE=$(date +%s)`, so Play's version codes are epoch seconds
(1790075578 and up); CI's `github.run_number` (~300) is far below them, and Play refuses
an upload whose code is lower than one it has seen. Use the local command or
`scripts/mobile-ship.sh`.

CI does this on a **manual** run (Actions ▸ *Android* ▸ *Run workflow*): it
builds the signed AAB and uploads it to the **`internal`** track, fully rolled
out. Locally the same thing is:

```bash
KINOWO_VERSION_CODE=$(date +%s) ../scripts/android-signed ./gradlew :app:publishReleaseBundle
```

Promote an already-uploaded build to a wider track without rebuilding:

```bash
../scripts/android-signed ./gradlew :app:promoteReleaseArtifact \
    --from-track internal --promote-track production \
    --release-status completed --release-name 2.0.1
```

(Track values: `internal`, `alpha`, `beta`, `production`.) The R8 mapping file
is uploaded automatically so Play can symbolicate crashes.

**Use the `--from-track` / `--promote-track` options, not `-Ptrack`.** The
`play {}` block above sets `track` to `internal` in the DSL, and an explicitly
set DSL value beats the `-Ptrack` property — so `-Ptrack=production` promotes
internal onto *itself*, prints `BUILD SUCCESSFUL`, and leaves production
untouched. It logs which track it wrote (`Updating [completed] release ... in
track 'production'`), so read that line rather than the exit status, and
confirm against the Console or the API afterwards: a promotion that silently
did nothing looks exactly like one that worked.

## Updating the store listing / description

The listing (title, short & full description, and graphics) lives **as files in
the repo** under `app/src/main/play/`, so edits are reviewable diffs. GPP treats
those files as the source of truth, so **pull the current live listing before
editing** — otherwise you'd publish over it with whatever is (or isn't) on disk.

```bash
# 1. Download the CURRENT live listing into app/src/main/play/
../scripts/android-signed ./gradlew :app:bootstrapReleaseListing

# 2. Edit the text files, e.g. app/src/main/play/listings/pl-PL/full-description.txt
#    (Kinowo is Polish-first — expect a pl-PL locale; en-US too if present.)

# 3. Push ONLY the listing (does not touch the app binary or tracks):
../scripts/android-signed ./gradlew :app:publishReleaseListing
```

Listing file layout GPP expects (per locale directory):

| File | Limit |
|------|-------|
| `listings/<locale>/title.txt` | 30 chars |
| `listings/<locale>/short-description.txt` | 80 chars |
| `listings/<locale>/full-description.txt` | 4000 chars |
| `listings/<locale>/graphics/…` | icon / feature graphic / screenshots |

Store-listing changes still go through Google's review before they appear live.

**What's committed:** the listing **text** (`title` / `short-description` /
`full-description` per locale, plus `contact-*` and `default-language`) lives in
git under `app/src/main/play/`, so edits are reviewable diffs. The **phone
screenshots** and the **feature graphic** are committed too, so
`publishReleaseListing` replaces the live ones with what is in git; only the
icon copies (made from `android/store/icon/1.png`) and the `candidates/`
scratch directories are git-ignored.

**New screenshots:** `scripts/store-images.sh` shoots ten candidate sets for
every App Store and Google Play listing (one city each), opens a page to pick
from, and commits what you pick in a worktree of its own, with the Play feature
graphic redrawn. It publishes nothing: the page ends with the commands that land
the commit and send the listings. `scripts/store-images.sh schedule` makes this
Mac shoot a new batch every two weeks, at night. The Android half needs the
`kinowo_xl` emulator device; when it is missing the script says how to make it.

**Safety:** only `release` publishes — the `tuneRelease` / `releaseFast`
variants are disabled in `app/build.gradle.kts` so a stray all-variants
`publishBundle` can't push a tweak/unminified build over the real app.

[gpp]: https://github.com/Triple-T/gradle-play-publisher
