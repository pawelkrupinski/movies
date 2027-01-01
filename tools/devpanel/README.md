# DevPanel

A small always-on-top macOS palette with four buttons for this repository. The panel and the code behind its buttons are
shared, in **mobile-tools** (`devpanel/README.md` there: consoles, running on another worktree, device waits, the config);
`devpanel.json` here says what Kinowo's buttons are.

```bash
./runDevPanel.sh            # build, self-test, open
./runDevPanel.sh --no-open
```

mobile-tools is a private repository, looked for beside this one, then in `~/projects/mobile-tools`; `MOBILE_TOOLS_ROOT`
names another checkout. The built app holds both paths: build it again after moving either.

| Button         | Runs                          | Console |
|----------------|-------------------------------|---------|
| Android → device | wait for the unlock → `cd android && ../scripts/android-signed ./gradlew runOnDevice` | Device |
| iOS → device     | wait for the unlock → `xcodebuild build` → `devicectl install` → `devicectl launch` | Device |
| Web server       | frees :9000 → `secrets run movies` with the Google and Facebook sign-in keys (without them the page has no login) → `scripts/review-server` (`scripts/dev-server.sh`, `sbt web/run` on a narrowed heap, in the review worktree so /debug review answers are written) | Web |
| Kill web         | stops the web action, then frees :9000 | Web |

## Notes

- **iOS** needs the phone paired and trusted, and the signing team set on the `Kinowo` target in Xcode once. A phone new
  to the team is registered in the developer account by its first build.
- **Android** signs with the release key from the Touch ID vault, through `scripts/android-signed`: expect a Touch ID
  prompt when the vault is locked.
- **Android over Wi-Fi**: on the phone enable Settings → Developer options → Wireless debugging, pair this machine once
  (`adb pair <ip>:<pairing-port> <6-digit-code>`), then `adb connect <ip>:<port>` (`adb mdns services` lists the connect
  port, which differs from the pairing one).
- A phone still carrying the **Play** build refuses the local install (a different signing key); `runOnDevice`
  uninstalls it and retries, which CLEARS the app's data. A lower local versionCode gives
  `INSTALL_FAILED_VERSION_DOWNGRADE`: set `KINOWO_VERSION_CODE=<play+1>`.

## Tests

`scripts/devpanel_config_test.py` (CI) holds `devpanel.json` to this repository. `python3 -B tools/devpanel/panel_test.py`,
by hand, runs it through the shared panel's own parser and runner, no phone touched: it needs a mobile-tools checkout.
