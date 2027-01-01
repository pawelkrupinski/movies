/**
 * Kinowo's /mobile page and release lane: mobile-tools' (github.com/pawelkrupinski/mobile-tools,
 * shared with bitcashier's), configured for this product. Everything they do is the package.
 */
import { join } from "node:path";
import { conventionalSecretNames, type MobileProject } from "mobile-tools/config";
import { CACHE_DIR, REPO_DIR } from "./shared/config.js";

/** Each App Store locale's privacy-policy link, in its own language. One URL per locale (Apple keeps
 * them per localization), on the host that country's listing serves; `?lang=` pins the language even
 * on a host whose default is another. */
const PRIVACY_POLICY_URLS = {
  pl: "https://kinowo.net/privacy-policy?lang=pl",
  "en-GB": "https://showtimes.cc/uk/privacy-policy?lang=en",
  "en-US": "https://showtimes.cc/us/privacy-policy?lang=en",
  "de-DE": "https://showtimes.cc/de/privacy-policy?lang=de",
  "es-ES": "https://showtimes.cc/es/privacy-policy?lang=es",
};

export const KINOWO: MobileProject = {
  slug: "kinowo",
  repoDir: REPO_DIR,
  githubRepo: "pawelkrupinski/movies",
  appRoot: "",
  sharedPaths: [],
  ios: { id: "6792566321", bundleId: "dev.kinowo.Kinowo", privacyPolicyUrls: PRIVACY_POLICY_URLS },
  androidPackage: "net.pawel.kinowo",
  genericNotes: {
    pl: "Poprawki błędów i ulepszenia.",
    en: "Bug fixes and improvements.",
    de: "Fehlerbehebungen und Verbesserungen.",
    es: "Corrección de errores y mejoras.",
  },
  vault: { namespace: "movies", names: conventionalSecretNames({ stores: "", signing: "KINOWO" }) },
  gradleEnvPrefix: "KINOWO",
  stateDir: join(CACHE_DIR, "mobile-release"),
  javaHomes: (home) => [join(home, ".sdkman", "candidates", "java", "current")],
};
