/** `scripts/android-signed <command...>`: mobile-tools' signed run, with Kinowo's keys and names. */
import { androidSigned } from "mobile-tools/mobile-release/android-signed";
import { KINOWO } from "./mobile-project.js";

await androidSigned(KINOWO, process.argv.slice(2));
