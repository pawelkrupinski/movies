/** `scripts/mobile-ship.sh`: mobile-tools' release lane, run for Kinowo. */
import { mobileShip } from "mobile-tools/mobile-release/main";
import { KINOWO } from "./mobile-project.js";

await mobileShip(KINOWO, process.argv.slice(2));
