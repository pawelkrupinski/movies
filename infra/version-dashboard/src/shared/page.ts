import type { Page } from "fleetkit/page";

/** What the server does with a page, whatever its state's type: reads and follows its snapshot, and serves it.
 * (A `Page<FleetState>` is no `Page<unknown>`, its store's listeners being typed to its state; it is this.) */
export type ServedPage = Omit<Page<unknown>, "store"> & { readonly store: Pick<Page<unknown>["store"], "get" | "subscribe"> };
