// The indexes only the local mirror carries, shared by seed.js. Loaded via mongosh's `--file` list BEFORE seed.js, so these
// names are plain globals.
//
// `identity_traces` on prod keeps one index, `family` (a family's replace drops by it). Investigations read it by hand on the
// mirror by rule, film and blocker (identity-investigation); on prod those three cost a write each and were read 0 times
// (2026-12-30: 25.9 + 6.7 + 0.25 MB per database), so production no longer declares them
// (`MongoIdentityTraceStore.IndexModels`) and the seed builds them after copying the collection. A seed drops the collection,
// so a seed is the one moment they must be made again; the tailer's writes keep them current.
const MIRROR_ONLY_INDEXES = {
  identity_traces: [
    { keys: { rules: 1 }, options: {} },
    { keys: { film: 1 }, options: {} },
    { keys: { blocker: 1 }, options: { sparse: true } },
  ],
};

function mirrorOnlyIndexesFor(collection) { return MIRROR_ONLY_INDEXES[collection] || []; }

/** Builds `collection`'s mirror-only indexes on `dstDb`; returns how many. */
function buildMirrorOnlyIndexes(dstDb, collection) {
  const wanted = mirrorOnlyIndexesFor(collection);
  wanted.forEach(index => dstDb.getCollection(collection).createIndex(index.keys, index.options));
  return wanted.length;
}
