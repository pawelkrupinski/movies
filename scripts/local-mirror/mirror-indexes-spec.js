// Assertions for mirror-indexes.js — the indexes only the mirror builds. No Mongo: the collection is a recording fake.
//
//   mongosh --nodb --quiet --file mirror-indexes.js --file mirror-indexes-spec.js
//
// Exits 0 when every case passes, 1 on the first failure.

let failures = 0;
function check(what, condition) {
  if (condition) { print(`  ok   ${what}`); return; }
  failures++;
  print(`  FAIL ${what}`);
}

print("[spec] mirror-only indexes");

const made = [];
const fakeDb = { getCollection: name => ({ createIndex: (keys, options) => made.push({ name, keys, options }) }) };

check("identity_traces gets its rule, film and sparse blocker indexes",
  buildMirrorOnlyIndexes(fakeDb, "identity_traces") === 3 &&
  JSON.stringify(made) === JSON.stringify([
    { name: "identity_traces", keys: { rules: 1 }, options: {} },
    { name: "identity_traces", keys: { film: 1 }, options: {} },
    { name: "identity_traces", keys: { blocker: 1 }, options: { sparse: true } }]));

made.length = 0;
check("any other collection gets none", buildMirrorOnlyIndexes(fakeDb, "movies") === 0 && made.length === 0);

check("the list names only collections the mirror copies", Object.keys(MIRROR_ONLY_INDEXES).every(name =>
  JSON.parse(require("fs").readFileSync(__dirname + "/../../common/src/main/resources/debug-mirror-collections.json", "utf8"))
    .collections.some(c => c.name === name)));

quit(failures === 0 ? 0 : 1);
