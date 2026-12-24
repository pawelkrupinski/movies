// Changing the listing's day: the arrow keys, a pill, the hidden select and a swipe (`day-swipe.js`)
// all slide the grid there through one carousel.

/* global pageState */  // page-state.js
/* global noteDayChange */  // search-day.js
/* global undoTruncation */  // showings.js
/* global highlightDayPill, syncDayPills */  // dates.js
/* global retireSwipeHint */  // swipe-hint.js
/* exported armTrack, commitDay, dayTrack, neighborDay, onDateChange, onDateSelect, onceSlideEnds, pagerWidth, pickDay,
   prefersReducedMotion, setTrack, slideArmedTo, slideInFlight, stepDateWrap, swipeAnimMs, unmountNeighbors,
   usesInstantDayChange */

// ── Keyboard navigation ───────────────────────────────────────────────────

document.addEventListener('keydown', e => {
  const dir = stepOfKey(e.target.tagName, e.key);
  if (dir) stepDate(dir);
});

// The day step a key asks for: -1 / +1 for the arrows, 0 for any other key or while a form field has the focus.
function stepOfKey(tagName, key) {
  if (tagName === 'INPUT' || tagName === 'SELECT' || tagName === 'TEXTAREA') return 0;
  if (key === 'ArrowLeft') return -1;
  return key === 'ArrowRight' ? 1 : 0;
}



// The Left/Right keys: step one day and slide there like a swipe. Clamps at
// the ends (no wrap) — same reach the dropdown gives.
function stepDate(dir) {
  const sel  = document.getElementById('date-filter');
  if (!sel) return;
  const targetValue = steppedDay(dayRing(), pageState, sel.value, dir);
  if (!targetValue) return;
  carryPillFocusTo(targetValue);
  animateToDay(targetValue, dir);
}

// The day `dir` steps to from the one we're HEADING to (the in-flight / queued destination), not the day
// currently rendered — so a second arrow press fired before the first slide settles advances a further day
// rather than recomputing the same one. Falls back to the displayed day, then the dropdown value
// (`selectValue`), when idle. Clamps at the ends of the `ring` (no wrap); null when there is no step.
function steppedDay(ring, state, selectValue, dir) {
  const from = ring.indexOf(state.headDay ?? state.appliedDay ?? selectValue);
  const next = from + dir;
  return from < 0 || next < 0 || next >= ring.length ? null : ring[next];
}

// If a day pill currently holds focus (a prior mouse tap), carry that focus
// to the destination pill before sliding. A keyboard step flips the browser's
// focus-visible heuristic on, so leaving focus on the old pill paints its
// `:focus-visible` border there while the `.active` background moves to the
// new day — the old pill looks "stuck" with a border but no fill.
function carryPillFocusTo(targetValue) {
  const focused = document.activeElement;
  if (!focused || !focused.classList || !focused.classList.contains('day-pill')) return;
  const dest = [...document.querySelectorAll('#day-pills .day-pill')]
    .find(p => p.dataset.day === targetValue);
  if (dest) dest.focus();
}

// A day pill was tapped — move the hidden select to that day and slide there
// exactly like the old dropdown pick (linear direction from the list order).
function pickDay(value) {
  const sel = document.getElementById('date-filter');
  if (!isNewPick(sel, value)) return;
  sel.value = value;
  syncDayPills();   // highlight immediately; the slide commits the grid
  onDateSelect();
}

// A pick of `value` changes the day: there is a select and it is not already on it.
function isNewPick(sel, value) { return !!sel && sel.value !== value; }

// The `#date-filter` dropdown changed — slide to the chosen day (one slide
// toward the index delta, even for a multi-step jump). The select has already
// moved to the new value by the time `onchange` fires; `animateToDay` reads
// the still-displayed day from `pageState.appliedDay`.
//
// Unlike the arrow/keyboard/swipe paths (which wrap and want the shorter way
// round the ring), a dropdown pick is a LINEAR list choice: the slide enters
// from the right when the target sits after the current option in list order,
// from the left when it sits before. Derive that linear `dir` from the same
// ordered ring `animateToDay` uses and pass it explicitly; fall back to the
// wrap-shortest default (null) only when either day isn't in the list.
function onDateSelect() {
  const sel = document.getElementById('date-filter');
  if (!sel) return;
  animateToDay(sel.value, linearDir(dayRing(), pageState.appliedDay, sel.value, null));
}

// The direction along the list order from `fromDay` to `toDay` (+1 right, -1 left), `fallback` when either
// is not in the `ring`.
function linearDir(ring, fromDay, toDay, fallback) {
  const from = ring.indexOf(fromDay);
  const to   = ring.indexOf(toDay);
  if (from < 0 || to < 0) return fallback;
  return to >= from ? 1 : -1;
}

// "Apply the current day NOW" — no animation. Rebuilds the visible grid the
// same way every other filter does (`applyFilters` also calls `syncDateToURL`,
// date-only) and records the displayed day. The carousel's `commitDay`, the
// wrap helper, and reduced-motion paths funnel through here after they've set
// the dropdown to the target.
function onDateChange() {
  const sel = document.getElementById('date-filter');
  if (sel) {
    noteDayChange(pageState.appliedDay, sel.value);
    pageState.appliedDay = sel.value;
  }
  syncDayPills();
  applyFilters();
}

// ── Day carousel: swipe / arrows / keys / dropdown all slide ────────────────
//
// The films grid is the centre column of a three-column carousel
// (previous | current | next). The neighbouring columns are CLONES of `#film-grid`
// filtered to their day (honouring every other active filter), mounted into
// `#day-track` only while a slide is in flight. A horizontal swipe translates
// the track 1:1 with the finger so the neighbour day is revealed from the
// screen edge; on release past ~40% of the width (or a quick flick) the track
// slides the rest of the way, the centre grid's day is committed, the page
// scrolls to top, and the clones are removed. A shorter drag snaps back and
// leaves scroll untouched.
//
// The SAME slide animation backs the arrow buttons, the Left/Right keys, and
// the `#date-filter` dropdown — all four route through `animateToDay`. Because
// the three columns are normal block flow in one flex row (no inner overflow),
// they share the page's single vertical scroll, so a revealed neighbour lines
// up at the same `scrollY` offset for free. Listeners are passive except the
// `touchmove` claim that holds the browser off its scroll-vs-gesture arbitration.

// Slide timing.
const SWIPE_ANIM_MS     = 220;   // base slide-out / slide-in duration (touch/mobile)
// Desktop (fine pointer) takes a longer, more deliberate glide — 2.5× the base —
// while touch/mobile keeps the snappy base. A finger-flick wants an immediate
// response; a mouse-driven arrow / keyboard / dropdown step reads better slower.
const DESKTOP_ANIM_FACTOR = 2.5;
function swipeAnimMs() {
  return matchMedia('(pointer: coarse)').matches
    ? SWIPE_ANIM_MS
    : Math.round(SWIPE_ANIM_MS * DESKTOP_ANIM_FACTOR);
}
function slideInFlight() { return pageState.animating; }

// A large city (`MovieControllerService.LargeCityShowtimeThreshold`, stamped
// as `data-large-city` on `#view-root`) ships every showtime for every day
// in one page load. On a phone, the carousel's clone-and-slide preview
// (`buildDayColumn`, below) clones that WHOLE tree — up to two clones per
// swipe, at gesture start — which is cheap for a normal city but visibly
// stutters once a city's showtime count runs into the tens of thousands
// (Salt Lake City: ~17.5k DOM nodes per clone). These cities skip the
// clone/slide machinery on touch entirely and re-filter the LIVE grid in
// place instead — the same `applyFilters` pass every day-change ends with
// anyway, just with no preview and no travel. Desktop is unaffected: it
// never enters the touch gesture path, and pill/dropdown/keyboard clicks
// there still animate (see `animateToDay`'s own check, mirrored here so
// pill click and swipe agree).
function usesInstantDayChange() {
  const root = document.getElementById('view-root');
  return !!root && root.dataset.largeCity === 'true' && matchMedia('(pointer: coarse)').matches;
}

// Step the day dropdown by `dir` (+1 = next day, -1 = previous), WRAPPING
// around its full option list, then re-render via the normal date-change path
// (`onDateChange` → `applyFilters` → `syncDateToURL`). Exposed for the swipe
// gesture and unit tests.
function stepDateWrap(direction) {
  const sel = document.getElementById('date-filter');
  if (!hasOptions(sel)) return;
  sel.selectedIndex = wrapped(sel.selectedIndex, direction, sel.options.length);
  onDateChange();
}

function hasOptions(sel) { return !!sel && sel.options.length > 0; }

// `index` moved by `step` around a ring of `count`, wrapping both ways.
function wrapped(index, step, count) { return ((index + step) % count + count) % count; }

// ── Carousel track plumbing ────────────────────────────────────────────────

function dayTrack() { return document.getElementById('day-track'); }
function pagerWidth() {
  const pager = document.getElementById('view-pager');
  return (pager && pager.offsetWidth) || window.innerWidth;
}

// Ordered list of `#date-filter` option values — the day ring the carousel and
// every entry point step through (wrap-around). Empty when there's no selector.
function dayRing() {
  const sel = document.getElementById('date-filter');
  if (!sel) return [];
  return [...sel.options].map(o => o.value);
}

// The day value `dir` steps from the current selection, wrapping the ring.
// dir = +1 → next day, -1 → previous.
function neighborDay(dir) {
  const sel = document.getElementById('date-filter');
  const ring = dayRing();
  if (!sel || ring.length === 0) return null;
  return ring[wrapped(sel.selectedIndex, dir, ring.length)];
}

// Build a carousel column: a `.day-col` wrapper around a clone of `#film-grid`
// filtered to `dayValue` (honouring all other active filters via the view's
// `applyFiltersForDay`). Returns null when there's no grid to clone.
function buildDayColumn(dayValue) {
  const grid = document.getElementById('film-grid');
  if (!grid) return null;
  const col = document.createElement('div');
  col.className = 'day-col';
  col.setAttribute('aria-hidden', 'true');
  const clone = grid.cloneNode(true);
  clone.removeAttribute('id');   // keep `#film-grid` unique to the real centre
  // The clone is a transient preview — strip ids so nothing inside collides
  // with the live DOM the filter helpers query by id.
  clone.querySelectorAll('[id]').forEach(element => element.removeAttribute('id'));
  // The live grid's folded-away rows come along in the clone. A preview is
  // untruncated (it shows one day, not ten), and `applyFiltersForDay` only
  // speaks inline display — so drop the class rather than leave rows hidden
  // by a decision that was made for a different day's budget.
  undoTruncation(clone);
  col.appendChild(clone);
  if (typeof applyFiltersForDay === 'function') applyFiltersForDay(clone, dayValue);
  return col;
}

// Arm the track: park it at -100vw with the centre `#view-root` flanked by a
// previous (left) and next (right) column for the given day values. A missing
// value (e.g. a directed slide that only needs one side) leaves that flank as
// a spacer so the centre stays centred. Re-arming first tears down any prior
// clones so we never stack columns.
function armTrack(previousDay, nextDay) {
  const track = dayTrack();
  const root  = document.getElementById('view-root');
  if (!track || !root) return false;
  unmountNeighbors();
  const previous = (previousDay != null ? buildDayColumn(previousDay) : null) || spacerColumn();
  const next = (nextDay != null ? buildDayColumn(nextDay) : null) || spacerColumn();
  track.insertBefore(previous, root);
  track.appendChild(next);
  track.classList.add('day-track--armed');
  track.style.transition = 'none';
  setTrack(0);
  // Force a reflow so a following transition animates from the parked
  // position rather than jumping.
  void track.offsetWidth;
  return true;
}

function spacerColumn() {
  const col = document.createElement('div');
  col.className = 'day-col';
  col.setAttribute('aria-hidden', 'true');
  return col;
}

// Remove the previous/next clones and disarm the track, returning to the resting
// single-column layout.
function unmountNeighbors() {
  const track = dayTrack();
  if (!track) return;
  track.querySelectorAll(':scope > .day-col').forEach(c => c.remove());
  track.classList.remove('day-track--armed');
  track.style.transition = '';
  track.style.transform  = '';
}

// Live drag offset while armed: parked at -100vw, plus the finger delta.
function setTrack(dx) {
  const track = dayTrack();
  if (track) track.style.transform = 'translateX(calc(-100vw + ' + dx + 'px))';
}

// ── Unified day-change slide ────────────────────────────────────────────────

// Commit the day change once a slide has carried the target column into view:
// set the dropdown, fire the normal date-change render, scroll to top (the
// committed-change behaviour), then tear the clones down.
function commitDay(targetValue) {
  selectDay(targetValue);
  window.scrollTo(0, 0);
  unmountNeighbors();
  pageState.animating = false;
  const next = followOnDay(pageState.queuedDay, pageState.appliedDay);
  pageState.queuedDay = null;
  if (next != null) slideFollowOn(next);
  else pageState.headDay = pageState.appliedDay;
}

// Set the dropdown to `targetValue` and render it (`pageState.appliedDay` becomes it, the pills re-sync).
function selectDay(targetValue) {
  const sel = document.getElementById('date-filter');
  if (sel) { sel.value = targetValue; onDateChange(); }
}

// A further day-step was requested mid-slide (`queuedDay`)? That is the destination to continue toward now —
// one follow-on slide from the just-committed day (`appliedDay`) to the newest requested day — so a rapid
// double-press advances twice instead of dropping the second press. Null when none is owed.
function followOnDay(queuedDay, appliedDay) {
  return queuedDay != null && queuedDay !== appliedDay ? queuedDay : null;
}

// `onDateChange` just reset the pill to the intermediate day, so re-flip it to the destination
// (synchronous → no flicker) and slide there.
function slideFollowOn(next) {
  highlightDayPill(next);
  runSlide(next, linearDir(dayRing(), pageState.appliedDay, next, 1));
}

// Animate the armed track to the dir side and commit `targetValue` when it
// settles. `dir` = +1 (slide to the next/right column) or -1 (previous/left).
// `fromPx` continues a live drag smoothly from where the finger left off.
function slideArmedTo(dir, targetValue, fromPx = 0) {
  const track = dayTrack();
  if (!track) { commitDay(targetValue); return; }
  const end = slideEndPx(dir, pagerWidth());
  const ms  = swipeAnimMs();
  pageState.animating = true;
  track.style.transition = 'none';
  setTrack(fromPx);
  void track.offsetWidth;
  const finish = onceSlideEnds(track, () => commitDay(targetValue));
  // The frame that starts the slide also arms its commit. A throttled or
  // background tab, or a stalled renderer, can deliver this frame long after
  // `ms`: a fallback timer armed before it would commit first, and the late
  // frame would then translate the bare, committed `#view-root` off-screen —
  // a blank grid. Armed here, the fallback always runs `ms + 60` after the
  // slide actually began. A frame that finds the track already torn down
  // (something else disarmed it meanwhile) just commits in place.
  requestAnimationFrame(() => {
    if (!track.classList.contains('day-track--armed')) { finish(); return; }
    track.style.transition = 'transform ' + ms + 'ms ease';
    track.style.transform  = 'translateX(' + end + 'px)';
    track.addEventListener('transitionend', finish);
    setTimeout(finish, ms + 60);   // fallback if transitionend is missed
  });
}

// Where the track rests when the slide ends, for a pager `width` wide: -200vw reveals next, 0 reveals previous.
function slideEndPx(dir, width) { return dir > 0 ? -2 * width : 0; }

// A `transitionend` (or the fallback timer, no event) settles the slide once: not again, and not for a
// transition of something inside the track.
function finishDue(done, event, track) { return !done && !(event && event.target !== track); }

// The handler that runs `then` once when the track's own slide ends (`transitionend` bubbles: a card's own
// transition inside the track, as the grid slides under a resting mouse, is not the slide's); the caller arms it.
function onceSlideEnds(track, then) {
  let done = false;
  const finish = (event) => {
    if (!finishDue(done, event, track)) return;
    done = true;
    track.removeEventListener('transitionend', finish);
    then();
  };
  return finish;
}

// Mount the target day's column on the slide-in side and animate the armed
// track to it, committing the day when it settles. Reduced motion skips
// straight to the committed change. The shared tail of every directed slide
// (keyboard/dropdown entry AND the mid-slide queued continuation).
function runSlide(targetValue, dir) {
  if (prefersReducedMotion()) {
    commitDay(targetValue);
    return;
  }
  if (!armTowards(dir, targetValue)) { commitDay(targetValue); return; }
  slideArmedTo(dir, targetValue);
}

function prefersReducedMotion() { return matchMedia('(prefers-reduced-motion: reduce)').matches; }

// Mount only the side we're sliding toward with the TARGET day's grid; the opposite flank is a spacer
// (we never reveal it on a directed slide). False when there is no track to slide.
function armTowards(dir, targetValue) {
  return dir > 0 ? armTrack(null, targetValue) : armTrack(targetValue, null);
}

// THE single entry point every day change funnels through. `targetValue` is a
// `#date-filter` option value; `dir` (optional) forces a slide direction —
// when omitted it's derived from the ring index delta between the CURRENTLY
// DISPLAYED day (`pageState.appliedDay`) and the target (a multi-step dropdown jump
// does ONE slide toward the delta's sign, not an animation through every
// intermediate day). Wrap-around picks the shorter visual direction. Reduced
// motion skips straight to the committed change.
function animateToDay(targetValue, dir) {
  const sel = document.getElementById('date-filter');
  if (!sel) return;
  // Flip the day-pill highlight to the destination IMMEDIATELY, before the
  // slide — a keyboard step or dropdown pick should land the highlight up
  // front and let the grid animate to catch up, rather than holding the old
  // day lit until partway through the travel (the old mid-slide timer). The
  // finger-drag path keeps its own boundary-crossing preview.
  highlightDayPill(targetValue);
  pageState.headDay = targetValue;
  const plan = dayChangePlan({
    appliedDay: pageState.appliedDay, animating: pageState.animating, selectValue: sel.value,
    instant: usesInstantDayChange(), ring: dayRing()
  }, targetValue, dir);
  if (plan.retireHint) retireSwipeHint();   // any deliberate day change means they've got the gesture
  switch (plan.kind) {
    case 'already': queueDay(null); break;
    case 'resync': resyncSelect(sel, targetValue); break;
    case 'queue': queueDay(targetValue); break;
    case 'slide': runSlide(targetValue, plan.dir); break;
    default: commitDay(targetValue);
  }
}

// What a day change to `targetValue` does, given what is true now (`appliedDay`, whether a slide is
// `animating`, the select's value, whether the page changes day `instant`ly, the day `ring`):
//   already  the day is showing and nothing is in flight — nothing to do
//   resync   likewise, but the select drifted off it — put it back
//   commit   change the day in place, no slide
//   queue    a slide is running: remember this as its newest destination
//   slide    slide there in `dir`
// `retireHint` is every case but the first two: a deliberate day change retires the swipe hint.
function dayChangePlan(now, targetValue, dir) {
  if (targetValue === now.appliedDay && !now.animating) {
    return { kind: now.selectValue !== targetValue ? 'resync' : 'already', retireHint: false };
  }
  if (now.instant) return { kind: 'commit', retireHint: true };
  // A slide is already running: don't drop this step. The in-flight commit (`commitDay`)
  // continues the slide on to the newest destination. Rapid presses collapse to "go to the
  // newest day" in one follow-on slide.
  if (now.animating) return { kind: 'queue', retireHint: true };
  const slideDir = dir ?? shorterWayRound(now.ring, now.appliedDay, targetValue);
  if (slideDir == null) return { kind: 'commit', retireHint: true };
  return { kind: 'slide', dir: slideDir, retireHint: true };
}

// The day is already on screen: put the select on it, render, and drop any queued destination.
function resyncSelect(sel, targetValue) {
  sel.value = targetValue;
  onDateChange();
  queueDay(null);
}

function queueDay(targetValue) { pageState.queuedDay = targetValue; }

// The direction from the displayed day (`fromDay`) to `targetValue` the shorter way round
// the day `ring` (+1 forward/right, -1 back), or null when either is not in it.
function shorterWayRound(ring, fromDay, targetValue) {
  const from = ring.indexOf(fromDay);
  const to   = ring.indexOf(targetValue);
  if (from < 0 || to < 0) return null;
  const forwardSteps = wrapped(to, -from, ring.length);   // steps walking forward (right)
  return forwardSteps <= ring.length - forwardSteps ? 1 : -1;
}
