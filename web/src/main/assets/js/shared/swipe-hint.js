// The first-run swipe hint: reveal "Przesuń, aby zmienić dzień" once per calendar day on a touch
// device, until the first real swipe retires it for good.

/* global pageState */  // page-state.js
/* global readStoredFlag, storeFlag */  // local-store.js
/* global pageToday */  // dates.js
/* exported dismissSwipeHint, maybeShowSwipeHint, retireSwipeHint, swipeHintDue */

// The same rule the iOS and Android apps follow. Device-local (plain localStorage, NOT the server-synced
// store): it's a per-device onboarding nudge, not user state worth syncing.
const SWIPE_HINT_DAY  = 'kinowoSwipeHintDay';   // last calendar day (Warsaw) it was shown
const SWIPE_HINT_DONE = 'kinowoSwipeHintDone';  // set on the first swipe → never show again
const SWIPE_HINT_MS   = 3000;                   // auto-hide after this long if untouched

// Whether the hint shows now: on a touch device (desktop never sees it), on the listing page
// (`hasElement`), not retired by a past swipe (`retiredFlag`), and not already shown `today`
// (`shownDay`, the last day it was).
function swipeHintDue(isTouch, hasElement, retiredFlag, shownDay, today) {
  return isTouch && hasElement && !retiredFlag && shownDay !== today;
}

// Reveal the hint if it is due. Called once at boot.
function maybeShowSwipeHint() {
  const element = document.getElementById('swipe-hint');
  const today = pageToday();                            // the city's day, see dateBounds
  const due = swipeHintDue(matchMedia('(pointer: coarse)').matches, !!element,
    readStoredFlag(SWIPE_HINT_DONE), readStoredFlag(SWIPE_HINT_DAY), today);
  if (!due) return;
  storeFlag(SWIPE_HINT_DAY, today);
  element.classList.add('visible');
  clearTimeout(pageState.swipeHintTimer);
  pageState.swipeHintTimer = setTimeout(() => element.classList.remove('visible'), SWIPE_HINT_MS);
}

// Hide the hint without retiring it (the user has started a horizontal drag).
function dismissSwipeHint() {
  clearTimeout(pageState.swipeHintTimer);
  document.getElementById('swipe-hint')?.classList.remove('visible');
}

// Retire the hint for good (the user committed a day-swipe — they've got it).
function retireSwipeHint() {
  dismissSwipeHint();
  storeFlag(SWIPE_HINT_DONE, '1');
}
