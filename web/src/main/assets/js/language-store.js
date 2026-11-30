// The visitor's own language pick, as this device keeps it (`kinowo_lang`). A script of its own, loaded before
// `i18n.js` on every page that loads it (the landing page loads nothing from `js/shared/`), so `i18n.js` stores nothing.

/* exported readStoredLanguage, storeLanguage */

function readStoredLanguage() {
  try { return localStorage.getItem('kinowo_lang'); } catch (e) { return null; }
}

function storeLanguage(code) {
  try { localStorage.setItem('kinowo_lang', code); } catch (e) { /* private mode — skip */ }
}
