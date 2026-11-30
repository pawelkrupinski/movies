import { test, expect } from '@playwright/test';
import { waitForCards } from './helpers';

// The neighbour-day preview (`applyFiltersForDay`, run on a clone of `#film-grid` at swipe
// start) parses a slot's facts (`badgeFacts`: a format Set and a time parse per pill) only when
// a badge-level filter is on; with none, every pill stays and nothing is parsed. Pinned as the
// count of `badgeFacts` calls of one preview pass.
test.describe('neighbour-day preview cost', { tag: '@agnostic' }, () => {
  test.beforeEach(async ({ page }) => {
    await page.goto('/poznan/many-showtimes', { waitUntil: 'domcontentloaded' });
    await waitForCards(page);
  });

  const previewFactsParsed = (page: import('@playwright/test').Page) =>
    page.evaluate(() => {
      const w = window as unknown as Record<string, any>;
      const original = w.badgeFacts;
      let calls = 0;
      w.badgeFacts = (...args: unknown[]) => { calls++; return original(...args); };
      const clone = document.getElementById('film-grid')!.cloneNode(true) as HTMLElement;
      w.applyFiltersForDay(clone, 'anytime');
      w.badgeFacts = original;
      return { calls, pills: clone.querySelectorAll('.badge-time').length };
    });

  test('no slot facts are parsed when no badge-level filter is on', async ({ page }) => {
    const { calls, pills } = await previewFactsParsed(page);
    expect(pills).toBeGreaterThan(1000);
    expect(calls).toBe(0);
  });

  test('slot facts are parsed per pill when the IMAX filter is on', async ({ page }) => {
    await page.evaluate(() => {
      const box = document.getElementById('format-imax') as HTMLInputElement | null;
      if (box) box.checked = true;
    });
    const hasBox = await page.evaluate(() => !!document.getElementById('format-imax'));
    test.skip(!hasBox, 'fixture has no IMAX showtime');
    const { calls } = await previewFactsParsed(page);
    expect(calls).toBeGreaterThan(1000);
  });
});
