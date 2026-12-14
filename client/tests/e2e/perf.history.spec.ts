import type { Page } from '@playwright/test';
import { test, expect, setupLifecycleHooks, card } from './base';

setupLifecycleHooks(test);
test.use({ seed: 'empty' });

/*
 * Performance regression test for history size (see PRUNING.md, root cause 1).
 *
 * Every card save writes a local history snapshot into IndexedDB
 * (`dexie.tree_snapshots`). Those are never pruned, so a document edited daily
 * for months accumulates thousands of them. Editing must not get slower as
 * that table grows.
 *
 * The test edits the same document twice: once with its natural (tiny)
 * history, then again after seeding thousands of large snapshots. It compares
 * main-thread blocking time (sum of long-task time over 50ms) per edit between
 * the two, and checks that the history slider still shows and checks out a
 * seeded version.
 */

const SEEDED_SNAPSHOTS = 2000;
const CARDS_PER_SNAPSHOT = 100;
const EDITS = 5;

async function installLongTaskObserver(page: Page) {
  await page.addInitScript(() => {
    (window as any).__blocking = 0;
    new PerformanceObserver(list => {
      for (const e of list.getEntries()) (window as any).__blocking += Math.max(0, e.duration - 50);
    }).observe({ type: 'longtask', buffered: true });
  });
}

const blocking = (page: Page) => page.evaluate(() => (window as any).__blocking as number);

/** Resolves once every card row of the tree is synced and the main thread has been idle for a bit. */
async function settle(page: Page, treeId: string) {
  await expect.poll(() => page.evaluate(treeId => new Promise<number>((resolve, reject) => {
    const open = indexedDB.open('db');
    open.onerror = () => reject(open.error);
    open.onsuccess = () => {
      const db = open.result;
      const req = db.transaction('cards').objectStore('cards').index('treeId').getAll(treeId);
      req.onsuccess = () => { db.close(); resolve(req.result.filter((c: any) => !c.synced).length); };
      req.onerror = () => { db.close(); reject(req.error); };
    };
  }), treeId), { timeout: 60_000 }).toBe(0);

  // Wait out any trailing work: two consecutive 300ms windows with no new long tasks.
  let last = await blocking(page);
  for (let quiet = 0; quiet < 2;) {
    await page.waitForTimeout(300);
    const now = await blocking(page);
    quiet = now === last ? quiet + 1 : 0;
    last = now;
  }
}

async function measureEdits(page: Page, treeId: string, label: string) {
  const textarea = page.locator('textarea');
  const firstCard = page.locator(card(1, 1, 1));
  const before = await blocking(page);
  const start = Date.now();

  for (let i = 0; i < EDITS; i++) {
    await firstCard.locator('.view').click();
    await page.keyboard.press('Enter');
    await expect(textarea).toBeFocused();
    await textarea.press('End');
    await textarea.pressSequentially(` ${label}${i}`);
    await page.keyboard.press('Control+Enter');
    await expect(firstCard.locator('.view')).toContainText(`${label}${i}`);
    await settle(page, treeId);
  }

  const result = { blockingMs: (await blocking(page)) - before, wallMs: Date.now() - start };
  console.log(`[perf] ${label}: ${EDITS} edits, blocking ${Math.round(result.blockingMs)}ms, wall ${result.wallMs}ms`);
  return result;
}

async function seedSnapshots(page: Page, treeId: string, count: number, cardsPer: number) {
  await page.evaluate(({ treeId, count, cardsPer }) => new Promise<void>((resolve, reject) => {
    const open = indexedDB.open('db');
    open.onerror = () => reject(open.error);
    open.onsuccess = () => {
      const db = open.result;
      const tx = db.transaction('tree_snapshots', 'readwrite');
      const store = tx.objectStore('tree_snapshots');
      // Older than anything the test itself created, one minute apart.
      const base = Date.now() - (count + 10) * 60_000;
      for (let s = 0; s < count; s++) {
        const ts = base + s * 60_000;
        const snapshot = `${ts}:${treeId}`;
        const data = [];
        for (let c = 0; c < cardsPer; c++) {
          data.push({
            id: `seed-card-${c}`, treeId, parentId: null, position: c,
            content: `Seeded snapshot ${s} card ${c} ` + 'lorem ipsum dolor sit amet '.repeat(4),
            updatedAt: `${ts}:${c}:seedhash`, deleted: 0, synced: true, snapshot, delta: 0,
          });
        }
        store.put({ snapshot, treeId, data, local: true, ts });
      }
      tx.oncomplete = () => { db.close(); resolve(); };
      tx.onerror = () => { db.close(); reject(tx.error); };
    };
  }), { treeId, count, cardsPer });
}

test('Editing does not slow down as local history grows', async ({ page, login }) => {
  test.setTimeout(10 * 60_000);
  await installLongTaskObserver(page);
  page.on('dialog', d => d.accept());

  await login();
  await page.goto('/');
  await page.locator('#new-button').click();
  await page.locator('#templates-block #template-new').click();
  await expect(page).toHaveURL(/\/[a-zA-Z0-9]{7}$/);
  const treeUrl = page.url();
  const treeId = new URL(treeUrl).pathname.replace(/^\//, '');

  const textarea = page.locator('textarea');
  await expect(textarea).toBeFocused();
  await textarea.pressSequentially('Perf root');
  await page.keyboard.press('Control+Enter');
  await expect(page.locator(`${card(1, 1, 1)} .view`)).toContainText('Perf root');
  await settle(page, treeId);

  const small = await measureEdits(page, treeId, 'small');

  await seedSnapshots(page, treeId, SEEDED_SNAPSHOTS, CARDS_PER_SNAPSHOT);
  const loadStart = Date.now();
  await page.goto(treeUrl);
  await expect(page.locator(`${card(1, 1, 1)} .view`)).toContainText('Perf root');
  await settle(page, treeId);
  console.log(`[perf] reload with ${SEEDED_SNAPSHOTS} snapshots: ${Date.now() - loadStart}ms`);

  const large = await measureEdits(page, treeId, 'large');

  // Generous bound: per-edit blocking time may not grow by more than 2x + 100ms/edit.
  expect.soft(large.blockingMs).toBeLessThanOrEqual(small.blockingMs * 2 + 100 * EDITS);

  await test.step('History slider still reaches and shows seeded versions', async () => {
    await page.locator('#app-root').click({ position: { x: 5, y: 5 } }).catch(() => {});
    await page.keyboard.press('Control+z');
    await expect(page.locator('#history-menu')).toContainText('Restore this Version');

    const slider = page.locator('#history-slider');
    const max = Number(await slider.getAttribute('max'));
    expect(max).toBeGreaterThanOrEqual(SEEDED_SNAPSHOTS);

    // Oldest version: the first seeded snapshot.
    await slider.evaluate((el: HTMLInputElement) => {
      el.value = '0';
      el.dispatchEvent(new Event('input'));
    });
    await expect(page.locator('#document')).toContainText('Seeded snapshot 0 card 0');

    // And a second, different one.
    await slider.evaluate((el: HTMLInputElement) => {
      el.value = '7';
      el.dispatchEvent(new Event('input'));
    });
    await expect(page.locator('#document')).toContainText('Seeded snapshot 7 card 0');

    await page.keyboard.press('Escape');
  });
});
