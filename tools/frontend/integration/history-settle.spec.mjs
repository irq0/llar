import { test, expect } from "./fixtures.mjs";
import {
  openList,
  openItem,
  align,
  activate,
  listLink,
  restored,
} from "./history-helpers.mjs";

for (const action of ["Back", "list name", "Reload"]) {
  test(`${action} keeps the saved position after a late automatic scroll`, async ({
    page,
    reader,
    isMobile,
  }) => {
    await openList(page, reader);
    const before =
      action === "Reload" ? await align(page) : await openItem(page, isMobile);
    if (action === "Back") await page.goBack({ waitUntil: "commit" });
    else if (action === "Reload") await page.reload();
    else await activate(page, await listLink(page, "all", isMobile), isMobile);
    await restored(page, before);

    // Model a browser restoration that arrives after LLAR's first correction.
    await page.evaluate(() => scrollBy({ top: 900, behavior: "instant" }));
    await restored(page, before);
    // Reload before the next correction must transfer the saved anchor, not this offset.
    await page.evaluate(() => scrollBy({ top: 900, behavior: "instant" }));
    await page.reload();
    await restored(page, before);
  });
}

test("user scrolling takes over after restoration", async ({
  page,
  reader,
  isMobile,
}) => {
  await openList(page, reader);
  const before = await openItem(page, isMobile);
  await page.goBack({ waitUntil: "commit" });
  await restored(page, before);
  if (isMobile) {
    // Playwright has no touch-drag API. Start with a real tap, then apply its scroll.
    await page.touchscreen.tap(page.viewportSize().width - 1, 300);
    await page.evaluate(() => scrollBy({ top: 500, behavior: "instant" }));
  } else {
    await page.mouse.move(page.viewportSize().width / 2, 400);
    await page.mouse.wheel(0, 500);
  }
  await expect
    .poll(() => page.evaluate(() => scrollY))
    .toBeGreaterThan(before.scrollY + 200);
  const next = await page.locator(`#${before.id}`).evaluate((element) => ({
    id: element.id,
    url: location.href,
    top: element.getBoundingClientRect().top,
  }));
  await page.reload();
  await restored(page, next);
});

test("late preview layout changes preserve the restored position", async ({
  page,
  reader,
  isMobile,
}) => {
  await openList(page, reader);
  const before = await openItem(page, isMobile);
  await page.goBack({ waitUntil: "commit" });
  await restored(page, before);
  // A preview above the saved item grows after the initial restoration.
  await page
    .locator(".reader-preview-body")
    .first()
    .evaluate((element) => {
      document.documentElement.style.overflowAnchor = "none";
      element.style.minHeight = `${element.getBoundingClientRect().height + 300}px`;
    });
  await restored(page, before);
});

test("restoration releases later browser UI scrolling", async ({
  page,
  reader,
}) => {
  await openList(page, reader);
  const before = await align(page);
  await page.reload();
  await restored(page, before);
  // Model Safari's status-bar scroll-to-top, which sends no DOM input event.
  await page.waitForTimeout(1100);
  const top = await page
    .locator(`#${before.id}`)
    .evaluate((element) => element.getBoundingClientRect().top + scrollY);
  await page.evaluate(() => scrollTo({ top: 0, behavior: "instant" }));
  await restored(page, { ...before, top });
});
