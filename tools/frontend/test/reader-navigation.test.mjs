import assert from "node:assert/strict";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";

import { chromium } from "playwright";

const repositoryRoot = path.resolve(
  path.dirname(fileURLToPath(import.meta.url)),
  "../../..",
);
const asset = (...parts) =>
  path.join(repositoryRoot, "resources/status", ...parts);
const browserChannel = process.env.LLAR_BROWSER_CHANNEL ?? "chrome";

async function addScript(page, ...parts) {
  await page.addScriptTag({ path: asset(...parts) });
}

test("Mobile article double-tap advances without hijacking controls", async (t) => {
  const browser = await chromium.launch({
    channel: browserChannel,
    headless: true,
  });
  t.after(() => browser.close());

  const context = await browser.newContext({
    viewport: { width: 390, height: 800 },
    hasTouch: true,
    isMobile: true,
    reducedMotion: "reduce",
  });
  const page = await context.newPage();
  await page.setContent(`
    <!doctype html>
    <html>
      <head><meta name="viewport" content="width=device-width, initial-scale=1"></head>
      <body class="llar-reader reader-mode-show-item">
        <main id="reader-main">
          <div id="item-content-body" class="item-content-body">
            <p id="article-copy" style="height:240px">Article copy</p>
            <a id="article-link" href="#linked">Linked copy</a>
            <button id="article-button">Action</button>
            <input id="article-input" aria-label="Article input">
            ${Array.from({ length: 10 }, (_, i) => `<p style="height:240px">Paragraph ${i}</p>`).join("")}
          </div>
        </main>
      </body>
    </html>
  `);
  await page.addStyleTag({ path: asset("llar.css") });
  await addScript(page, "jquery", "jquery.min.js");
  await addScript(page, "llar.js");
  await page.waitForFunction(() => readingNavigation.container !== null);
  await page.evaluate(() => {
    window.mobileAdvanceCount = 0;
    const advance = window.advanceReadingBlock;
    window.advanceReadingBlock = () => {
      window.mobileAdvanceCount += 1;
      return advance();
    };
  });

  const expectedScroll = await page.evaluate(
    () =>
      window.nextReadingTarget().rect.top -
      window.readingViewport(readingNavigation.container).top,
  );
  assert.ok(expectedScroll > 0);
  await page.touchscreen.tap(100, 100);
  assert.equal(await page.evaluate(() => window.mobileAdvanceCount), 0);
  await page.touchscreen.tap(100, 100);
  assert.equal(await page.evaluate(() => window.mobileAdvanceCount), 1);
  assert.equal(
    Math.round(await page.evaluate(() => scrollY)),
    Math.round(expectedScroll),
  );

  await page.evaluate(() => window.scrollTo(0, 0));
  await page.locator("#article-copy").dblclick();
  for (const selector of [
    "#article-link",
    "#article-button",
    "#article-input",
  ]) {
    await page.locator(selector).tap();
    await page.locator(selector).tap();
  }
  assert.equal(await page.evaluate(() => window.mobileAdvanceCount), 1);

  // Synthetic touch sequences cover timing and cancellation without sleeps.
  const touchGestures = await page.evaluate(() => {
    const target = document.getElementById("article-copy");
    function touch(type, time, x = 100, count = 1) {
      const touches = Array.from(
        { length: count },
        (_, identifier) =>
          new Touch({
            identifier,
            target,
            clientX: x + identifier * 10,
            clientY: 100,
          }),
      );
      const event = new TouchEvent(type, {
        bubbles: true,
        cancelable: true,
        touches: type === "touchend" || type === "touchcancel" ? [] : touches,
        changedTouches: touches,
      });
      Object.defineProperty(event, "timeStamp", { value: time });
      target.dispatchEvent(event);
    }
    const gestures = {
      "slow taps": [
        ["touchstart", 0],
        ["touchend", 50],
        ["touchstart", 500],
        ["touchend", 550],
      ],
      "long press": [
        ["touchstart", 0],
        ["touchend", 500],
        ["touchstart", 550],
        ["touchend", 600],
      ],
      "distant taps": [
        ["touchstart", 0],
        ["touchend", 50],
        ["touchstart", 100, 200],
        ["touchend", 150, 200],
      ],
      "swipe returning to origin": [
        ["touchstart", 0],
        ["touchmove", 30, 200],
        ["touchmove", 40],
        ["touchend", 50],
        ["touchstart", 100],
        ["touchend", 150],
      ],
      "canceled tap": [
        ["touchstart", 0],
        ["touchend", 50],
        ["touchstart", 100],
        ["touchcancel", 120],
        ["touchstart", 150],
        ["touchend", 200],
      ],
      "multiple fingers": [
        ["touchstart", 0],
        ["touchstart", 20, 100, 2],
        ["touchend", 50],
        ["touchstart", 100],
        ["touchend", 150],
      ],
    };
    gestures["double tap without dblclick"] = [
      ["touchstart", 0],
      ["touchend", 50],
      ["touchstart", 100],
      ["touchend", 150],
    ];
    return Object.entries(gestures).map(([name, events]) => {
      touch("touchcancel", 0);
      window.mobileAdvanceCount = 0;
      for (const event of events) touch(...event);
      return [name, window.mobileAdvanceCount];
    });
  });
  for (const [name, count] of touchGestures) {
    assert.equal(count, name === "double tap without dblclick" ? 1 : 0, name);
  }

  await page.evaluate(() => document.body.classList.add("modal-open"));
  await page.touchscreen.tap(100, 100);
  await page.touchscreen.tap(100, 100);
  assert.equal(await page.evaluate(() => window.mobileAdvanceCount), 1);

  await context.close();
});

test("Reading steps highlight the landing block, restart, and clear it", async (t) => {
  const browser = await chromium.launch({
    channel: browserChannel,
    headless: true,
  });
  t.after(() => browser.close());

  for (const reducedMotion of ["no-preference", "reduce"]) {
    const page = await browser.newPage({
      viewport: { width: 390, height: 400 },
      reducedMotion,
      colorScheme: reducedMotion === "reduce" ? "dark" : "light",
    });
    await page.setContent(`
      <body class="llar-reader">
        <div id="item-content-body" class="item-content-body">
          <p id="long" style="height:1200px">A paragraph taller than the screen.</p>
          <p id="next" style="height:240px; background:var(--llar-surface-raised)">The next paragraph.</p>
          <p style="height:800px">More text.</p>
        </div>
        <div class="reading-step-rail">
          <span class="reading-step-indicator reading-step-next"></span>
          <span class="reading-step-indicator reading-step-landing"></span>
        </div>
      </body>
    `);
    await page.addStyleTag({ path: asset("llar.css") });
    await addScript(page, "jquery", "jquery.min.js");
    await addScript(page, "llar.js");
    await page.waitForFunction(() => readingNavigation.container !== null);

    await page.keyboard.press("Space");
    assert.equal(await page.locator("#long.reading-landing-target").count(), 1);
    assert.equal(
      await page
        .locator("#long")
        .evaluate((el) => getComputedStyle(el).backgroundColor),
      "rgba(242, 113, 28, 0.22)",
    );
    if (reducedMotion === "no-preference") {
      await page.locator("#long").evaluate((el) => {
        el.getAnimations()[0].currentTime = 700;
      });
    } else {
      assert.equal(
        await page
          .locator("#long")
          .evaluate((el) => getComputedStyle(el).animationName),
        "none",
      );
    }

    await page.keyboard.press("Space");
    assert.equal(await page.locator("#long.reading-landing-target").count(), 1);
    if (reducedMotion === "no-preference") {
      assert.ok(
        await page
          .locator("#long")
          .evaluate((el) => el.getAnimations()[0].currentTime < 700),
      );
    }

    const originalBackground = await page
      .locator("#next")
      .evaluate((el) => getComputedStyle(el).backgroundColor);
    const originalHeight = await page
      .locator("#next")
      .evaluate((el) => el.offsetHeight);
    await page.evaluate(() =>
      window.scrollTo({ top: 900, behavior: "instant" }),
    );
    await page.keyboard.press("Space");
    assert.equal(await page.locator("#long.reading-landing-target").count(), 0);
    assert.equal(await page.locator("#next.reading-landing-target").count(), 1);
    assert.equal(
      await page
        .locator("#next")
        .evaluate((el) => getComputedStyle(el).backgroundColor),
      "rgba(242, 113, 28, 0.22)",
    );
    assert.equal(
      await page.locator("#next").evaluate((el) => el.offsetHeight),
      originalHeight,
    );
    if (reducedMotion === "no-preference") {
      const fadingBackground = await page.locator("#next").evaluate((el) => {
        el.getAnimations()[0].currentTime = 1500;
        return getComputedStyle(el).backgroundColor;
      });
      assert.notEqual(fadingBackground, "rgba(242, 113, 28, 0.22)");
      assert.notEqual(fadingBackground, originalBackground);
    }
    await page.waitForFunction(
      () => !document.querySelector(".reading-landing-target"),
    );
    assert.equal(
      await page
        .locator("#next")
        .evaluate((el) => getComputedStyle(el).backgroundColor),
      originalBackground,
    );
    await page.close();
  }
});

test("Mobile drawers move and restore keyboard focus", async (t) => {
  const browser = await chromium.launch({
    channel: browserChannel,
    headless: true,
  });
  t.after(() => browser.close());

  const page = await browser.newPage({ viewport: { width: 390, height: 800 } });
  await page.setContent(`
    <!doctype html>
    <html>
      <head><meta name="llar-mode" content="list-items"></head>
      <body class="llar-reader">
        <nav id="top-nav">
          <a class="reader-mobile-navigation-toggle"
             href="#groupnav"
             data-bs-toggle="collapse"
             data-bs-target="#groupnav"
             aria-controls="groupnav"
             aria-expanded="false"
             aria-label="Open Reader navigation">Menu</a>
          <a class="reader-mobile-sources-toggle"
             href="#sourcenav"
             data-bs-toggle="collapse"
             data-bs-target="#sourcenav"
             aria-controls="sourcenav"
             aria-expanded="false"
             aria-label="Open source filters">Sources</a>
        </nav>
        <nav class="collapse" id="groupnav">
          <a class="nav-link" href="/reader/group/default/all/source/all/items">All items</a>
        </nav>
        <main id="reader-main" tabindex="-1"></main>
        <nav class="collapse" id="sourcenav">
          <a class="nav-link" href="/reader/group/default/all/source/example/items">Example</a>
        </nav>
      </body>
    </html>
  `);
  await page.addStyleTag({
    path: asset("bootstrap", "css", "bootstrap.min.css"),
  });
  await addScript(page, "jquery", "jquery.min.js");
  await addScript(page, "bootstrap", "js", "bootstrap.bundle.min.js");
  await addScript(page, "llar.js");

  for (const [toggleSelector, drawerSelector] of [
    [".reader-mobile-navigation-toggle", "#groupnav"],
    [".reader-mobile-sources-toggle", "#sourcenav"],
  ]) {
    const toggle = page.locator(toggleSelector);
    const firstDestination = page
      .locator(`${drawerSelector} .nav-link`)
      .first();

    await toggle.focus();
    await page.keyboard.press("Enter");
    await page.locator(drawerSelector).waitFor({ state: "visible" });
    await assertFocused(firstDestination);
    assert.match(await toggle.getAttribute("aria-label"), /^Close /);

    await page.keyboard.press("Escape");
    await page.locator(drawerSelector).waitFor({ state: "hidden" });
    await assertFocused(toggle);
    assert.match(await toggle.getAttribute("aria-label"), /^Open /);
  }

  await page.close();
});

test("Reader list position falls back to a surviving item anchor", async (t) => {
  const browser = await chromium.launch({
    channel: browserChannel,
    headless: true,
  });
  t.after(() => browser.close());

  const page = await browser.newPage({ viewport: { width: 900, height: 500 } });
  await page.route("http://llar.test/reader/items", (route) =>
    route.fulfill({
      contentType: "text/html",
      body: `
        <!doctype html>
        <html>
          <head><meta name="llar-mode" content="list-items"></head>
          <body class="llar-reader reader-mode-list-items">
            <main id="reader-main">
              <div id="item-1" data-id="1" style="height:600px">One</div>
              <div id="item-2" data-id="2" style="height:600px">Two</div>
              <div id="item-3" data-id="3" style="height:600px">Three</div>
              <div id="item-4" data-id="4" style="height:600px">Four</div>
              <div id="item-5" data-id="5" style="height:600px">Five</div>
              <div id="item-6" data-id="6" style="height:600px">Six</div>
            </main>
          </body>
        </html>
      `,
    }),
  );
  await page.goto("http://llar.test/reader/items");
  await addScript(page, "jquery", "jquery.min.js");
  await addScript(page, "bootstrap", "js", "bootstrap.bundle.min.js");
  await addScript(page, "llar.js");

  await page.evaluate(() => window.scrollTo(0, 650));
  await page.evaluate(() => saveReaderListPosition());
  assert.equal(
    await page.evaluate(
      () => history.state.llarReaderListPosition.anchors.length,
    ),
    5,
  );

  // Simulate an unread list changing while its opened item is displayed.
  await page.locator("#item-2").evaluate((item) => item.remove());
  await page.evaluate(() => {
    // Native restoration can put the document back at the old numeric offset,
    // which is wrong once an item above the anchor has disappeared.
    window.scrollTo(0, 650);
    restoreReaderListPosition();
  });

  assert.equal(
    Math.round(
      await page
        .locator("#item-3")
        .evaluate((item) => item.getBoundingClientRect().top),
    ),
    0,
  );
  await page.close();
});

test("Reader list restores for Back and Reload; explicit refresh starts at the top", async (t) => {
  const browser = await chromium.launch({
    channel: browserChannel,
    headless: true,
  });
  t.after(() => browser.close());

  const page = await browser.newPage({ viewport: { width: 900, height: 500 } });
  let itemTwoVisible = true;

  await page.route("http://llar.test/static/jquery.js", (route) =>
    route.fulfill({
      contentType: "text/javascript",
      path: asset("jquery", "jquery.min.js"),
    }),
  );
  await page.route("http://llar.test/static/bootstrap.js", (route) =>
    route.fulfill({
      contentType: "text/javascript",
      path: asset("bootstrap", "js", "bootstrap.bundle.min.js"),
    }),
  );
  await page.route("http://llar.test/static/llar.js", (route) =>
    route.fulfill({
      contentType: "text/javascript",
      path: asset("llar.js"),
    }),
  );
  await page.route("http://llar.test/reader/item/2", (route) => {
    itemTwoVisible = false;
    return route.fulfill({
      contentType: "text/html",
      headers: { "Cache-Control": "no-store" },
      body: "<!doctype html><html><body>Item two</body></html>",
    });
  });
  await page.route("http://llar.test/reader/items", (route) =>
    route.fulfill({
      contentType: "text/html",
      headers: { "Cache-Control": "no-store" },
      body: `
        <!doctype html>
        <html>
          <head><meta name="llar-mode" content="list-items"></head>
          <body class="llar-reader reader-mode-list-items">
            <a id="reload-view" class="btn-reload-current-view" href="/reader/items">Reload</a>
            <main id="reader-main">
              <div id="item-1" data-id="1" style="height:600px">One</div>
              ${
                itemTwoVisible
                  ? '<div id="item-2" data-id="2" style="height:600px"><div style="height:100px"></div><a href="/reader/item/2">Two</a></div>'
                  : ""
              }
              <div id="item-3" data-id="3" style="height:600px">Three</div>
            </main>
            <script src="/static/jquery.js"></script>
            <script src="/static/bootstrap.js"></script>
            <script src="/static/llar.js"></script>
          </body>
        </html>
      `,
    }),
  );

  await page.goto("http://llar.test/reader/items");
  await page.evaluate(
    () =>
      new Promise((resolve) =>
        requestAnimationFrame(() => requestAnimationFrame(resolve)),
      ),
  );
  await page.evaluate(() => window.scrollTo(0, 650));
  await page.waitForTimeout(250);
  assert.equal(
    Math.round(
      await page.evaluate(() => history.state.llarReaderListPosition.scrollY),
    ),
    650,
  );

  // Link activation must flush a newer position without waiting for the
  // throttled scroll save or relying exclusively on pagehide.
  await page.evaluate(() => window.scrollTo(0, 700));
  await page.locator("#item-2 a").click();

  await page.goBack({ waitUntil: "load" });
  await page.evaluate(
    () =>
      new Promise((resolve) =>
        requestAnimationFrame(() =>
          requestAnimationFrame(() => requestAnimationFrame(resolve)),
        ),
      ),
  );
  const restored = await page.evaluate(() => ({
    itemTop: document.getElementById("item-3").getBoundingClientRect().top,
    navigationType: performance.getEntriesByType("navigation")[0]?.type,
    savedPosition: history.state?.llarReaderListPosition,
    scrollY: window.scrollY,
  }));
  assert.equal(Math.round(restored.itemTop), 0, JSON.stringify(restored));
  assert.equal(Math.round(restored.savedPosition.scrollY), 700);

  await page.locator("body").dispatchEvent("touchstart");
  await page.evaluate(() => window.scrollTo(0, 650));
  await page.reload({ waitUntil: "load" });
  await page.evaluate(
    () =>
      new Promise((resolve) =>
        requestAnimationFrame(() =>
          requestAnimationFrame(() => requestAnimationFrame(resolve)),
        ),
      ),
  );
  assert.equal(Math.round(await page.evaluate(() => window.scrollY)), 650);

  await page.locator("body").dispatchEvent("touchstart");
  await page.evaluate(() => window.scrollTo(0, 650));
  const historyLengthBeforeReload = await page.evaluate(() => history.length);
  await Promise.all([
    page.waitForNavigation({ waitUntil: "load" }),
    page.evaluate(() => document.getElementById("reload-view").click()),
  ]);
  await page.waitForTimeout(100);
  const reloaded = await page.evaluate(() => ({
    historyLength: history.length,
    navigationType: performance.getEntriesByType("navigation")[0]?.type,
    scrollY: window.scrollY,
  }));
  assert.equal(reloaded.scrollY, 0, JSON.stringify(reloaded));
  assert.equal(reloaded.navigationType, "reload");
  assert.equal(reloaded.historyLength, historyLengthBeforeReload);

  await page.close();
});

async function assertFocused(locator) {
  assert.equal(
    await locator.evaluate(
      (element) =>
        new Promise((resolve) => {
          const deadline = Date.now() + 1500;
          function checkFocus() {
            if (element === document.activeElement) resolve(true);
            else if (Date.now() >= deadline) resolve(false);
            else window.requestAnimationFrame(checkFocus);
          }
          checkFocus();
        }),
    ),
    true,
  );
}
