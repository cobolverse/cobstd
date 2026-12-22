// node site/check.mjs _site (see harness.mjs)
import { check } from "./harness.mjs";

await check(process.argv[2] || "_site", async (page, name, assert) => {
  const card = page.locator("#card");
  await page.waitForSelector("#card .eg");
  assert.equal(await page.locator(".drawer").count(), 6);
  const want = { DATE: /20240229/, MAP: /Y Acme Corp/, SORT: /BY 1 UNTIL I > 6[^]*DOCK080/, JSON: /\{"name":"say \\"hi\\""\}/, REGEX: /grace at navy\.mil/, STR: /alpha \+ beta/ };
  for (const [m, text] of Object.entries(want)) {
    await page.locator(`#t-${m}`).click();
    assert.match(await card.textContent(), text);
    assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth), false, `${m} is too wide`);
  }
  await page.keyboard.press("ArrowRight");
  assert.match(await card.textContent(), /COPY DATE/);
  await page.getByText("The whole reference").click();
});
