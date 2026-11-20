#!/usr/bin/env node
// Downloads VRL JSON files using a real browser session (bypasses Cloudflare).
// Reads VRL_EMAIL and VRL_PASSWORD from environment variables.
// Usage: node code/download_vrl.js
// Called from R via: system2("node", "code/download_vrl.js")

const { chromium } = require('/Users/josephloffredo/.npm/_npx/9833c18b2d85bc59/node_modules/playwright');
const fs = require('fs');
const path = require('path');

const OUT_DIR = path.join(__dirname, '..', 'data', 'vrl_cache');
const BASE_URL = 'https://tracker.votingrightslab.org';
const MIN_YEAR = 2021;

async function run() {
  const email = process.env.VRL_EMAIL;
  const password = process.env.VRL_PASSWORD;

  if (!email || !password) {
    console.error('ERROR: VRL_EMAIL and VRL_PASSWORD must be set in environment');
    process.exit(1);
  }

  fs.mkdirSync(OUT_DIR, { recursive: true });
  const failed = [];

  const browser = await chromium.launch({
    headless: false,
    executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome'
  });
  const context = await browser.newContext({
    userAgent: 'Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/145.0.0.0 Safari/537.36'
  });
  const page = await context.newPage();

  // Bypass webdriver detection
  await page.addInitScript(() => {
    Object.defineProperty(navigator, 'webdriver', { get: () => undefined });
  });

  // Log in
  console.log('Logging in...');
  await page.goto(`${BASE_URL}/login`, { waitUntil: 'load', timeout: 60000 });
  await page.waitForTimeout(5000);
  // The page also has a hidden sign-up form with the same placeholders;
  // scope everything to the form whose submit button says "Log in"
  const loginForm = page.locator('form:has(button:has-text("Log in"))');
  await loginForm.locator('input[type="email"]').fill(email);
  await loginForm.locator('input[type="password"]').fill(password);
  // A newsletter modal overlays the page; Enter submits without a pointer click
  await loginForm.locator('input[type="password"]').press('Enter');
  await page.waitForTimeout(8000);
  console.log('After login, URL:', page.url());
  if (page.url().includes('/login')) {
    console.log('WARNING: still on login page; continuing with public data');
  }

  // Years come from VRL's own index so new sessions are picked up automatically
  const yearsJson = await page.evaluate(async (u) => {
    const r = await fetch(u, { credentials: 'include' });
    return r.ok ? r.text() : null;
  }, `${BASE_URL}/storage/bills-years_available.json`);
  let YEARS;
  try {
    YEARS = JSON.parse(yearsJson).data.filter(y => y >= MIN_YEAR).sort();
  } catch (e) {
    console.error('FAILED to fetch bills-years_available.json');
    process.exit(1);
  }
  console.log('Years available:', YEARS.join(', '));

  // Download each year's bills file
  for (const year of YEARS) {
    const url = `${BASE_URL}/storage/bills-${year}.json`;
    console.log(`Fetching ${url}...`);
    const data = await page.evaluate(async (u) => {
      const r = await fetch(u, { credentials: 'include' });
      return r.ok ? r.text() : null;
    }, url);

    // A Cloudflare challenge page is HTML with status 200
    if (data && data.trimStart().startsWith('{')) {
      fs.writeFileSync(path.join(OUT_DIR, `bills-${year}.json`), data);
      console.log(`  Saved bills-${year}.json (${data.length} chars)`);
    } else {
      console.error(`  FAILED to fetch bills-${year}.json`);
      failed.push(`bills-${year}.json`);
    }
  }

  // Tag dictionary and bill-tag links (bills files no longer embed tags)
  for (const f of ['tags.json', 'legislation_tags.json']) {
    console.log(`Fetching ${f}...`);
    const data = await page.evaluate(async (u) => {
      const r = await fetch(u, { credentials: 'include' });
      return r.ok ? r.text() : null;
    }, `${BASE_URL}/storage/${f}`);
    if (data && data.trimStart().startsWith('{')) {
      fs.writeFileSync(path.join(OUT_DIR, f), data);
      console.log(`  Saved ${f} (${data.length} chars)`);
    } else {
      console.error(`  FAILED to fetch ${f}`);
      failed.push(f);
    }
  }

  await browser.close();
  if (failed.length) {
    console.error(`FAILED downloads: ${failed.join(', ')}`);
    process.exit(1);
  }
  console.log('Done.');
}

run().catch(err => {
  console.error('Fatal error:', err.message);
  process.exit(1);
});
