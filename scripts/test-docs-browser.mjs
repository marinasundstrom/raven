#!/usr/bin/env node
import assert from 'node:assert/strict';
import { createReadStream, existsSync, readFileSync, statSync, readdirSync } from 'node:fs';
import { createServer } from 'node:http';
import { dirname, extname, resolve, sep } from 'node:path';
import { chromium } from '../src/Raven.Playground/node_modules/playwright/index.mjs';

const root = resolve(process.argv[2] ?? '_site');
assert.ok(existsSync(resolve(root, 'introduction.html')), 'Build the documentation first.');
const htmlFiles = [];
const siteBytes = directory => readdirSync(directory, { withFileTypes: true }).reduce((total, entry) => {
  const path = resolve(directory, entry.name);
  if (entry.isFile() && entry.name.endsWith('.html')) htmlFiles.push(path.slice(root.length + 1).split(sep).join('/'));
  return total + (entry.isDirectory() ? siteBytes(path) : statSync(path).size);
}, 0);
assert.ok(siteBytes(root) < 1_000_000_000, 'The published Raven site must fit GitHub Pages’ 1 GB limit.');

// A symbol can be in the cross-reference map without any incoming HTML links.
const publishedHtml = new Set(htmlFiles);
const xrefs = JSON.parse(readFileSync(resolve(root, 'xref-map.json'), 'utf8'));
for (const [id, target] of Object.entries(xrefs)) {
  assert.ok(publishedHtml.has(target.split('#')[0]), `Missing cross-reference target: ${id} -> ${target}`);
}

// A toc can silently add pages. Compare the rendered reading list with the
// explicit publication list, keeping generated library APIs in their own scope.
const siteConfig = JSON.parse(readFileSync(new URL('../docs/ravendoc.json', import.meta.url), 'utf8'));
const searchIndex = JSON.parse(readFileSync(resolve(root, 'search-index.json'), 'utf8'));
const isArticle = url => !siteConfig.apis.some(api => url.startsWith(api.path + '/')) &&
  !url.startsWith('playground/') && !url.startsWith('experiments/');
const published = siteConfig.pages.map(page => page.output ?? page.source.replace(/\.md$/, '.html'));
const expected = [...published].sort();
assert.deepEqual(htmlFiles.filter(isArticle).sort(), expected, 'Every article must be an explicit public page');
assert.deepEqual(searchIndex.map(entry => entry.url).filter(isArticle).sort(), expected, 'Search covers the same articles');
assert.ok(!existsSync(resolve(root, 'lang/spec/grammar.ebnf')));
const missingDocuments = [];
for (const [index, { source }] of siteConfig.pages.entries()) {
  assert.doesNotMatch(source, /^(lang\/spec\/|compiler\/(architecture\/|runtime-|metadata-import\.md)|roadmap\.md)/,
    'Keep specification and compiler development sources in the repository');
  const pagePath = resolve(root, published[index]);
  const html = readFileSync(pagePath, 'utf8');
  for (const [, href] of html.matchAll(/<a\s[^>]*?href="([^":?#]+\.(?:md|html))(?:[?#][^"]*)?"/gi)) {
    const target = resolve(dirname(pagePath), decodeURIComponent(href));
    if (!target.startsWith(root + sep) || !existsSync(target)) {
      missingDocuments.push(`${source} links to ${href}`);
    }
  }
}
assert.deepEqual(missingDocuments, [], 'Link to a published page or the full repository URL');

const types = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.json': 'application/json', '.svg': 'image/svg+xml' };
const server = createServer((req, res) => {
  const pathname = new URL(req.url, 'http://localhost').pathname.replace(/^\/preview\//, '/');
  const path = resolve(root, '.' + decodeURIComponent(pathname));
  const file = path.endsWith(sep) || (existsSync(path) && statSync(path).isDirectory()) ? resolve(path, 'index.html') : path;
  if (!file.startsWith(root + sep) || !existsSync(file)) { res.writeHead(404).end(); return; }
  res.setHeader('Content-Type', types[extname(file)] ?? 'application/octet-stream');
  createReadStream(file).pipe(res);
});
await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
const base = `http://127.0.0.1:${server.address().port}`;
const browser = await chromium.launch();
let page = await browser.newPage();
const errors = [];
page.on('pageerror', error => errors.push(error.message));
function contrast(a, b) {
  const luminance = value => {
    const rgb = value.match(/[\d.]+/g).slice(0, 3).map(Number).map(n => n / 255).map(n => n <= .04045 ? n / 12.92 : ((n + .055) / 1.055) ** 2.4);
    return rgb[0] * .2126 + rgb[1] * .7152 + rgb[2] * .0722;
  };
  const x = luminance(a), y = luminance(b);
  return (Math.max(x, y) + .05) / (Math.min(x, y) + .05);
}
try {
  const samples = {
    xml: '<Project Sdk="Raven.Sdk" />', bash: 'echo "$HOME"', sh: 'python3 tools/verify.py', shell: 'dotnet run',
    javascript: 'const x = 1 < 2;', js: 'let x = true;', json: '{"name": "Raven"}',
    csharp: 'public class Box {}', c: 'int main(void) {}', rust: 'fn main() {}',
    sql: 'SELECT 1', http: 'GET / HTTP/1.1', ini: '[settings]', toml: 'name = "app"',
    markdown: '# Title', powershell: 'Write-Host "Hello"', neoil: '.module Example',
  };
  await page.route('**/code-samples.html', route => route.fulfill({
    contentType: 'text/html',
    body: '<script type="module" src="/site.js"></script>' +
      Object.entries(samples).map(([lang, text]) =>
        `<pre><code id="${lang}" class="language-${lang}">${text.replaceAll('<', '&lt;')}</code></pre>`).join('') +
      '<pre><code class="language-text">const x = true</code></pre>' +
      '<pre><code class="language-unknown">const x = true</code></pre><pre><code>let x = 1</code></pre>'
  }));
  await page.goto(base + '/code-samples.html');
  await page.waitForSelector('code.language-js.hljs');
  for (const [lang, text] of Object.entries(samples)) {
    const code = page.locator('code#' + lang);
    assert.equal(await code.textContent(), text, lang);
    assert.ok(await code.locator('span').count(), lang);
  }
  assert.equal(await page.locator('pre code:not(.hljs)').count(), 3);

  for (const width of [390, 1280]) {
    await page.setViewportSize({ width, height: 900 });
    for (const path of ['index.html', 'lang/spec/index.html', 'introduction.html', 'raven-for-csharp-developers.html']) {
      await page.close();
      page = await browser.newPage({ viewport: { width, height: 900 } });
      page.on('pageerror', error => errors.push(error.message));
      await page.goto(`${base}/${path}`);
      await page.locator('.skip-link').waitFor({ state: 'attached' });
      for (const theme of ['light', 'dark']) {
        await page.evaluate(theme => document.documentElement.dataset.theme = theme, theme);
        await page.waitForTimeout(250); // Allow theme styles to settle.
        assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth), false, `${path}: overflow at ${width}px`);
        if (path === 'raven-for-csharp-developers.html') {
          const inline = await page.locator('.api-content td code').first().evaluate(element => {
            const style = getComputedStyle(element);
            return { border: style.borderTopWidth, fg: style.color, bg: style.backgroundColor };
          });
          assert.equal(inline.border, '1px', 'Inline code has a visible outline');
          assert.ok(contrast(inline.fg, inline.bg) >= 4.5, `${theme}: inline code contrast`);
          const sample = await page.locator('pre code').first().evaluate(code => {
            const style = getComputedStyle(code);
            const colors = [style.color, ...Array.from(code.querySelectorAll('span'), token => getComputedStyle(token).color)];
            return { border: style.borderTopWidth, bg: getComputedStyle(code.closest('pre')).backgroundColor, colors: [...new Set(colors)] };
          });
          assert.equal(sample.border, '0px', 'Fenced code has no inner outline');
          assert.equal(sample.bg, inline.bg, 'Code samples and inline code share the theme background');
          for (const color of sample.colors) {
            assert.ok(contrast(color, sample.bg) >= 4.5, `${theme}: sample contrast for ${color}`);
          }
        }
        if (path === 'index.html') {
          const colors = await page.locator('.raven-button-primary').first().evaluate(e => ({ fg: getComputedStyle(e).color, bg: getComputedStyle(e).backgroundColor }));
          assert.ok(contrast(colors.fg, colors.bg) >= 4.5, `${theme}: primary button contrast`);
        }

      }
      await page.keyboard.press('Tab');
      assert.equal(await page.locator('.skip-link').evaluate(e => e === document.activeElement), true, `${width} ${path}: first focus ${await page.evaluate(() => document.activeElement.outerHTML.slice(0,160))}`);
      await page.keyboard.press('Enter');
      assert.equal(await page.locator('main').evaluate(e => e === document.activeElement), true);
      const samples = await page.locator('a.raven-playground-link[href*="playground/?source="]').evaluateAll(links => links.map(a => ({ href: a.href, source: a.parentElement.previousElementSibling?.querySelector('code')?.textContent })));
      for (const { href, source } of samples) {
        assert.ok(source?.trim(), `${path}: sample source is visible`);
        assert.equal(Buffer.from(new URL(href).searchParams.get('source'), 'base64url').toString(), source, `${path}: playground receives the displayed code`);
      }
    }
  }
  await page.setViewportSize({ width: 390, height: 900 });
  await page.goto(`${base}/lang/spec/index.html`);
  const browse = page.getByRole('button', { name: 'Browse documentation', exact: true });
  await browse.click();
  await page.locator('#api-browser').waitFor({ state: 'visible' });
  await page.keyboard.press('Escape');
  assert.equal(await browse.getAttribute('aria-expanded'), 'false');
  const reference = readFileSync(new URL('../docs/lang/reference/index.md', import.meta.url), 'utf8');
  const topicCount = reference.match(/\bdata-reference-topic\b/g)?.length ?? 0;
  assert.ok(topicCount > 0, 'The language reference declares topics');
  const visibleTopics = page.locator('[data-reference-topic]:visible');
  assert.equal(await visibleTopics.count(), topicCount, 'All reference topics are initially visible');
  const query = page.locator('#reference-query');
  await query.fill('nullable');
  assert.ok(await visibleTopics.count() > 0);
  assert.equal(new URL(page.url()).searchParams.get('q'), 'nullable');
  await query.fill('no-such-raven-feature');
  assert.equal(await visibleTopics.count(), 0);
  const clear = page.getByRole('button', { name: 'Clear', exact: true });
  await clear.focus();
  await page.keyboard.press('Enter');
  assert.equal(await query.inputValue(), '');
  assert.equal(await query.evaluate(e => e === document.activeElement), true);
  assert.equal(await visibleTopics.count(), topicCount, 'Clearing the filter restores all reference topics');
  await page.goto(`${base}/index.html`);
  const searchToggle = page.getByRole('button', { name: 'Search site', exact: true });
  await searchToggle.click();
  const search = page.getByRole('searchbox', { name: 'Search documentation and APIs' });
  assert.equal(await search.evaluate(e => e === document.activeElement), true);
  await search.fill('Optional');
  await page.locator('.site-search-results a').first().waitFor();
  assert.ok(await page.locator('.site-search-results a[href*="libraries/raven-core/"]').count() > 0);
  await page.mouse.click(3, 890);
  assert.equal(await searchToggle.getAttribute('aria-expanded'), 'true');
  await search.focus();
  await page.keyboard.press('Escape');
  assert.equal(await searchToggle.getAttribute('aria-expanded'), 'false');
  await searchToggle.click();
  assert.equal(await search.inputValue(), 'Optional');
  await search.fill('no-such-raven-site-search-result');
  await page.getByText('No results.', { exact: true }).waitFor();
  await page.keyboard.press('Escape');
  await page.evaluate(() => {
    window.copiedText = undefined;
    Object.defineProperty(navigator, 'clipboard', { configurable: true, value: { writeText: async text => { window.copiedText = text; } } });
  });
  const sample = page.locator('article pre > code').first();
  const expectedCode = await sample.textContent();
  const copy = page.getByRole('button', { name: 'Copy code', exact: true }).first();
  await copy.click();
  assert.equal(await page.evaluate(() => window.copiedText), expectedCode);
  assert.equal(await copy.textContent(), 'Copied');
  await page.evaluate(() => Object.defineProperty(navigator, 'clipboard', { configurable: true, value: { writeText: async () => { throw new Error('denied'); } } }));
  await copy.click();
  assert.equal(await copy.textContent(), 'Retry');
  for (const path of ['libraries/raven-core/System/Optional%601/index.html', 'libraries/raven-macros/Raven/Macros/index.html']) {
    await page.goto(`${base}/${path}`);
    assert.ok(await page.locator('header a').evaluateAll(links => links.some(a => new URL(a.href).pathname === '/libraries/index.html')), 'API shares website navigation');
    assert.equal(await page.locator('.api-namespace .api-namespace').count(), 0, 'Namespaces are flat');
    const block = page.locator('pre.with-copy-code').first();
    if (await block.count()) {
      const layout = await block.evaluate(pre => {
        const code = pre.querySelector('code');
        const before = code.getBoundingClientRect().top;
        const position = getComputedStyle(pre.parentElement.querySelector('.copy-code')).position;
        pre.classList.remove('with-copy-code');
        const after = code.getBoundingClientRect().top;
        pre.classList.add('with-copy-code');
        return { before, after, position };
      });
      assert.equal(layout.position, 'absolute');
      assert.equal(layout.before, layout.after, 'Copy control does not push code downward');
    }
  }
  await page.setViewportSize({ width: 1100, height: 720 });
  await page.goto(`${base}/libraries/raven-codeanalysis/Raven/CodeAnalysis/Compilation/index.html`);
  const outlineLinks = page.locator('#page-outline-links a');
  assert.ok(await outlineLinks.count() > 1, 'API page has multiple sections');
  const currentOutlineLink = page.locator('#page-outline-links [aria-current="location"]');
  await currentOutlineLink.waitFor({ state: 'visible' });
  assert.equal(await currentOutlineLink.getAttribute('href'), await outlineLinks.first().getAttribute('href'));
  assert.notEqual(await currentOutlineLink.evaluate(link => getComputedStyle(link).boxShadow), 'none',
    'The active API section has a visible marker');
  await page.evaluate(() => window.scrollTo({ top: document.documentElement.scrollHeight, behavior: 'instant' }));
  await page.locator('#page-outline-links a:last-child[aria-current="location"]').waitFor({ state: 'visible' });
  assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth), false);

  // Raven's .NET library uses the same extension presentation as other targets.
  for (const width of [390, 1280]) {
    await page.setViewportSize({ width, height: 900 });
    await page.goto(`${base}/libraries/raven-core/System/Linq/index.html`);
    assert.ok(await page.getByRole('heading', { name: 'Type extensions', exact: true }).count());
    const extension = page.locator('article a').filter({ hasText: /^EnumerableOption/ }).first();
    const extensionUrl = await extension.evaluate(anchor => anchor.href);
    await page.goto(extensionUrl);
    const article = page.locator('article');
    assert.match(await article.innerText(), /Type extension/i);
    assert.match(await article.innerText(), /Assembly:\s*Raven.Core/);
    assert.match(await article.innerText(), /Namespace:\s*System.Linq/);
    assert.match(await article.innerText(), /extension EnumerableOption<T> for IEnumerable<T>/);
    const copyOverlap = await article.locator('pre.api-signature').first().evaluate(pre => {
      const button = pre.parentElement.querySelector('.copy-code').getBoundingClientRect();
      const range = document.createRange();
      range.selectNodeContents(pre.querySelector('code'));
      return [...range.getClientRects()].some(rect => rect.width > 0 && rect.height > 0 &&
        rect.left < button.right && rect.right > button.left && rect.top < button.bottom && rect.bottom > button.top);
    });
    assert.equal(copyOverlap, false, `Copy does not obscure the declaration at ${width}px`);
    assert.ok(await article.locator('#receiver').count());
    assert.ok(await article.locator('a[href="#type-parameters"]').count());
    const headings = await article.locator('h2').allTextContents();
    assert.ok(headings.indexOf('Receiver') < headings.indexOf('Type parameters'));
    for (const theme of ['light', 'dark']) {
      await page.evaluate(theme => document.documentElement.dataset.theme = theme, theme);
      assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth), false,
        `${theme}: .NET generic extension fits ${width}px`);
    }
    // A non-generic primitive extension must also retain its receiver and methods.
    await page.goto(`${base}/libraries/raven-core/System/Int32Extensions/index.html`);
    assert.equal(await page.getByRole('heading', { name: 'Receiver', exact: true }).count(), 1);
    assert.ok(await page.locator('article a[href*="method_Parse"]').count());
  }
  // Copy controls stay at the visible edge while the code itself scrolls.
  await page.setViewportSize({ width: 390, height: 900 });
  await page.goto(`${base}/raven-for-csharp-developers.html`);
  const scrollingCode = page.locator('pre.with-copy-code').first();
  const copyBounds = await scrollingCode.evaluate(pre => {
    pre.querySelector('code').textContent += '\n' + 'long example '.repeat(60);
    const button = pre.parentElement.querySelector('.copy-code');
    const before = button.getBoundingClientRect();
    pre.scrollLeft = 120;
    const after = button.getBoundingClientRect();
    return { before: before.x, after: after.x, scroll: pre.scrollLeft, right: after.right, edge: pre.getBoundingClientRect().right };
  });
  assert.ok(copyBounds.scroll > 0, 'Code sample scrolled horizontally');
  assert.equal(copyBounds.before, copyBounds.after, 'Copy button stays fixed while code scrolls');
  assert.ok(copyBounds.edge - copyBounds.right < 16, 'Copy button stays at the visible right edge');
  for (const width of [390, 768, 980]) {
    await page.setViewportSize({ width, height: 900 });
    const menu = page.getByRole('button', { name: 'Main menu', exact: true });
    assert.equal(await menu.isVisible(), true);
    assert.equal(await page.locator('.site-navigation').isVisible(), false);
    assert.equal(await page.getByRole('button', { name: 'Search site', exact: true }).isVisible(), true);
    assert.equal(await page.locator('.theme-menu > summary').isVisible(), true);
    await menu.focus();
    await page.keyboard.press('Enter');
    assert.equal(await menu.getAttribute('aria-expanded'), 'true');
    await page.keyboard.press('Tab');
    assert.equal(await page.locator('.site-navigation').evaluate(nav => nav.contains(document.activeElement)), true);
    await page.keyboard.press('Escape');
    assert.equal(await menu.getAttribute('aria-expanded'), 'false');
    assert.equal(await menu.evaluate(e => e === document.activeElement), true);
    await menu.click();
    await page.locator('footer').click({ position: { x: 4, y: 4 } });
    assert.equal(await menu.getAttribute('aria-expanded'), 'false');
  }
  await page.setViewportSize({ width: 1280, height: 900 });
  assert.equal(await page.getByRole('button', { name: 'Main menu', exact: true }).isVisible(), false);
  assert.equal(await page.locator('.site-navigation').isVisible(), true);
  await page.goto(`${base}/libraries/raven-macros/index.html`);
  const macroNavigation = page.locator('.api-navigation-panel');
  assert.ok(await macroNavigation.locator('a[href$="macro_Quote.html"]').count() > 0, 'Macro-only library is navigable');
  assert.ok(await macroNavigation.locator('summary[title="Raven.Macros"]').count() > 0, 'Macro namespace is listed');
  await page.setViewportSize({ width: 1280, height: 900 });
  await page.goto(`${base}/libraries/raven-core/System/Linq/EnumerableOption%601/index.html?inherited=false`);
  assert.ok((await page.locator('article pre code').first().textContent()).includes('extension EnumerableOption<T> for IEnumerable<T>'));
  assert.equal(await page.locator('#show-inherited-members').count(), 0, 'Type extensions have no inherited-member toggle');
  assert.ok(!(await page.locator('article').textContent()).includes('Inheritance:'));
  await page.locator('#member-grouping').selectOption('declaringType');
  assert.ok(await page.locator('.member-card:visible').count() > 0, 'Extension member grouping works without inheritance controls');
  await page.goto(`${base}/raven-for-csharp-developers.html`);
  const currentSection = page.locator('.documentation-nav-section').filter({ has: page.locator('a[aria-current="page"]') }).first();
  assert.equal(await currentSection.evaluate(e => e.open), true, 'Current reading section opens automatically');
  await currentSection.locator(':scope > summary').click();
  assert.equal(await currentSection.evaluate(e => e.open), false);
  await currentSection.locator(':scope > summary').focus();
  await page.keyboard.press('Enter');
  assert.equal(await currentSection.evaluate(e => e.open), true, 'Reading sections support keyboard toggling');
  // Follow real sidebar links across physical folders: the reading hierarchy stays stable.
  const readingRoutes = [
    '/learn.html', '/getting-started.html', '/raven-for-csharp-developers.html',
    '/lang/features/macros.html', '/lang/domain-modeling.html',
    '/workloads/web-api.html', '/showcases/web-api.html',
    '/compiler/raven-compiler.html', '/compiler/analyzers/configuration.html',
    '/libraries/index.html', '/compiler/raven-core-library.html', '/macro-authoring.html',
    '/status.html'
  ];
  const followLink = async link => {
    const destination = await link.evaluate(anchor => anchor.href);
    // evaluateAll does not wait for elements: await the new document before
    // comparing navigation trees, including on slower CI/browser responses.
    await Promise.all([
      page.waitForURL(destination, { waitUntil: 'domcontentloaded' }),
      link.click()
    ]);
  };
  const readingLinks = async () => page.locator('.documentation-navigation a').evaluateAll(links =>
    links.map(a => new URL(a.href).pathname + new URL(a.href).hash));
  const hierarchy = await readingLinks();
  for (const route of readingRoutes) {
    const href = await page.locator('.documentation-navigation a').evaluateAll((links, path) =>
      links.find(a => new URL(a.href).pathname === path && !new URL(a.href).hash)?.getAttribute('href'), route);
    assert.ok(href, `Page belongs to the reading hierarchy: ${route}`);
    const target = page.locator(`.documentation-navigation a[href="${href}"]`).first();
    for (const group of await target.locator('xpath=ancestor::details').all()) {
      if (!await group.evaluate(e => e.open)) await group.locator(':scope > summary').click();
    }
    await followLink(target);
    assert.equal(new URL(page.url()).pathname, route);
    assert.deepEqual(await readingLinks(), hierarchy, `Sidebar stays consistent on ${route}`);
    assert.ok(await page.locator('.documentation-navigation a[aria-current="page"]').count() > 0);
  }
  await page.locator('.site-navigation summary').filter({ hasText: 'API Reference' }).click();
  await followLink(page.locator('.site-navigation').getByRole('link', { name: 'Macros', exact: true }));
  assert.equal(await page.locator('h1').textContent(), 'Macros');
  assert.ok(await page.locator('.api-sidebar:not(.documentation-sidebar)').count() > 0, 'API entry intentionally changes to symbol navigation');
  await page.locator('.api-navigation-panel summary[title="Raven.Macros"]').click();
  await followLink(page.locator('.api-navigation-panel a[href$="macro_Quote.html"]'));
  assert.ok((await page.locator('article').textContent()).includes('Raven.Macros.dll'));
  const compilerType = page.locator('article a[href$="/Raven/CodeAnalysis/Macros/TokenTreeMacroContext/index.html"]').first();
  await followLink(compilerType);
  assert.equal(await page.locator('h1').textContent(), 'TokenTreeMacroContext');
  assert.ok((await page.locator('article').textContent()).includes('Raven.CodeAnalysis.dll'));
  await page.locator('.site-navigation summary').filter({ hasText: 'API Reference' }).click();
  await followLink(page.locator('.site-navigation').getByRole('link', { name: 'Compiler APIs', exact: true }));
  assert.equal(await page.locator('h1').textContent(), 'Compiler APIs');
  await page.goto(`${base}/libraries/raven-codeanalysis/Raven/CodeAnalysis/Compilation/index.html`);
  assert.equal(await page.locator('h1').textContent(), 'Compilation');
  const sourceLinks = await page.locator('article a[href]').evaluateAll(links => links.map(link => link.href));
  assert.ok(sourceLinks.some(href =>
    /^https:\/\/github\.com\/marinasundstrom\/raven\/blob\/(?:main|[0-9a-f]{40})\/src\/Raven\.CodeAnalysis\/Compilation\.cs(?:#L[1-9]\d*)?$/.test(href)),
    'Compilation links to its C# declaration on main or at a pinned source revision');
  await page.locator('[data-navigation-loaded="true"]').waitFor();
  assert.equal(await page.locator('#api-browser a[href*="BinderReentryInstrumentation/Snapshot/"]').count(), 0,
    'Nested types are reached through the containing type, not sidebar branches');
  assert.ok((await page.locator('article').textContent()).includes('Raven.CodeAnalysis.dll'));
  await page.evaluate(() => sessionStorage.clear());
  let releaseNavigation;
  let navigationStarted;
  let navigationRequests = 0;
  const navigationPending = new Promise(resolve => { navigationStarted = resolve; });
  const navigationRelease = new Promise(resolve => { releaseNavigation = resolve; });
  await page.route('**/api-navigation.html*', async route => {
    navigationRequests++;
    navigationStarted();
    await navigationRelease;
    await route.continue();
  });
  await page.goto(`${base}/preview/libraries/raven-codeanalysis/Raven/CodeAnalysis/Compilation/index.html`);
  await navigationPending;
  const pendingPanel = page.locator('[data-navigation-src]');
  assert.equal(await pendingPanel.evaluate(element => getComputedStyle(element).visibility), 'hidden',
    'Do not flash the fallback menu while the shared tree is loading');
  const sidebarHeight = (await page.locator('#api-browser').boundingBox()).height;
  releaseNavigation();
  await page.locator('[data-navigation-loaded="true"]').waitFor();
  assert.equal(await pendingPanel.evaluate(element => getComputedStyle(element).visibility), 'visible');
  assert.ok(Math.abs((await page.locator('#api-browser').boundingBox()).height - sidebarHeight) < 1,
    'Loading the menu preserves the sidebar height');
  assert.ok(await page.locator('#api-browser details[open] a[aria-current]').count(), 'Shared tree opens the active namespace');
  await page.locator('#navigation-filter').fill('SemanticModel');
  const sharedType = page.locator('#api-browser a[title="SemanticModel"]');
  assert.ok((await sharedType.getAttribute('href')).includes('/preview/libraries/raven-codeanalysis/'));
  await followLink(sharedType);
  await page.locator('[data-navigation-loaded="true"]').waitFor();
  assert.equal(await page.locator('h1').textContent(), 'SemanticModel');
  assert.equal(navigationRequests, 1, 'Subsequent pages restore the shared tree from session cache');
  await page.unroute('**/api-navigation.html*');
  await page.evaluate(() => sessionStorage.clear());
  await page.route('**/api-navigation.html*', route => route.abort());
  await page.goto(`${base}/libraries/raven-codeanalysis/Raven/CodeAnalysis/Compilation/index.html`);
  await page.locator('[data-navigation-loaded="true"]').waitFor();
  assert.ok(await page.locator('#api-browser a[title="Raven.CodeAnalysis"]').count(), 'Namespace fallback survives a failed navigation request');
  assert.equal(await page.locator('#api-browser a[title="SemanticModel"]').count(), 0);
  assert.equal(await page.locator('[data-navigation-src]').evaluate(element => getComputedStyle(element).visibility), 'visible');
  await page.unroute('**/api-navigation.html*');
  await followLink(page.locator('.site-navigation').getByRole('link', { name: 'Getting started', exact: true }));
  assert.deepEqual(await readingLinks(), hierarchy, 'Returning from API restores the documentation hierarchy');
  await followLink(page.locator('.site-navigation').getByRole('link', { name: 'Language reference', exact: true }));
  const referenceHierarchy = await readingLinks();
  assert.notDeepEqual(referenceHierarchy, hierarchy, 'Reference has an intentional separate hierarchy');
  assert.equal(await page.locator('#api-browser-heading').textContent(), 'Language reference');
  // Topics on the same page still need distinct, working destinations.
  for (const route of referenceHierarchy) {
    const [path, fragment] = route.split('#');
    if (!fragment) continue;
    const html = readFileSync(resolve(root, '.' + path), 'utf8');
    assert.ok(html.includes(`id="${decodeURIComponent(fragment)}"`), `Missing reference heading: ${route}`);
  }
  assert.ok(referenceHierarchy.includes('/lang/spec/neoclr-features.html#associated-types'));
  for (const route of ['/lang/spec/functions.html', '/lang/spec/type-system.html', '/lang/spec/neoclr-features.html']) {
    const href = await page.locator('.documentation-navigation a').evaluateAll((links, path) =>
      links.find(a => new URL(a.href).pathname === path && !new URL(a.href).hash)?.getAttribute('href'), route);
    const target = page.locator(`.documentation-navigation a[href="${href}"]`).first();
    for (const group of await target.locator('xpath=ancestor::details').all())
      if (!await group.evaluate(e => e.open)) await group.locator(':scope > summary').click();
    await followLink(target);
    assert.deepEqual(await readingLinks(), referenceHierarchy, 'Reference hierarchy stays stable');
  }
  const selectedTopic = page.locator('.documentation-navigation a[aria-current]');
  assert.equal(await selectedTopic.count(), 1, 'Only one entry represents the current topic');
  await page.locator('.documentation-navigation a[href$="#native-self-contracts"]').click();
  await page.locator('.documentation-navigation a[aria-current][href$="#native-self-contracts"]').waitFor();
  assert.equal(await selectedTopic.count(), 1);
  await page.locator('article #associated-types').evaluate(heading => heading.scrollIntoView());
  await page.locator('.documentation-navigation a[aria-current][href$="#associated-types"]').waitFor();
  assert.equal(await selectedTopic.count(), 1);
  await page.locator('.documentation-navigation a[href$="#nominal-callable-declarations"]').click();
  await page.locator('.documentation-navigation a[aria-current][href$="#nominal-callable-declarations"]').waitFor();
  assert.equal(await selectedTopic.count(), 1);
  await page.setViewportSize({ width: 390, height: 900 });
  await page.goto(`${base}/lang/spec/target-support.html`);
  const comparison = page.locator('article table');
  assert.deepEqual(await comparison.locator('th').allTextContents(), ['Feature', '.NET', 'neoCLR']);
  assert.ok(await comparison.evaluate(table => table.scrollWidth <= table.clientWidth));
  await comparison.locator('a[href$="#native-self-contracts"]').click();
  await page.waitForFunction(() => {
    const heading = document.getElementById('native-self-contracts');
    const active = document.querySelector('.documentation-navigation a[aria-current]');
    return active?.hash === location.hash &&
      Math.abs(heading.getBoundingClientRect().top - parseFloat(getComputedStyle(heading).scrollMarginTop)) < 2;
  });
  assert.deepEqual(await selectedTopic.allTextContents(), ['Self']);
  // The site menu, document browser and page outline have distinct scopes.
  const readingBar = page.locator('.reading-bar');
  const jump = readingBar.getByRole('button', { name: 'On this page' });
  const mobileOutline = readingBar.locator('#page-outline-links');
  const header = await page.locator('.site-header').boundingBox();
  assert.ok(Math.abs((await readingBar.boundingBox()).y - header.height) < 1);
  await jump.click();
  assert.equal(await mobileOutline.locator('[aria-current]').getAttribute('href'), '#native-self-contracts');
  await page.keyboard.press('Tab');
  assert.ok(await mobileOutline.locator('a:focus').count());
  await page.keyboard.press('Escape');
  assert.ok(await jump.evaluate(button => button === document.activeElement));
  assert.ok(await mobileOutline.isHidden());
  await jump.click();
  await page.locator('.site-menu-toggle').click();
  assert.ok(await mobileOutline.isHidden());
  await page.keyboard.press('Escape');
  await jump.click();
  await mobileOutline.locator('a[href="#associated-types"]').click();
  await page.waitForFunction(() => {
    const heading = document.getElementById('associated-types');
    return location.hash === '#associated-types' &&
      Math.abs(heading.getBoundingClientRect().top - parseFloat(getComputedStyle(heading).scrollMarginTop)) < 2;
  });
  assert.ok(await mobileOutline.isHidden());
  await browse.click();
  await page.locator('.documentation-navigation a[href$="#native-self-contracts"]').click();
  await page.locator('#api-browser').waitFor({ state: 'hidden' });
  await page.setViewportSize({ width: 820, height: 900 });
  assert.ok(await browse.isHidden());
  await page.locator('#api-browser').waitFor({ state: 'visible' });
  await jump.click();
  assert.ok(await mobileOutline.isVisible());
  await page.setViewportSize({ width: 1280, height: 900 });
  await page.locator('.page-outline #page-outline-links').waitFor();
  assert.ok(await readingBar.isHidden());
  assert.equal(await page.locator('#page-outline-links').count(), 1);
  await followLink(page.locator('.site-navigation').getByRole('link', { name: 'Getting started', exact: true }));
  assert.deepEqual(await readingLinks(), hierarchy);
  assert.equal(await page.locator('#api-browser-heading').textContent(), 'Getting started');
  await page.setViewportSize({ width: 390, height: 900 });
  await page.goto(`${base}/raven-for-csharp-developers.html`);
  await page.addStyleTag({ content: 'article table { font-family: monospace; font-size: 18px; }' });
  assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth), false, 'Wide table typography stays inside the mobile article');
  const table = page.getByRole('table').first();
  assert.ok(await table.evaluate(e => { e.scrollLeft = 30; return e.scrollLeft > 0; }), 'Wide tables remain scrollable');
  await page.goto(`${base}/libraries/raven-codeanalysis/Raven/CodeAnalysis/Compilation/index.html`);
  await page.locator('[data-navigation-loaded="true"]').waitFor({ state: 'attached' });
  await page.locator('.api-browser-toggle').click();
  for (const height of [900, 650]) {
    await page.setViewportSize({ width: 390, height });
    const drawer = await page.locator('#api-browser').boundingBox();
    assert.ok(Math.abs(drawer.y) < 1 && Math.abs(drawer.height - height) < 1,
      'The shared API drawer fills the mobile viewport, including after resizing');
  }
  await page.keyboard.press('Escape');
  assert.deepEqual(errors, []);
  console.log('Documentation browser checks passed: responsive layout, contrast, keyboard navigation, reference search, and example links.');
} finally {
  await browser.close();
  await new Promise(resolve => server.close(resolve));
}
