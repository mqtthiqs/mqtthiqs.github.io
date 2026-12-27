import fs from 'node:fs';
import path from 'node:path';

const IGNORED_ORIGINS = new Set([
  'https://fonts.googleapis.com',
  'https://fonts.gstatic.com',
]);

// Hosts known to return 400/403/HTTP2 protocol errors to automated non-browser fetch()
const BOT_PROTECTED_HOSTS = new Set([
  'www.facebook.com',
  'facebook.com',
  'www.mixcloud.com',
  'mixcloud.com',
  'www.horizontalpitch.com',
  'www.liberation.fr',
  'fundacionmaradentro.cl',
  'sonofmarketing.com',
  'complogic.cs.mcgill.ca',
  'www.cs.mcgill.ca',
]);

function walk(dir) {
  let out = [];
  for (const entry of fs.readdirSync(dir, { withFileTypes: true })) {
    const full = path.join(dir, entry.name);
    if (entry.isDirectory()) out = out.concat(walk(full));
    else if (/\.(md|mdx|yaml|yml|astro)$/.test(entry.name)) out.push(full);
  }
  return out;
}

const files = walk(path.resolve('src'));
const urlToSources = new Map();
const malformed = [];

for (const file of files) {
  const rel = path.relative(process.cwd(), file).replace(/\\/g, '/');
  const lines = fs.readFileSync(file, 'utf8').split(/\r?\n/);

  lines.forEach((line, i) => {
    const lineNo = i + 1;

    for (const m of line.matchAll(/\[[^\]]*\]\(([^)]*)\)/g)) {
      const raw = m[1];
      if (/^\s|\s$/.test(raw) || raw.startsWith('(') || raw.includes(' ')) {
        malformed.push({ file: rel, line: lineNo, raw, reason: 'whitespace or stray parens' });
      }
      const trimmed = raw.trim();
      if (
        trimmed &&
        !trimmed.startsWith('http://') &&
        !trimmed.startsWith('https://') &&
        !trimmed.startsWith('/') &&
        !trimmed.startsWith('#') &&
        !trimmed.startsWith('mailto:')
      ) {
        malformed.push({ file: rel, line: lineNo, raw, reason: 'missing protocol or leading /' });
      }
      if (/^https?:\/\//i.test(trimmed) && !IGNORED_ORIGINS.has(trimmed)) {
        if (!urlToSources.has(trimmed)) urlToSources.set(trimmed, []);
        urlToSources.get(trimmed).push(`${rel}:${lineNo}`);
      }
    }

    for (const m of line.matchAll(/\b(?:href|src)="(https?:\/\/[^"]+)"/g)) {
      const u = m[1];
      if (IGNORED_ORIGINS.has(u)) continue;
      if (!urlToSources.has(u)) urlToSources.set(u, []);
      urlToSources.get(u).push(`${rel}:${lineNo}`);
    }
  });
}

async function checkOne(url) {
  const headers = {
    'User-Agent':
      'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36',
    Accept: 'text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8',
  };

  async function attempt(method) {
    const controller = new AbortController();
    const timer = setTimeout(() => controller.abort(), 12000);
    try {
      const res = await fetch(url, {
        method,
        headers,
        redirect: 'follow',
        signal: controller.signal,
      });
      clearTimeout(timer);
      return { status: res.status, finalUrl: res.url, error: null };
    } catch (err) {
      clearTimeout(timer);
      const cause = err.cause
        ? `${err.cause.code || ''} ${err.cause.message || ''}`.trim()
        : '';
      return { status: 0, finalUrl: url, error: cause || err.message };
    }
  }

  let result = await attempt('HEAD');
  if (
    result.status === 405 ||
    result.status === 403 ||
    result.status === 400 ||
    result.status === 501 ||
    result.status === 0
  ) {
    const getResult = await attempt('GET');
    if (getResult.status !== 0 || result.status === 0) {
      result = getResult;
    }
  }
  return result;
}

const urls = [...urlToSources.keys()];
const results = [];
const CONCURRENCY = 12;
let idx = 0;

async function worker() {
  while (idx < urls.length) {
    const current = urls[idx++];
    const res = await checkOne(current);
    results.push({ url: current, sources: urlToSources.get(current), ...res });
  }
}

await Promise.all(Array.from({ length: CONCURRENCY }, worker));

const ok = [];
const botBlocked = [];
const broken = [];

for (const r of results) {
  const host = new URL(r.url).hostname;
  if (r.status >= 200 && r.status < 400) {
    ok.push(r);
  } else if (
    r.status === 403 ||
    r.status === 429 ||
    r.status === 999 ||
    (BOT_PROTECTED_HOSTS.has(host) && (r.status === 400 || r.status === 0))
  ) {
    botBlocked.push(r);
  } else {
    broken.push(r);
  }
}

broken.sort((a, b) => a.sources[0].localeCompare(b.sources[0]));

console.log(
  `Checked ${urls.length} external URLs: ${ok.length} OK | ${botBlocked.length} bot-protected | ${broken.length} broken | ${malformed.length} malformed`,
);
for (const b of broken) {
  console.log(`  [${b.status || 'ERR'}] ${b.url} (${b.sources.join(', ')})`);
}

const outPath = process.argv[2];
if (outPath) {
  fs.mkdirSync(path.dirname(outPath), { recursive: true });
  fs.writeFileSync(
    outPath,
    JSON.stringify(
      {
        checkedAt: new Date().toISOString(),
        total: urls.length,
        okCount: ok.length,
        botBlockedCount: botBlocked.length,
        malformed,
        broken,
      },
      null,
      2,
    ),
  );
  console.log(`Wrote report to ${outPath}`);
}
