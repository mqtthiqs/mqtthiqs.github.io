import type { APIRoute } from 'astro';
import { marked } from 'marked';
import { SITE } from '../data/site';
import { getSortedNews } from '../utils/collections';
import { newsAnchor, stripHtml } from '../utils/news';

function escapeXml(str: string): string {
  return str
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;')
    .replace(/'/g, '&apos;');
}

function absolutizeLinks(html: string, origin: string): string {
  return html.replace(/href="(\/[^"]*)"/g, (_m, path: string) => `href="${origin}${path}"`);
}

export const GET: APIRoute = async ({ site }) => {
  const origin = (site?.toString() ?? 'https://mqtthiqs.github.io').replace(/\/$/, '');
  const feedUrl = `${origin}/rss.xml`;
  const newsUrl = `${origin}/news/`;
  const news = await getSortedNews();

  const itemsXml = news
    .map((post) => {
      const titleHtml = marked.parseInline(post.data.title) as string;
      const plainTitle = stripHtml(titleHtml);
      const bodyHtml = absolutizeLinks(marked.parse(post.data.content) as string, origin).trim();
      const anchor = newsAnchor(post.data.date, post.data.title);
      const itemLink = `${newsUrl}#${anchor}`;
      const pubDate = post.data.date.toUTCString();

      return [
        '    <item>',
        `      <title>${escapeXml(plainTitle)}</title>`,
        `      <link>${escapeXml(itemLink)}</link>`,
        `      <guid isPermaLink="true">${escapeXml(itemLink)}</guid>`,
        `      <pubDate>${pubDate}</pubDate>`,
        `      <description><![CDATA[${bodyHtml}]]></description>`,
        '    </item>',
      ].join('\n');
    })
    .join('\n');

  const lastBuildDate = (news[0]?.data.date ?? new Date()).toUTCString();

  const xml = [
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<rss version="2.0" xmlns:atom="http://www.w3.org/2005/Atom">',
    '  <channel>',
    `    <title>${escapeXml(`${SITE.name} — News`)}</title>`,
    `    <link>${newsUrl}</link>`,
    `    <description>${escapeXml(SITE.description)}</description>`,
    '    <language>en</language>',
    `    <lastBuildDate>${lastBuildDate}</lastBuildDate>`,
    `    <atom:link href="${feedUrl}" rel="self" type="application/rss+xml" />`,
    itemsXml,
    '  </channel>',
    '</rss>',
    '',
  ].join('\n');

  return new Response(xml, {
    headers: {
      'Content-Type': 'application/rss+xml; charset=utf-8',
    },
  });
};
