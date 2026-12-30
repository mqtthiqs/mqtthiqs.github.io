import { defineConfig } from 'astro/config';
import mdx from '@astrojs/mdx';
import sitemap from '@astrojs/sitemap';
import { satteri } from '@astrojs/markdown-satteri';
import { externalLinksPlugin } from './src/utils/satteri-external-links.mjs';

export default defineConfig({
  site: 'https://mqtthiqs.github.io',
  integrations: [mdx(), sitemap()],
  markdown: {
    processor: satteri({
      hastPlugins: [externalLinksPlugin],
    }),
  },
});
