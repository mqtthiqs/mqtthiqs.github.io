import { defineConfig } from 'astro/config';
import mdx from '@astrojs/mdx';
import sitemap from '@astrojs/sitemap';

export default defineConfig({
  site: 'https://mqtthiqs.github.io',
  integrations: [mdx(), sitemap()],
});
