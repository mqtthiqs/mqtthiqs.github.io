import { defineCollection } from 'astro:content';
import { file, glob } from 'astro/loaders';
import { z } from 'astro/zod';
import yaml from 'js-yaml';

const news = defineCollection({
  loader: file('src/data/news.yaml', {
    parser: (text) => {
      const items = yaml.load(text) as Array<Record<string, unknown>>;
      return items.map((item, index) => ({
        id: String(index),
        ...item,
      }));
    },
  }),
  schema: z.object({
    title: z.string(),
    date: z.coerce.date(),
    content: z.string(),
    img: z.string().optional(),
  }),
});

const releases = defineCollection({
  loader: glob({ pattern: '**/*.md', base: './src/content/releases' }),
  schema: ({ image }) =>
    z.object({
      title: z.string(),
      label: z.string(),
      date: z.coerce.date(),
      medium: z.string(),
      cover: image(),
      bandcamp: z.union([z.string(), z.number()]).optional(),
    }),
});

export const collections = { news, releases };
