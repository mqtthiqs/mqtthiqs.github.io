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

const instruments = defineCollection({
  loader: glob({ pattern: '**/*.md', base: './src/content/instruments' }),
  schema: ({ image }) =>
    z.object({
      title: z.string(),
      maker: z.string(),
      kind: z.string(),
      years: z.union([z.string(), z.number()]).transform(String),
      order: z.number(),
      featured: z.boolean().default(false),
      summary: z.string(),
      role: z.string(),
      availability: z.string(),
      format: z.string().optional(),
      image: image(),
      imageAlt: z.string().optional(),
      imageFit: z.enum(['cover', 'contain']).default('cover'),
      imageCredit: z.string().optional(),
      specs: z.array(z.string()).default([]),
      links: z
        .array(
          z.object({
            label: z.string(),
            url: z.string().url(),
          })
        )
        .default([]),
    }),
});

export const collections = { news, releases, instruments };
