import { getCollection } from 'astro:content';

export async function getSortedReleases() {
  return (await getCollection('releases')).sort(
    (a, b) => b.data.date.getTime() - a.data.date.getTime()
  );
}

export async function getSortedInstruments() {
  return (await getCollection('instruments')).sort(
    (a, b) => a.data.order - b.data.order
  );
}

export async function getSortedNews() {
  return (await getCollection('news')).sort(
    (a, b) =>
      b.data.date.getTime() - a.data.date.getTime() ||
      Number(a.id) - Number(b.id)
  );
}
