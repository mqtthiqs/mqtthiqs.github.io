const SITE_ORIGIN = 'https://mqtthiqs.github.io';

export function isExternalUrl(href: string): boolean {
  if (!/^https?:\/\//i.test(href)) return false;
  try {
    return new URL(href).origin !== SITE_ORIGIN;
  } catch {
    return false;
  }
}

export function externalLinkAttrs(href: string) {
  return isExternalUrl(href)
    ? { target: '_blank', rel: 'noopener noreferrer' }
    : {};
}
