export const SITE = {
  name: 'Matthias Puech',
  email: 'matthias.puech@gmail.com',
  description:
    'Matthias Puech — composer, instrument designer, and researcher. R&D lead at INA GRM (GRM Tools Atelier), Eurorack designer, and electronic musician.',
} as const;

export const SECTION_COLORS = {
  home: '#3F5C45',
  news: '#E03E1A',
  about: '#0F8A5F',
  music: '#0077A8',
  instruments: '#2E47D4',
  academia: '#9E2278',
  press: '#D47200',
} as const;

export type SectionId = keyof typeof SECTION_COLORS;

export interface NavItem {
  id: Exclude<SectionId, 'home'>;
  href: string;
  label: string;
  key: string;
  color: string;
  matches: (pathname: string) => boolean;
}

export const NAV_ITEMS: NavItem[] = [
  {
    id: 'news',
    href: '/news/',
    label: 'News',
    key: '1',
    color: SECTION_COLORS.news,
    matches: (p) => p.startsWith('/news'),
  },
  {
    id: 'about',
    href: '/about/',
    label: 'About',
    key: '2',
    color: SECTION_COLORS.about,
    matches: (p) => p.startsWith('/about'),
  },
  {
    id: 'music',
    href: '/music/',
    label: 'Music',
    key: '3',
    color: SECTION_COLORS.music,
    matches: (p) => p.startsWith('/music') || p.startsWith('/releases'),
  },
  {
    id: 'instruments',
    href: '/instruments/',
    label: 'Instruments',
    key: '4',
    color: SECTION_COLORS.instruments,
    matches: (p) => p.startsWith('/instruments'),
  },
  {
    id: 'academia',
    href: '/academia/',
    label: 'Academia',
    key: '5',
    color: SECTION_COLORS.academia,
    matches: (p) => p.startsWith('/academia'),
  },
  {
    id: 'press',
    href: '/press/',
    label: 'Press',
    key: '6',
    color: SECTION_COLORS.press,
    matches: (p) => p.startsWith('/press'),
  },
];

export const SOCIAL_LINKS = [
  { label: 'GitHub', href: 'https://github.com/mqtthiqs' },
  { label: 'YouTube', href: 'https://www.youtube.com/channel/UC7K02QcN3yUfxS_n08W-i4A' },
  { label: 'Bandcamp', href: 'https://matthiaspuech.bandcamp.com/' },
  { label: 'Instagram', href: 'https://www.instagram.com/mqtthiqs/' },
  { label: 'Email', href: `mailto:${SITE.email}` },
] as const;
