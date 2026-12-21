import chroma from 'chroma-js';
import isNil from 'lodash/isNil';
// Ranking 001: hsla(142, 76%, 45%, 1)
// Ranking 100: hsla(15, 97%, 58%, 1)
type RangeOptions = {
  colors?: Array<any>;
  numberOfItems?: number;
  darken?: number;
  brighten?: number;
  alpha?: number;
  reverse?: boolean;
};
// A rank is drawn as a fill ('wash') or as text ('pigment'); only a theme
// that defines both scales tells them apart.
type RankStrength = 'wash' | 'pigment';
const RANK_STOPS = 5;
const RANK_SCALE_THEMES = ['dojo', 'dark-dojo'];

// The five stops a theme gives the rank scale, or undefined when the theme
// has none, in which case the default scale below is used.
const getThemeRankColors = (strength: RankStrength) => {
  if (typeof document === 'undefined' || !document.documentElement) {
    return undefined;
  }

  const root = document.documentElement;
  if (!RANK_SCALE_THEMES.includes(root.dataset.theme)) return undefined;
  const style = getComputedStyle(root);
  const colors = Array.from({ length: RANK_STOPS }, (_, i) =>
    style.getPropertyValue(`--theme-staking-rank-${strength}-${i + 1}`).trim()
  );
  return colors.every(Boolean) ? colors : undefined;
};
const defaultRangeOptions = {
  colors: ['#1cca5b', '#fc602c'],
  numberOfItems: 99,
  darken: 0,
  brighten: 0,
  alpha: 1,
  reverse: false,
};
export const getColorFromRange = (
  index: number | null | undefined,
  optionsOrNumberOfItems?: RangeOptions | number,
  strength: RankStrength = 'pigment'
) => {
  let options = {};
  let { numberOfItems } = defaultRangeOptions;

  if (typeof optionsOrNumberOfItems === 'object') {
    options = optionsOrNumberOfItems;
    // @ts-ignore ts-migrate(2339) FIXME: Property 'numberOfItems' does not exist on type '{... Remove this comment to see the full error message
    numberOfItems = options.numberOfItems || numberOfItems;
  } else if (typeof optionsOrNumberOfItems === 'number') {
    numberOfItems = optionsOrNumberOfItems;
  }

  const rangeOptions = options as RangeOptions;
  const themeColors = rangeOptions.colors
    ? undefined
    : getThemeRankColors(strength);
  const { colors, darken, brighten, alpha, reverse } = {
    ...defaultRangeOptions,
    ...(themeColors ? { colors: themeColors } : {}),
    ...rangeOptions,
  };
  const domain = [0, numberOfItems];
  if (reverse) domain.reverse();
  const scale = chroma.scale(colors).domain(domain);

  if (isNil(index)) {
    return 'transparent';
  }

  return scale(index).darken(darken).brighten(brighten).alpha(alpha).hex();
};
export const getSaturationColor = (saturation: number): string => {
  let color;

  if (saturation > 110) {
    color = 'red';
  } else if (saturation > 105) {
    color = 'orange';
  } else if (saturation > 100) {
    color = 'yellow';
  } else {
    color = 'green';
  }

  return color;
};
