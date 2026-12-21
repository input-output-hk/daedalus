import { getColorFromRange } from './colors';

const setRankTokens = (theme: string | undefined) => {
  const root = document.documentElement;
  if (theme) root.dataset.theme = theme;
  else delete root.dataset.theme;
  ['wash', 'pigment'].forEach((strength) => {
    [1, 2, 3, 4, 5].forEach((n) => {
      const name = `--theme-staking-rank-${strength}-${n}`;
      if (theme === 'dojo') {
        root.style.setProperty(
          name,
          strength === 'wash' ? '#ffffff' : '#000000'
        );
      } else {
        root.style.removeProperty(name);
      }
    });
  });
};

describe('getColorFromRange', () => {
  afterEach(() => setRankTokens(undefined));

  it('draws the default scale in a theme without a rank scale', () => {
    setRankTokens(undefined);
    expect(getColorFromRange(0, 100)).toBe('#1cca5b');
    expect(getColorFromRange(100, 100)).toBe('#fc602c');
    expect(getColorFromRange(0, 100, 'wash')).toBe('#1cca5b');
  });

  it('keeps the default scale for a theme that sets the tokens but is not a Dojo theme', () => {
    setRankTokens('dojo');
    document.documentElement.dataset.theme = 'light-blue';
    expect(getColorFromRange(0, 100, 'wash')).toBe('#1cca5b');
  });

  it('draws fills and text from the two scales of a Dojo theme', () => {
    setRankTokens('dojo');
    expect(getColorFromRange(0, 100, 'wash')).toBe('#ffffff');
    expect(getColorFromRange(50, 100)).toBe('#000000');
  });

  it('leaves a scale a caller passes alone', () => {
    setRankTokens('dojo');
    expect(
      getColorFromRange(0, {
        numberOfItems: 100,
        colors: ['#ff0000', '#00ff00'],
      })
    ).toBe('#ff0000');
  });

  it('returns transparent without a rank', () => {
    expect(getColorFromRange(null, 100)).toBe('transparent');
  });
});
