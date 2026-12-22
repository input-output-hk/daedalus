export const THEMES = {
  CARDANO: 'cardano',
  DARK_BLUE: 'dark-blue',
  DARK_CARDANO: 'dark-cardano',
  DARK_DOJO: 'dark-dojo',
  DOJO: 'dojo',
  FLIGHT_CANDIDATE: 'flight-candidate',
  INCENTIVIZED_TESTNET: 'incentivized-testnet',
  LIGHT_BLUE: 'light-blue',
  SHELLEY_TESTNET: 'shelley-testnet',
  YELLOW: 'yellow',
  WHITE: 'white',
};

// The themes drawn as ink on paper and dyed cloth, with textures of their own.
export const isDojoTheme = (theme: string): boolean =>
  theme === THEMES.DOJO || theme === THEMES.DARK_DOJO;
