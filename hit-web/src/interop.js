// Persists to localStorage under the 'hit' key

export const flags = async () => {
  try {
    const raw = localStorage.getItem('hit');
    return raw ? JSON.parse(raw) : {};
  } catch {
    return {};
  }
};

export const onReady = ({ app }) => {
  const sendToLocalStorage = app?.ports?.sendToLocalStorage;

  if (sendToLocalStorage?.subscribe) {
    sendToLocalStorage.subscribe(({ key, value }) => {
      try {
        if (value === null) {
          localStorage.removeItem(key);
        } else {
          localStorage.setItem(key, JSON.stringify(value));
        }
      } catch {
        // Ignore localStorage errors
      }
    });
  }
};
