(() => {
	try {
		const root = document.documentElement;
		if (document.hasFocus()) {
			root.classList.add('window-focused');
		}
		const theme = localStorage.getItem('theme');
		if (theme) {
			root.classList.add(`theme-${theme}`);
		}
		const appFont = localStorage.getItem('fluxer:appearance:app-font-preboot');
		const platform = navigator.userAgentData?.platform || navigator.platform || '';
		if (appFont === 'system' || (appFont === null && /^win/i.test(platform))) {
			root.classList.add('system-font');
		}
	} catch {}
})();
