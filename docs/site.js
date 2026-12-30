// Keeps the app exactly one viewport tall beneath the header so the guide content sits below the fold.
(function(){function s(){var h=document.querySelector('body>header');if(h)document.documentElement.style.setProperty('--qs-hdr',h.offsetHeight+'px')}
s();addEventListener('resize',s);addEventListener('load',s);if(window.ResizeObserver){var h=document.querySelector('body>header');if(h)new ResizeObserver(s).observe(h)}})();
