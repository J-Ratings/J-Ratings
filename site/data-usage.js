/* One shared reuse notice across the site. Loaded with defer. */
(() => {
  if (document.getElementById('data-usage-dialog')) return;
  const footer = document.createElement('div');
  footer.className = 'data-usage-footer';
  footer.innerHTML = '<button class="data-sources-open" type="button" aria-haspopup="dialog" aria-controls="data-usage-dialog">Using J-Ratings data</button>';
  (document.querySelector('main') || document.body).append(footer);

  const dialog = document.createElement('dialog');
  dialog.id = 'data-usage-dialog';
  dialog.className = 'data-sources-dialog';
  dialog.setAttribute('aria-labelledby', 'data-usage-title');
  dialog.innerHTML = `
    <form method="dialog"><button class="data-sources-close" aria-label="Close data usage notice" autofocus>×</button></form>
    <h2 id="data-usage-title">Using J-Ratings data</h2>
    <p>You’re welcome to use and share J-Ratings ratings and charts, provided you credit <a href="https://jratings.org/">J-Ratings</a> and link back to this website.</p>
    <p>For bulk downloads, please contact <a href="mailto:jratingscontact@gmail.com">jratingscontact@gmail.com</a>.</p>
    <p>Third-party data remains subject to its original licences.</p>`;
  document.body.append(dialog);
})();
