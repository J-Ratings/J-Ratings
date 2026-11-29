/* Shared source-credit popup. Native dialog provides Escape and focus trapping. */
document.addEventListener('DOMContentLoaded', () => {
  document.querySelectorAll('.data-sources-open').forEach(trigger => {
    const dialog = document.getElementById(trigger.getAttribute('aria-controls'));
    if (!dialog) return;
    trigger.addEventListener('click', () => dialog.showModal());
    dialog.addEventListener('close', () => trigger.focus());
  });
});
