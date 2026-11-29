/* Birth-year precision: age reached during the selected calendar year. */
((root) => {
  function ageInYear(birthYear, year) {
    if (!birthYear || !year) return '';
    const birth = Number(birthYear), selected = Number(year);
    const age = selected - birth;
    return Number.isInteger(birth) && Number.isInteger(selected) && age >= 0 && age <= 110 ? age : '';
  }
  const api = {ageInYear};
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
  else root.ChessAges = api;
})(typeof window === 'undefined' ? globalThis : window);
