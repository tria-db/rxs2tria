// double click on the fill handle of a handsontable fills down to the last
// row, as dragging to the end (built in, Handsontable 6.2.2: only as far as
// a neighbour column has values, and not if any cell below has a value);
// call in the table's afterInit hook
function fillToLastRow(hot) {
  hot.getPlugin('autofill').getIndexOfLastAdjacentFilledInRow = function(corners) {
    var last = hot.countRows() - 1;
    return corners[2] < last ? last : -1;
  };
}
