// unsaved changes indicator (see the app servers): while there are unsaved
// edits, a dot on the save button (.has-unsaved), a "● " title prefix and a
// leave-page guard
$(function () {
  var baseTitle = document.title;
  var unsaved = false;

  window.addEventListener("beforeunload", function (e) {
    if (!unsaved) return;
    e.preventDefault();
    e.returnValue = ""; // older browsers
  });

  // without R (process stopped), the edits are lost anyway and can't be
  // saved, so leaving the page needs no guard
  $(document).on("shiny:disconnected", function () {
    unsaved = false;
  });

  Shiny.addCustomMessageHandler("unsaved", function (msg) {
    unsaved = msg.unsaved;
    $("#" + msg.id).toggleClass("has-unsaved", unsaved);
    document.title = (unsaved ? "● " : "") + baseTitle;
  });
});
