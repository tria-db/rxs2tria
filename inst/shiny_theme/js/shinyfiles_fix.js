// shinyFiles: Enter in the "new folder" input also reaches its document
// keydown handler, which selects the highlighted (parent) folder and closes
// the dialog; the folder itself is created on keyup
document.addEventListener("keydown", function (e) {
  if (e.key === "Enter" && e.target.closest(".sF-newDir")) e.stopPropagation();
}, true);
