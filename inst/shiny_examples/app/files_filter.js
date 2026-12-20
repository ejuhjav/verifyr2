// Search and filter for the "Files to compare" checklist in the folder tab.
// Filtering is done in the browser; Select all / Clear only change the files
// that are currently shown, and notify shiny through a change event.
$(function () {
  var filter = null;

  function items() {
    return $("#files_selected .checkbox");
  }

  function apply() {
    // clear the filter if there are no longer any files for it
    if ($(".vrf-legend[data-filter='" + filter + "']").is(":disabled")) {
      filter = null;
    }

    var query = ($(".vrf-files-search").val() || "").toLowerCase();
    var shown = 0;
    var all   = items();

    all.each(function () {
      var name  = $(this).find("input").val().toLowerCase();
      var match = name.indexOf(query) !== -1 &&
        (filter === null || $(this).find("." + filter).length > 0);

      $(this).toggle(match);
      if (match) shown++;
    });

    $(".vrf-legend").each(function () {
      var active = $(this).data("filter") === filter;
      $(this).toggleClass("active", active).attr("aria-pressed", active);
    });

    var note = $(".vrf-files-filter-note");
    if (query !== "" || filter !== null) {
      note.text("Showing " + shown + " of " + all.length + " files").show();
    } else {
      note.hide();
    }
  }

  function setChecked(value) {
    var changed = items().filter(":visible").find("input").prop("checked", value);
    changed.first().trigger("change");
  }

  $(document).on("input", ".vrf-files-search", apply);

  $(document).on("click", ".vrf-legend[data-filter]", function () {
    var clicked = $(this).data("filter");
    filter = (filter === clicked) ? null : clicked;
    apply();
  });

  $(document).on("click", ".vrf-files-select", function () { setChecked(true); });
  $(document).on("click", ".vrf-files-clear", function () { setChecked(false); });

  // keep the filter when shiny updates the list or the legend
  $(document).on("shiny:value shiny:updateinput", function () {
    setTimeout(apply, 0);
  });
});
