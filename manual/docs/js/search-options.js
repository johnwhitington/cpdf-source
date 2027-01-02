// Make the search page understand options such as -add-text. The search engine,
// lunr, takes a leading hyphen to mean "without this word". So, when the query
// contains options, we ask lunr only to rank the sections, and pick out those
// which really contain the options ourselves.
document.addEventListener('DOMContentLoaded', function () {
  // Only on the search page, where MkDocs' search/main.js is loaded
  if (!document.getElementById('mkdocs-search-results')) return;
  var originalDoSearch = window.doSearch, originalDisplayResults = window.displayResults;

  function currentQuery() {
    return document.getElementById('mkdocs-search-query').value.toLowerCase();
  }
  function optionsOf(query) {
    return query.split(/\s+/).filter(function (w) { return /^--?[a-z0-9][a-z0-9-]*$/.test(w); });
  }
  function contains(result, option, whole) {
    var end = whole ? '(?![a-z0-9-])' : '';
    return new RegExp('(^|[^a-z0-9-])' + option + end).test((result.title + ' ' + result.text).toLowerCase());
  }

  window.doSearch = function () {
    var query = currentQuery();
    if (optionsOf(query).length === 0) return originalDoSearch();
    // "*^0" matches every section without affecting its rank
    var ranking = '*^0 ' + (query.match(/[a-z0-9]+/g) || []).join(' ');
    if (window.Worker) searchWorker.postMessage({query: ranking});
    else displayResults(search(ranking));
  };

  // Sections with the exact options first, then those where they are only the
  // beginning of a longer option, so that results appear as the user types.
  window.displayResults = function (results) {
    var options = optionsOf(currentQuery());
    function having(whole) {
      return function (r) {
        return options.every(function (o) { return contains(r, o, whole); });
      };
    }
    if (options.length > 0) {
      var exact = results.filter(having(true));
      results = exact.concat(results.filter(having(false)).filter(function (r) {
        return exact.indexOf(r) === -1;
      }));
    }
    originalDisplayResults(results);
  };
});
