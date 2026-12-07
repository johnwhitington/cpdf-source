// Colour the command summaries at the top of each chapter: the command name,
// -options, <arguments> and the [ ] | ( ) notation each get their own class.
document.addEventListener('DOMContentLoaded', function () {
  var token = /(^|\s)(cpdf)(?=\s)|(<[^<>\n]+>)|(-[A-Za-z0-9][A-Za-z0-9-]*|--[A-Za-z]+)|([\[\]|()])/g;
  function esc(s) {
    return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
  }
  var blocks = document.querySelectorAll('.synopsis pre code, .synopsis li code');
  Array.prototype.forEach.call(blocks, function (el) {
    var text = el.textContent, out = '', last = 0, m;
    token.lastIndex = 0;
    while ((m = token.exec(text)) !== null) {
      // Don't treat the hyphen inside words such as in.pdf or set-title as an option
      if (m[4] && m.index > 0 && /[A-Za-z0-9.]/.test(text[m.index - 1])) continue;
      out += esc(text.slice(last, m.index));
      if (m[2]) out += esc(m[1]) + '<span class="syn-cmd">cpdf</span>';
      else if (m[3]) out += '<span class="syn-arg">' + esc(m[3]) + '</span>';
      else if (m[4]) out += '<span class="syn-opt">' + esc(m[4]) + '</span>';
      else out += '<span class="syn-meta">' + esc(m[5]) + '</span>';
      last = token.lastIndex;
    }
    el.innerHTML = out + esc(text.slice(last));
  });
});
