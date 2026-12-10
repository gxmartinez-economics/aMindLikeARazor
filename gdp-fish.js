document.addEventListener('DOMContentLoaded', function () {
  const cats = [["Fresh fish",3,12,500,1500],["Restaurant fish",15,40,200,800],["Packaged fish",5,15,300,1200]];
  const set = document.getElementById('gdpset'), body = document.getElementById('gdpbody');
  if (!set || !body) return;
  cats.forEach(function (c, i) {
    let h = '<tr><td>' + c[0] + '</td>';
    for (let k = 1; k <= 4; k++) h += '<td><input type="number" step="1" min="1" id="gp' + i + '_' + k + '" value="' + c[k] + '"></td>';
    set.insertAdjacentHTML('beforeend', h + '</tr>');
  });
  const rnd = (a, b) => Math.floor(Math.random() * (b - a + 1)) + a;
  const fmt = n => n.toLocaleString('en-US');
  function run() {
    let rows = [], tot = 0, err = '';
    cats.forEach(function (c, i) {
      let v = [1,2,3,4].map(k => Math.round(+document.getElementById('gp' + i + '_' + k).value) || 1);
      if (v[0] > v[1]) { err += c[0] + ': price min exceeds max (swapped). '; v = [v[1], v[0], v[2], v[3]]; }
      if (v[2] > v[3]) { err += c[0] + ': quantity min exceeds max (swapped). '; v = [v[0], v[1], v[3], v[2]]; }
      const p = rnd(v[0], v[1]), q = rnd(v[2], v[3]);
      rows.push([c[0], p, q, p * q]); tot += p * q;
    });
    body.innerHTML = rows.map(r => '<tr><td>' + r[0] + '</td><td>$' + fmt(r[1]) + '</td><td>' + fmt(r[2]) + '</td><td>$' + fmt(r[3]) + '</td><td>' + (100 * r[3] / tot).toFixed(1) + '%</td></tr>').join('');
    document.getElementById('gdptv').textContent = '$' + fmt(tot);
    document.getElementById('gdptp').textContent = '100.0%';
    document.getElementById('gdperr').textContent = err;
  }
  document.getElementById('gdpgo').addEventListener('click', run);
  run();
});
