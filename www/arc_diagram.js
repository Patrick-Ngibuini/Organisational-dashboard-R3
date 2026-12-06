// Arc diagram of people: one arc per pair that shares a project.
// data: {nodes: [{id, name, group, colour, index}], links: [{source, target, shared, projects}],
//        leaver: id | null, stand_ins: [id]}
// options.input_id: Shiny input that receives the id of a clicked person.
// Event handlers read their datum with d3.select(this).datum(): D3 v6+ (r2d3's
// default) passes (event, d) to handlers, D3 v5 passes (d, i), so neither
// argument list is safe to rely on.
r2d3.onRender(function(data, svg, width, height, options) {
  var nodes = data.nodes, links = data.links;
  var leaver = data.leaver || null;
  var standIns = [].concat(data.stand_ins || []);
  var pad = 30, base = height * 0.68;
  var x = function(i) { return pad + (i + 0.5) * (width - 2 * pad) / nodes.length; };
  var byId = {};
  nodes.forEach(function(n) { byId[n.id] = n; });

  // Arcs that touch the leaver would break; they are drawn dashed and dark.
  var arcPath = function(l) {
    var a = x(byId[l.source].index), b = x(byId[l.target].index);
    var r = Math.abs(b - a) / 2;
    return "M" + Math.min(a, b) + "," + base + " A" + r + "," + Math.min(r, base - 20) + " 0 0 1 " + Math.max(a, b) + "," + base;
  };
  var touches = function(l) { return leaver && (l.source === leaver || l.target === leaver); };

  svg.selectAll("title.chart").remove();
  svg.attr("role", "img").attr("aria-label", "Arc diagram of people who share projects");

  svg.selectAll("path.arc")
    .data(links, function(l) { return l.source + "|" + l.target; })
    .join(
      function(enter) { return enter.append("path").attr("class", "arc").attr("fill", "none")
        .attr("d", arcPath).attr("stroke-opacity", 0); },
      function(update) { return update; },
      function(exit) { return exit.remove(); })
    .attr("d", arcPath)
    .on("mouseover", function() {
      d3.select(this).attr("stroke-opacity", 1);
    })
    .on("mouseout", function() {
      var l = d3.select(this).datum();
      d3.select(this).attr("stroke-opacity", touches(l) ? 0.9 : (leaver ? 0.18 : 0.4));
    })
    .each(function(l) {
      d3.select(this).selectAll("title").remove();
      d3.select(this).append("title")
        .text(byId[l.source].name + " and " + byId[l.target].name + ": " + l.projects);
    })
    .transition().duration(400)
    .attr("stroke", function(l) { return touches(l) ? "#111111" : "#7F7F7F"; })
    .attr("stroke-width", function(l) { return 1 + 2 * l.shared; })
    .attr("stroke-dasharray", function(l) { return touches(l) ? "5,3" : null; })
    .attr("stroke-opacity", function(l) { return touches(l) ? 0.9 : (leaver ? 0.18 : 0.4); });

  var node = svg.selectAll("g.person").data(nodes, function(n) { return n.id; })
    .join(function(enter) {
      var g = enter.append("g").attr("class", "person").style("cursor", "pointer");
      g.append("circle");
      g.append("text").attr("class", "name");
      g.append("title");
      return g;
    })
    .attr("transform", function(n) { return "translate(" + x(n.index) + "," + base + ")"; })
    .on("click", function() {
      var n = d3.select(this).datum();
      if (window.Shiny && options.input_id) {
        Shiny.setInputValue(options.input_id, n.id, {priority: "event"});
      }
    });
  node.select("title").text(function(n) { return n.name + " (" + n.group + ")"; });
  node.select("circle")
    .attr("r", function(n) { return n.id === leaver ? 9 : 6; })
    .attr("fill", function(n) { return n.colour; })
    .attr("stroke", function(n) {
      return n.id === leaver ? "#111111" : (standIns.indexOf(n.id) >= 0 ? "#009E73" : "#ffffff"); })
    .attr("stroke-width", function(n) {
      return n.id === leaver || standIns.indexOf(n.id) >= 0 ? 3 : 1.5; });
  node.select("text.name")
    .attr("transform", "translate(0,16) rotate(50)")
    .attr("font-size", 11)
    .attr("font-weight", function(n) { return n.id === leaver ? "bold" : "normal"; })
    .attr("fill", function(n) { return n.id === leaver ? "#111111" : "#555555"; })
    .text(function(n) { return n.name; });

  // Group brackets under the people.
  var groups = [];
  nodes.forEach(function(n) {
    var g = groups[groups.length - 1];
    if (g && g.name === n.group) { g.end = n.index; }
    else { groups.push({name: n.group, start: n.index, end: n.index, colour: n.colour}); }
  });
  svg.selectAll("g.group").remove();
  var gg = svg.selectAll("g.group").data(groups).enter().append("g").attr("class", "group");
  gg.append("line")
    .attr("x1", function(g) { return x(g.start) - 8; }).attr("x2", function(g) { return x(g.end) + 8; })
    .attr("y1", base - 16).attr("y2", base - 16)
    .attr("stroke", function(g) { return g.colour; }).attr("stroke-width", 4);
  gg.append("text")
    .attr("x", function(g) { return (x(g.start) + x(g.end)) / 2; }).attr("y", base - 24)
    .attr("text-anchor", "middle").attr("font-size", 12).attr("font-weight", "bold")
    .attr("fill", function(g) { return g.colour; }).text(function(g) { return g.name; });
});
