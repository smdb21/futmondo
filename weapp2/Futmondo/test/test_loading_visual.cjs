// Start test_loading_visual_app.R, then run this file. Add --full-app to both
// commands for the real offline application startup acceptance checks.
// --camera-only checks the touchline coverage and close-up at three viewport widths.
// --fullscreen-only runs the portrait/landscape checks; --clubs-only checks kit variants.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const zlib = require('node:zlib');
const { chromium } = require(path.join(process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-review-tools/node_modules', 'playwright'));
const {chooseLanguage} = require('./language_menu.cjs');
const fullApp = process.argv.includes('--full-app');
const origin = `http://127.0.0.1:${fullApp ? 38768 : 38767}`;
const screenshotDir = process.env.FUTMONDO_LOADING_SCREENSHOTS || '/tmp/futmondo-loading-visual';
fs.mkdirSync(screenshotDir, { recursive: true });

// Independent expected classic club palettes; decorative kit selection is local.
const clubKits = {
  'real-madrid': {family: 'white', base: ['#f7f8fc', '#f7f8fc']},
  barcelona: {family: 'blue', base: ['#356ed1', '#2456a6'], stripe: ['#cf3659', '#b9234b']},
  atletico: {family: 'red', base: ['#e64a57', '#b92338'], stripe: ['#f7f8fc', '#f7f8fc']},
  betis: {family: 'green', base: ['#36b97b', '#087846'], stripe: ['#f7f8fc', '#f7f8fc']},
  inter: {family: 'blue', base: ['#4082df', '#1759a8'], stripe: ['#111827', '#111827']},
  milan: {family: 'red', base: ['#e74a4f', '#ba2331'], stripe: ['#111827', '#111827']},
  dortmund: {family: 'yellow', base: ['#f5d638', '#f5d638'], stripe: ['#111827', '#111827'], edge: '#806000'},
  juventus: {family: 'white', base: ['#f7f8fc', '#f7f8fc'], stripe: ['#111827', '#111827']},
  'man-city': {family: 'blue', base: ['#7dc9ef', '#7dc9ef'], edge: '#376b83'},
  liverpool: {family: 'red', base: ['#ee4c5b', '#bb1f38']}
};

function instrument() {
  const stats = window.loadingFixture = {captureId: 'fixture-hero', draws: {}, samples: [], stageSamples: [], callbacks: 0, pending: new Set(), maxPending: 0, goalColors: {}, capture: false, geometry: []};
  const nativeRequest = window.requestAnimationFrame.bind(window);
  const nativeCancel = window.cancelAnimationFrame.bind(window);
  const nativeClear = CanvasRenderingContext2D.prototype.clearRect;
  const nativeStroke = CanvasRenderingContext2D.prototype.stroke;
  const nativeFill = CanvasRenderingContext2D.prototype.fill;
  const paths = new WeakMap();
  const clipping = new WeakMap(), clippingStack = new WeakMap();
  for (const name of ['save', 'restore', 'clip']) {
    const original = CanvasRenderingContext2D.prototype[name];
    CanvasRenderingContext2D.prototype[name] = function(...args) {
      if (id(this)) {
        if (name === 'save') {
          if (!clippingStack.has(this)) clippingStack.set(this, []);
          clippingStack.get(this).push(clipping.get(this) || false);
        } else if (name === 'restore') clipping.set(this, clippingStack.get(this)?.pop() || false);
        else clipping.set(this, true);
      }
      return original.apply(this, args);
    };
  }
  function id(context) { return context.canvas.closest('[data-fm-loading]')?.id; }
  function trace(context) { return stats.capture && id(context) === stats.captureId; }
  for (const name of ['beginPath', 'moveTo', 'lineTo', 'arc', 'ellipse', 'quadraticCurveTo']) {
    const original = CanvasRenderingContext2D.prototype[name];
    CanvasRenderingContext2D.prototype[name] = function(...args) {
      if (trace(this)) {
        if (name === 'beginPath') paths.set(this, []);
        else if (paths.has(this)) paths.get(this).push({op: name, args});
      }
      return original.apply(this, args);
    };
  }
  function record(context, kind) {
    if (trace(context) && stats.geometry.length < 1000)
      stats.geometry.push({kind, alpha: context.globalAlpha, clipped: clipping.get(context) || false,
        color: kind === 'fill' ? context.fillStyle : context.strokeStyle,
        transform: ['a', 'b', 'c', 'd', 'e', 'f'].map(key => context.getTransform()[key]),
        path: paths.get(context) || []});
  }
  CanvasRenderingContext2D.prototype.clearRect = function(...args) {
    const key = id(this);
    if (key) {
      stats.draws[key] = (stats.draws[key] || 0) + 1;
      if (stats.firstDrawAt === undefined) stats.firstDrawAt = performance.now();
      if (stats.capture && key === stats.captureId) stats.geometry = [];
    }
    return nativeClear.apply(this, args);
  };
  CanvasRenderingContext2D.prototype.stroke = function(...args) {
    const key = id(this);
    if (key && (this.strokeStyle === '#e6eef4' || this.strokeStyle === '#43566a'))
      stats.goalColors[key] = this.strokeStyle;
    record(this, 'stroke');
    return nativeStroke.apply(this, args);
  };
  CanvasRenderingContext2D.prototype.fill = function(...args) {
    record(this, 'fill');
    return nativeFill.apply(this, args);
  };
  window.requestAnimationFrame = callback => {
    const handle = nativeRequest(timestamp => {
      stats.pending.delete(handle);
      stats.callbacks++;
      const before = Object.values(stats.draws).reduce((sum, n) => sum + n, 0);
      const started = performance.now();
      try { return callback(timestamp); }
      finally {
        if (Object.values(stats.draws).reduce((sum, n) => sum + n, 0) > before && !stats.capture && stats.samples.length < 10000) {
          const duration = performance.now() - started;
          stats.samples.push(duration);
          const phase = (timestamp - stats.firstDrawAt + 31000) % 31000;
          if (phase >= 1800 && phase <= 19700) stats.stageSamples.push(duration);
        }
      }
    });
    stats.pending.add(handle);
    stats.maxPending = Math.max(stats.maxPending, stats.pending.size);
    return handle;
  };
  window.cancelAnimationFrame = handle => { stats.pending.delete(handle); nativeCancel(handle); };
}

async function createPage(browser, width = 1440, options = {}) {
  const page = await browser.newPage({viewport: {width, height: 900}, colorScheme: 'dark', ...options});
  page.setDefaultTimeout(25300);
  const errors = [], external = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.route('**/*', route => {
    // shinyApp object fixtures do not mount the project's www directory; serve
    // this exact unchanged local asset as the deployed application does.
    if (route.request().url() === origin + '/remember-login.js')
      return route.fulfill({path: path.resolve('www/remember-login.js'), contentType: 'application/javascript'});
    if (route.request().url().startsWith(origin + '/')) return route.continue();
    external.push(route.request().url());
    return route.abort();
  });
  await page.addInitScript(instrument);
  return {page, errors, external};
}
async function draws(page, key) {
  return page.evaluate(key => window.loadingFixture.draws[key] || 0, key);
}
async function waitDraw(page, key) {
  const before = await draws(page, key);
  await page.waitForFunction(({key, before}) => (window.loadingFixture.draws[key] || 0) > before, {key, before});
}
async function stopped(page, keys) {
  await page.waitForTimeout(350); // Permit observer delivery and the last in-flight frame.
  const before = await page.evaluate(keys => keys.map(key => window.loadingFixture.draws[key] || 0), keys);
  await page.waitForTimeout(300);
  const after = await page.evaluate(keys => keys.map(key => window.loadingFixture.draws[key] || 0), keys);
  assert.deepEqual(after, before, 'Hidden/removed loading graphics stop drawing');
}
async function noOverflow(page) {
  assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth + 2), false, 'No horizontal page overflow');
}
function p95(values) {
  const sorted = [...values].sort((a, b) => a - b);
  return sorted[Math.floor((sorted.length - 1) * 0.95)] || 0;
}
async function captureGeometry(page, key = 'fixture-hero') {
  await page.evaluate(key => { window.loadingFixture.captureId = key; window.loadingFixture.capture = true; }, key);
  await waitDraw(page, key);
  return page.evaluate(() => {
    window.loadingFixture.capture = false;
    return window.loadingFixture.geometry;
  });
}
function pitchCorners(geometry) {
  const pitch = geometry.find(mark => mark.kind === 'stroke' && mark.path.length > 50);
  assert.ok(pitch, 'Pitch markings remain a connected projected field');
  return pitch.path.slice(0, 4).map(command => command.args.slice(0, 2));
}
function checkGoalFrames(marks) {
  const corners = pitchCorners(marks);
  const frames = marks.filter(m => m.kind === 'stroke' && ['#e6eef4','#43566a'].includes(m.color));
  assert.equal(frames.length, 2, 'Both goal nets and their frames are drawn');
  const nets = marks.filter(m => m.kind === 'stroke' && ['#70867f','#c5d4cd'].includes(m.color));
  assert.equal(nets.length,2);
  for (const side of [0,1]) {
    const net = nets[side], frame = frames[side];
    assert.ok(net.alpha < frame.alpha && net.path.length > 80, 'Woven mesh behind the posts');
    assert.equal(frame.path.length,4);
    const [a,b] = side ? [corners[1],corners[2]] : [corners[0],corners[3]];
    const [x,y] = a, dx = b[0]-x, dy = b[1]-y;
    const [foot,top,farTop,farFoot] = frame.path.map(p => p.args);
    for (const [px,py] of [foot,farFoot]) {
      assert.ok(Math.abs(dx*(py-y)-dy*(px-x))/Math.hypot(dx,dy) < .01, 'Posts meet the goal line');
      const u = ((px-x)*dx+(py-y)*dy)/(dx*dx+dy*dy);
      assert.ok(u > .2 && u < .8, 'Posts stand near the middle of the line');
    }
    assert.ok(foot[1]-top[1] > 4 && farFoot[1]-farTop[1] > 4, 'The crossbar rises above both feet');
  }
}
function polygonArea(points) {
  return Math.abs(points.reduce((sum, point, i) => {
    const next = points[(i + 1) % points.length];
    return sum + point[0] * next[1] - next[0] * point[1];
  }, 0)) / 2;
}
function isBall(mark) {
  return mark.kind === 'fill' && mark.color === '#ffffff' &&
    mark.path.length === 1 && mark.path[0].op === 'arc';
}
function isPlayerHead(mark) {
  return mark.kind === 'fill' && !isBall(mark) && mark.path.length === 1 &&
    mark.path[0].op === 'arc' && mark.path[0].args[2] > 0;
}
function isContactShadow(mark) {
  return mark.kind === 'fill' && mark.color === '#122619' && mark.path[0]?.op === 'ellipse';
}
function isBoot(mark) {
  return mark.kind === 'fill' && ['#36414b','#2e3841','#252d34','#3b4752'].includes(mark.color);
}
function checkBall(phases) {
  const opening = phases.pitch.filter(isBall);
  assert.equal(opening.length, 1);
  const [x, y, radius] = opening[0].path[0].args;
  assert.ok(x-radius > 50 && x+radius < 370 && y-radius > 40 && y+radius < 240);
  const rolling = phases.rising.findIndex(isBall);
  const contact = phases.rising.findIndex(isContactShadow);
  assert.ok(contact >= 4 && contact < rolling);
  const trail = phases.rising.slice(contact-4, contact);
  for (const [i, segment] of trail.entries()) {
    assert.deepEqual(segment.path.map(command => command.op), ['moveTo', 'lineTo']);
    assert.ok(Math.hypot(...segment.path[1].args.map((value, axis) => value-segment.path[0].args[axis])) > 0);
    if (i) {
      assert.deepEqual(segment.path[0].args, trail[i-1].path[1].args);
      assert.ok(segment.alpha > trail[i-1].alpha, 'Older trail segments fade');
    }
  }
  const [ballX, ballY, ballRadius] = phases.rising[rolling].path[0].args;
  const [endX, endY] = trail.at(-1).path[1].args;
  const shadow = phases.rising[contact].path[0].args;
  assert.deepEqual([endX,endY], shadow.slice(0,2), 'The trail ends at the turf contact point');
  assert.ok(shadow[3] < shadow[2]*.7, 'The tilted pitch foreshortens the contact shadow');
  assert.ok(ballY < endY && Math.hypot(endX-ballX,endY-ballY) <= ballRadius*1.05,
    'The ball touches its shadow as the camera tilts');
  assert.ok(phases.rising.slice(contact,rolling).some(isPlayerHead) &&
    phases.rising.slice(rolling+1).some(isPlayerHead), 'The ball sits between the far and near players');
  assert.ok(!phases.flock.some(isBall), 'The ball leaves with the pitch');
}
function checkGeometry(phases) {
  const flat = pitchCorners(phases.pitch);
  const width = flat[1][0]-flat[0][0], height = flat[3][1]-flat[0][1];
  assert.ok(width > 230 && width < 344 && Math.abs(width/height-344/208) < .001,
    'Opening camera fits the wider stadium while preserving the field dimensions');
  const posts = phases.pitch.find(mark => mark.path.length === 4 && ['#e6eef4','#43566a'].includes(mark.color));
  assert.ok(Math.abs((posts.path[3].args[1]-posts.path[0].args[1])/width-7.32/105) < .0001);
  const ballDiameter = 2*phases.pitch.find(isBall).path[0].args[2];
  assert.ok(Math.abs(ballDiameter/width-.28/105) < .0001, 'Ball is drawn at the enlarged 28 cm diameter');
  checkGoalFrames(phases.rising);
  const tilted = pitchCorners(phases.tilted);
  assert.ok(Math.abs(tilted[0][1] - tilted[1][1]) > 5, 'The rotated pitch edge is visibly sloped');
  assert.ok(polygonArea(tilted) < polygonArea(flat) * 0.85, 'The tilted ground plane is foreshortened');
  for (const geometry of Object.values(phases)) for (const mark of geometry) for (const command of mark.path)
    assert.ok(command.args.every(value => typeof value === 'boolean' || Number.isFinite(value)), 'Canvas coordinates stay finite');
  for (const name of ['pitch', 'tilted', 'rising', 'flock']) for (const mark of phases[name]) for (const command of mark.path) {
    const [x, y] = command.args;
    assert.ok(x >= 0 && x <= 420 && y >= 0 && y <= 280, `Projected marks stay inside the scene (${x}, ${y})`);
  }
  const heads = phases.rising.filter(isPlayerHead).map(mark => mark.path[0].args);
  const feet = phases.rising.filter(mark => mark.kind === 'fill' && !isContactShadow(mark) && mark.path.length === 1 &&
    mark.path[0].op === 'ellipse' && Math.abs(mark.alpha-.14) < .01).map(mark => mark.path[0].args);
  assert.equal(heads.length, 22, 'Both teams have eleven raised player heads');
  assert.equal(feet.length, 22, 'Every raised player retains one ground anchor');
  for (let i = 0; i < 22; i++) {
    const scaleAtFoot = feet[i][2]/4;
    assert.ok(heads[i][1] < feet[i][1]-12*scaleAtFoot);
    assert.ok(Math.abs(heads[i][2]/scaleAtFoot-2.9) < .04, 'Head and shadow use the same local scale');
  }
  const meanHeight = heads.reduce((total, head, i) => total+feet[i][1]-head[1]+head[2],0)/heads.length;
  const frame = phases.rising.filter(mark => mark.kind === 'stroke' && mark.path.length === 4 &&
    ['#e6eef4','#43566a'].includes(mark.color)).flatMap(mark => mark.path);
  const meanCrossbar = [0,3,4,7].reduce((total, foot) =>
    total+frame[foot].args[1]-frame[foot%4 ? foot-1 : foot+1].args[1],0)/4;
  assert.ok(Math.abs(meanHeight/meanCrossbar-1.8/2.44) < .1, 'Formation height matches the goal at stadium scale');
}
function checkStand(geometry, colors) {
  const rows = geometry.filter(mark => mark.color === '#283940');
  const benches = geometry.filter(mark => mark.color === '#718187');
  assert.equal(benches.length,2);
  const field = pitchCorners(geometry), halfway = (field[2][0]+field[3][0])/2;
  for (const [team,base] of benches.entries()) {
    assert.ok(base.path.every(p => p.args[1] > field[2][1] && (team ? p.args[0] > halfway : p.args[0] < halfway)));
    const i = geometry.indexOf(base), seats = geometry[i+1], canopy = geometry[i+2];
    assert.equal(seats.color,colors[team]);
    assert.equal(seats.path.length,8*2*4,'Each dugout has eight individual seats and backs');
    assert.equal(canopy.color,'#b3cbd0');
    assert.ok(canopy.alpha > 0 && canopy.alpha < base.alpha);
  }
  const roofs = geometry.filter(mark => mark.color === '#8da3a8');
  const corners = pitchCorners(geometry), width = corners[1][0]-corners[0][0];
  const ys = mark => mark.path.map(p => p.args[1]);
  const xs = mark => mark.path.map(p => p.args[0]);
  const tunnel = geometry.find(mark => mark.color === '#243239');
  const walk = geometry.find(mark => mark.color === '#839397');
  assert.equal(roofs.length,3);
  assert.deepEqual(rows.map(mark => mark.path.length/4),[28,28*12,28,20,20*12,20]);
  assert.ok(Math.max(...xs(rows[0])) < corners[0][0] && Math.max(...xs(rows[3])) < corners[0][0]);
  assert.ok(Math.max(...ys(rows[2])) <= Math.max(...ys(roofs[2])) && Math.min(...ys(rows[5])) > Math.max(...ys(roofs[2])));
  assert.ok(Math.max(...ys(walk)) < corners[0][1] && Math.max(...ys(walk)) > Math.max(...ys(rows[5])));
  assert.ok(roofs[2].path[1].args[0]-roofs[2].path[0].args[0] > width*.94);
  assert.ok(Math.abs((tunnel.path[0].args[0]+tunnel.path[1].args[0]-corners[0][0]-corners[1][0])/2) < .01);
  const joined = (a,b) => assert.ok(Math.hypot(a[0]-b[0],a[1]-b[1]) < .001);
  for (const [tier,count] of [[0,28],[3,20]]) {
    for (let i = 0; i < count; i++) {
      const arc = rows[tier+1].path.slice(i*48,(i+1)*48);
      joined(rows[tier].path[4*i+1].args,arc[0].args);
      joined(arc[45].args,rows[tier+2].path[4*i].args);
      assert.ok(arc[24].args[0] > arc[0].args[0] && arc[24].args[1] < arc[0].args[1]);
    }
  }
  joined(roofs[0].path[1].args,roofs[1].path[0].args);
  joined(roofs[1].path.at(-3).args,roofs[2].path[0].args);
  for (const [i,row] of rows.entries()) {
    const bays = [5,3,8,5,3,8][i], offset = [0,5,8,0,5,8][i], end = geometry.indexOf(row);
    assert.deepEqual(geometry.slice(end-bays-1,end-1).map(mark => mark.color),
      Array.from({length:bays}, (_,j) => (offset+j)%2 ? colors.stripes[0] || colors[0] : colors[0]));
  }
}
function checkTeams(phases, teamColors) {
  assert.notEqual(teamColors[0], teamColors[1], 'The selected clubs have distinct primary colors');
  function countTeams(marks, expected, label) {
    assert.equal(marks.length, expected * 2, label + ' has one mark per player');
    for (const color of teamColors)
      assert.equal(marks.filter(mark => mark.color === color).length, expected, label + ' retains each team tone');
  }
  const heads = phases.rising.filter(isPlayerHead);
  countTeams(heads, 11, 'Raised heads');
  let previousHead = -1;
  for (const head of heads) {
    const team = teamColors.indexOf(head.color), headIndex = phases.rising.indexOf(head);
    const shirtPanels = phases.rising.slice(previousHead + 1, headIndex).filter(mark =>
      mark.kind === 'fill' && Math.abs(mark.alpha - 0.95) < 0.01 && mark.path.length === 4);
    const stripe = teamColors.stripes[team];
    assert.equal(shirtPanels.length, stripe ? 2 : 0,
      'Each striped kit has a colored panel on its visible front/back and side');
    assert.ok(shirtPanels.every(mark => mark.color === stripe), 'Shirt panels use the selected club accent');
    if (head.color === '#f7f8fc') {
      const outline = phases.rising.find(mark => mark.kind === 'stroke' && mark.color === teamColors.edge &&
        mark.path.length === 1 && mark.path[0].op === 'arc' &&
        JSON.stringify(mark.path) === JSON.stringify(head.path));
      assert.ok(outline, 'White figures keep a visible neutral contour in both themes');
    }
    previousHead = headIndex;
  }
  const bodies = phases.rising.filter(mark => mark.kind === 'fill' && mark.alpha > 0.65 &&
    teamColors.includes(mark.color) && mark.path.length >= 8 &&
    mark.path.slice(1).every(command => command.op === 'lineTo'));
  countTeams(bodies, 11, 'Solid foosball bodies');
  const sides = phases.rising.filter(mark => mark.kind === 'fill' && Math.abs(mark.alpha - 0.58) < 0.01 &&
    teamColors.includes(mark.color) && mark.path.length >= 8);
  countTeams(sides, 11, 'Solid foosball side faces');
  for (let i = 0; i < bodies.length; i++) {
    const body = bodies[i];
    const points = [...body.path, ...sides[i].path].map(command => command.args);
    const xs = points.map(point => point[0]), ys = points.map(point => point[1]);
    const width = Math.max(...xs) - Math.min(...xs), height = Math.max(...ys) - Math.min(...ys);
    assert.ok(width > .6 && width < 4 && height > 1.6 && height < 6, 'Goal-facing foosball bodies retain a substantial filled volume');
    assert.ok(polygonArea(body.path.map(command => command.args)) + polygonArea(sides[i].path.map(command => command.args)) > width * height * 0.3,
      'The front and side form a solid molded body, not a thin stick figure');

  }
  checkGoalFacing(phases.rising, teamColors);
  const radarDots = phases.players.filter(mark => mark.kind === 'fill' && mark.path.length === 1 && mark.path[0].op === 'arc' &&
    mark.path[0].args[2] >= 1.85 && mark.path[0].args[2] <= 2.5 && teamColors.includes(mark.color));
  countTeams(radarDots, 11, 'Radar player dots');
  for (const dot of radarDots) {
    const team = teamColors.indexOf(dot.color);
    assert.ok(phases.players.some(mark => mark.kind === 'stroke' &&
      mark.color === (teamColors.stripes[team] || teamColors.edges[team] || teamColors[team]) &&
      JSON.stringify(mark.path) === JSON.stringify(dot.path)),
    'Radar dots retain the club stripe or a neutral readable edge');
  }
  assert.equal(particleMarks(phases.pitch).length, 0, 'No particle dots along the opening field lines');
  checkStand(phases.pitch, teamColors);
  const expectedParticles = particleMarks(phases.flock).length;
  assert.ok([180, 320].includes(expectedParticles), 'Flock retains the configured particle budget');
  for (const name of ['morph', 'flock', 'lateFlock'].filter(name => phases[name])) {
    const particles = phases[name].filter(mark => mark.kind === 'fill' && mark.alpha > 0.4 &&
      mark.path.length === 1 && mark.path[0].op === 'ellipse');
    assert.equal(particles.length, expectedParticles, name + ' retains the complete bounded particle pool');
    const expectedColors = [...new Set([teamColors[teamColors.featured], ...[teamColors.stripes[teamColors.featured]].filter(Boolean)])].sort();
    assert.deepEqual([...new Set(particles.map(mark => mark.color))].sort(), expectedColors,
      name + ' carries the selected primary and shirt-stripe colors into the transformation');
    for (const particle of particles) {
      let edges = [];
      if (particle.color === '#111827') edges = [...teamColors];
      else if (teamColors.light && particle.color === '#f7f8fc') edges = [teamColors.edge];
      else if (teamColors.light) {
        const team = teamColors.indexOf(particle.color);
        if (team !== -1 && teamColors.edges[team]) edges = [teamColors.edges[team]];
      }
      if (edges.length) assert.ok(phases[name].some(mark => mark.kind === 'stroke' && edges.includes(mark.color) &&
        JSON.stringify(mark.path) === JSON.stringify(particle.path)),
      'Low-contrast kit particles retain a readable edge in the active theme');
    }
  }
}

function lineIntersection(a, b, c, d) {
  const determinant = (a[0] - b[0]) * (c[1] - d[1]) - (a[1] - b[1]) * (c[0] - d[0]);
  assert.ok(Math.abs(determinant) > 0.01, 'Perspective pitch edges establish a lateral vanishing point');
  const left = a[0] * b[1] - a[1] * b[0], right = c[0] * d[1] - c[1] * d[0];
  return [(left * (c[0] - d[0]) - (a[0] - b[0]) * right) / determinant,
    (left * (c[1] - d[1]) - (a[1] - b[1]) * right) / determinant];
}
function checkGoalFacing(geometry, teamColors) {
  const pitch = pitchCorners(geometry);
  const lateral = lineIntersection(pitch[0], pitch[3], pitch[1], pitch[2]);
  const bodies = geometry.filter(mark => mark.kind === 'fill' && mark.alpha > 0.65 &&
    teamColors.includes(mark.color) && mark.path.length >= 8 &&
    mark.path.slice(1).every(command => command.op === 'lineTo'));
  assert.equal(bodies.length, 22, 'Both teams retain eleven molded body fronts');
  const aligned = bodies.map(body => {
    // The known molded-shirt shoulders share height and depth. Their lateral
    // axis must converge on the pitch's Y vanishing point, so the torso faces
    // a goal along X rather than presenting the old flat X/Z billboard.
    const a = body.path[2].args, b = body.path[11].args;
    const axis = [b[0] - a[0], b[1] - a[1]];
    const toward = [lateral[0] - (a[0] + b[0]) / 2, lateral[1] - (a[1] + b[1]) / 2];
    const alignment = Math.abs(axis[0] * toward[0] + axis[1] * toward[1]) / (Math.hypot(...axis) * Math.hypot(...toward));
    return alignment > .999;
  });
  assert.ok(aligned.filter(Boolean).length >= 20,'The off-ball formation keeps its goal-facing shape');
  const anchors = geometry.filter(mark => mark.kind === 'fill' && Math.abs(mark.alpha - 0.14) < 0.01 &&
    mark.path.length === 1 && mark.path[0].op === 'ellipse');
  const feet = geometry.filter(mark => mark.kind === 'fill' && Math.abs(mark.alpha - 0.8) < 0.01 &&
    mark.path.length === 4 && teamColors.includes(mark.color));
  const heads = geometry.filter(isPlayerHead);
  const noses = geometry.filter(mark => mark.kind === 'fill' && mark.path.length === 3 &&
    Math.abs(mark.alpha - 0.9) < 0.01 && teamColors.includes(mark.color));
  assert.equal(anchors.length, 22);
  assert.equal(feet.length, 22, 'Each molded player has a short forward kicking foot');
  assert.equal(heads.length, 22);
  assert.equal(noses.length, 0, 'Round heads have no projecting nose triangles');
  const sides = geometry.filter(mark => mark.kind === 'fill' && Math.abs(mark.alpha - 0.58) < 0.01 &&
    teamColors.includes(mark.color) && mark.path.length >= 8);
  assert.equal(sides.length, 22, 'Every body retains its visible volume side');
  const goal = [pitch[1][0] - pitch[0][0], pitch[1][1] - pitch[0][1]];
  const goalLength = Math.hypot(...goal);
  for (let i = 0; i < 22; i++) {
    const direction = feet[i].color === teamColors[0] ? 1 : -1;
    assert.equal(heads[i].color, feet[i].color, 'The head and foot retain the same team identity');
    const foot = feet[i].path.map(command => command.args);
    const forward = ((foot[1][0] - foot[0][0]) * goal[0] + (foot[1][1] - foot[0][1]) * goal[1]) / goalLength;
    if (!aligned[i]) continue;
    assert.ok(direction * forward > .25, 'Unturned boots face the opposing goal');
    // Compare like-axis dimensions on the projected model. A shoe can remain
    // directional without being wider than the shoulders or longer than the
    // torso depth, as the previous pedestal-like foot was.
    const side = sides[i].path.map(command => command.args);
    const shoulder = bodies[i].path;
    const distance = (a, b) => Math.hypot(a[0] - b[0], a[1] - b[1]);
    const toeDepth = distance(foot[0], foot[1]);
    const bodyDepth = distance(side[4], side[9]);
    const shoeWidth = distance(foot[1], foot[2]);
    const shoulderWidth = distance(shoulder[2].args, shoulder[11].args);
    assert.ok(toeDepth > bodyDepth * 0.45 && toeDepth < bodyDepth * 1.1,
      'The shoe is shorter than the torso depth rather than a projecting pedestal');
    assert.ok(shoeWidth > shoulderWidth * 0.3 && shoeWidth < shoulderWidth * 0.72,
      'The shoe is narrower than the shirt rather than a wide base');
    assert.ok(polygonArea(foot) > .09, 'The shortened foot still has a visible solid top');
  }
}
async function readTeamColors(page) {
  const state = await page.locator('#fixture-hero').evaluate(node => ({
    ids: (node.getAttribute('data-fm-teams') || '').split(' '),
    light: document.documentElement.getAttribute('data-fm-theme') === 'light'
  }));
  assert.equal(state.ids.length, 2, 'Each page chooses exactly two clubs');
  assert.ok(state.ids.every(id => clubKits[id]), 'Only known classic club kits are selected');
  assert.notEqual(clubKits[state.ids[0]].family, clubKits[state.ids[1]].family,
    'Opponents use distinguishable primary-color families');
  const mode = state.light ? 1 : 0;
  const colors = state.ids.map(id => clubKits[id].base[mode]);
  const choices = (new URL(page.url()).searchParams.get('kits') || '0').split(',').map(Number);
  const attack = (choices[3] ?? choices.at(-1)) < .5 ? 0 : 1;
  colors.featured = (choices[4] ?? choices.at(-1)) < .5 ? attack : 1-attack;
  colors.ids = state.ids;
  colors.light = state.light;
  colors.stripes = state.ids.map(id => clubKits[id].stripe?.[mode] || null);
  colors.edge = state.light ? '#657286' : '#a5afbf';
  colors.edges = state.ids.map(id => clubKits[id].family === 'white' ? colors.edge : state.light && clubKits[id].edge || null);
  return colors;
}
async function checkPairIdentity(page, expected) {
  const identities = await page.locator('[data-fm-loading]').evaluateAll(nodes =>
    nodes.map(node => node.getAttribute('data-fm-teams')));
  assert.ok(identities.length >= 2, 'Hero and compact instances remain mounted');
  assert.ok(identities.every(ids => ids === expected.join(' ')),
    'All instances retain one page-level club pair through theme, loop and remount changes');
}

function particleMarks(geometry) {
  return geometry.filter(mark => mark.kind === 'fill' && mark.alpha > 0.4 &&
    mark.path.length === 1 && mark.path[0].op === 'ellipse');
}
function checkAscent({release, dissolve, rising, flyby, approach}) {
  const before = particleMarks(release), after = particleMarks(dissolve);
  assert.ok([180, 320].includes(before.length) && after.length === before.length, 'Dissolve reuses the complete existing particle pool');
  const headRise = before.slice(0, 22).map((mark, i) => mark.path[0].args[1] - after[i].path[0].args[1]);
  assert.ok(headRise.every(distance => distance > 1), 'Every head-tip particle initially travels toward the sky');
  assert.ok(headRise.reduce((sum, n) => sum + n, 0) / 22 > 2, 'The initial upward motion is visible');
  // Samples descend through the featured player. The lowest points remain
  // anchored while particles from the head are already travelling upward.
  for (let i = before.length - 22; i < before.length; i++)
    assert.ok(Math.hypot(...before[i].path[0].args.slice(0, 2).map((n, axis) => n - after[i].path[0].args[axis])) < 0.1,
      'Lower foot particles leave after the head particles');
  const heads = marks => marks.filter(isPlayerHead);
  assert.equal(heads(rising).length, 22);
  const wideRadius = Math.max(...heads(rising).map(mark => mark.path[0].args[2]));
  for (const g of [flyby, approach]) {
    const ball = g.find(isBall).path[0].args;
    const visible = heads(g).map(m => m.path[0].args).filter(([x,y,r]) =>
      x>0 && x<420 && y>0 && y<280 && r>2*wideRadius);
    assert.ok(ball[0]>0 && ball[0]<420 && ball[1]>0 && ball[1]<280,'Ball stays in the live shot');
    assert.ok(visible.length>=2,'The live shot shows more than the ball carrier');
  }
  assert.equal(heads(release).length, 1, 'Camera isolates one intact player before takeoff');
  const [x, y, radius] = heads(release)[0].path[0].args;
  assert.ok(Math.abs(x - 210) < 6 && y < 140 && radius > 3 * Math.max(...heads(rising).map(mark => mark.path[0].args[2])),
    'The camera centers the final participant');
  assert.ok(before.every(mark => Math.abs(mark.path[0].args[0] - x) < 4 * radius &&
    Math.abs(mark.path[0].args[1] - y) < 12 * radius), 'All flock particles start within one figure');
  assert.equal(heads(dissolve).length, 0, 'The head is dissolved while the lower figure remains');
}
async function checkLaunchLayout(page, selector = '#fixture-hero') {
  const layout = await page.locator(selector).evaluate(node => {
    const box = node.getBoundingClientRect(), canvas = node.querySelector('canvas');
    const launch = node.closest('.fm-loading-launch');
    const brand = launch.querySelector('.fm-loading-brand').getBoundingClientRect();
    const caption = launch.querySelector('.fm-loading-caption').getBoundingClientRect();
    return {x: box.x, y: box.y, width: box.width, height: box.height, viewportWidth: innerWidth,
      viewportHeight: innerHeight, brandTop: brand.top, captionBottom: caption.bottom,
      bitmapWidth: canvas.width, bitmapHeight: canvas.height,
      mobile: getComputedStyle(node).getPropertyValue('--fm-loading-mobile').trim()};
  });
  assert.equal(layout.mobile, '1', 'The fullscreen portrait launch uses the mobile composition');
  assert.ok(Math.abs(layout.x) <= 1 && Math.abs(layout.y) <= 1, 'Mobile artwork begins at the viewport top');
  assert.ok(Math.abs(layout.width - layout.viewportWidth) <= 1, 'Mobile artwork uses the full viewport width');
  assert.ok(Math.abs(layout.height - layout.viewportHeight / 2) <= 1, 'Artwork occupies the upper half of the visible viewport');
  assert.ok(layout.brandTop >= layout.height && layout.brandTop <= layout.height + 24, 'Brand sits just below the scene');
  assert.ok(layout.captionBottom < layout.viewportHeight, 'Loading status stays visible');
  assert.ok(layout.bitmapWidth <= layout.width * 1.5 + 2 && layout.bitmapHeight <= layout.height * 1.5 + 2, 'Both canvas dimensions respect the pixel-density budget');
  assert.ok(Math.abs(layout.bitmapWidth / layout.bitmapHeight - layout.width / layout.height) < 0.01, 'Backing canvas matches both displayed dimensions without stretching');
  return layout;
}
function normalizedPoint(mark, args, layout) {
  const [a, b, c, d, e, f] = mark.transform;
  assert.ok(Math.abs(a - d) < 0.00001 && b === 0 && c === 0, 'The scene uses uniform geometry scaling');
  return [(a * args[0] + e) / layout.bitmapWidth, (d * args[1] + f) / layout.bitmapHeight];
}
function checkFullscreenGeometry(geometry, layout, flock = false) {
  for (const mark of geometry) for (const command of mark.path) {
    const [x, y] = normalizedPoint(mark, command.args, layout);
    assert.ok(Number.isFinite(x) && Number.isFinite(y) && (mark.clipped || (x >= 0 && x <= 1 && y >= 0 && y <= 1)),
      `Projected marks stay in the visible canvas (${x}, ${y})`);
  }
  if (!flock) return;
  const points = particleMarks(geometry).map(mark => normalizedPoint(mark, mark.path[0].args, layout));
  const xs = points.map(point => point[0]), ys = points.map(point => point[1]);
  const width = Math.max(...xs) - Math.min(...xs), height = Math.max(...ys) - Math.min(...ys);
  assert.ok(width >= 0.84 && width <= 0.97, `The cloud fills roughly 90% of the scene width (${width})`);
  assert.ok(height >= 0.35 && height <= 0.72, `The cloud has a full vertical envelope (${height})`);
  assert.ok(Math.max(...ys) < 0.85, 'The assembled flock stays in the sky above the pitch position');
}
async function fullscreenChecks(browser) {
  for (const viewport of [{width: 390, height: 844}, {width: 320, height: 568}, {width: 430, height: 932}]) {
    const {page, errors, external} = await createPage(browser, viewport.width, {viewport, deviceScaleFactor: 3});
    for (const theme of ['dark', 'light']) {
      await page.goto(origin + '/?fullscreen=1');
      await page.evaluate(theme => localStorage.setItem('futmondo.color-theme', theme), theme);
      await page.reload();
      await waitDraw(page, 'fixture-hero');
      const layout = await checkLaunchLayout(page);
      const teamColors = await readTeamColors(page);
      assert.deepEqual(teamColors.ids, ['real-madrid', 'barcelona'], 'The main matrix uses a deterministic Madrid/Barcelona pair');
      await checkPairIdentity(page, teamColors.ids);
      const phases = {};
      for (const [name, at] of [['pitch', 350], ['rising', 2510], ['flyby', 6670], ['approach', 9300], ['release', 17950], ['dissolve', 18300], ['morph', 18900], ['flock', 20500], ['lateFlock', 23300], ['radar', 25300], ['players', 27500], ['return', 30300]]) {
        const elapsed = await page.evaluate(() => performance.now() - window.loadingFixture.firstDrawAt);
        await page.waitForTimeout(Math.max(0, at - elapsed));
        phases[name] = await captureGeometry(page);
        if (['rising', 'morph', 'flock'].includes(name))
          await page.screenshot({path: path.join(screenshotDir, `${viewport.width}x${viewport.height}-${theme}-${name}-fullscreen.png`)});
        if (['flyby', 'approach', 'release', 'dissolve', 'morph'].includes(name)) {
          checkFullscreenGeometry(particleMarks(phases[name]), layout);
        } else checkFullscreenGeometry(phases[name], layout, name === 'flock');
      }
      checkAscent(phases);
      checkTeams(phases, teamColors);
      const seamElapsed = await page.evaluate(() => performance.now() - window.loadingFixture.firstDrawAt);
      await page.waitForTimeout(Math.max(0, 31100 - seamElapsed));
      assert.deepEqual(await captureGeometry(page), phases.pitch, 'Fullscreen geometry returns to the exact flat loop seam');
      await checkPairIdentity(page, teamColors.ids);
      const normal = await page.evaluate(() => window.loadingFixture.samples);
      assert.ok(normal.length >= 30 && p95(normal) < 16, 'Larger fullscreen canvas keeps normal drawing within budget');
      console.log(`PASS fullscreen ${viewport.width}x${viewport.height} ${theme}: upper-half layout, full cloud, upward dissolve; p95=${p95(normal).toFixed(2)}ms`);
      await noOverflow(page);
    }
    // Toolbar-height changes keep the canvas sharp and the upper-half layout.
    await page.setViewportSize({width: viewport.width, height: viewport.height - 100});
    await waitDraw(page, 'fixture-hero');
    await checkLaunchLayout(page);
    await noOverflow(page);
    if (viewport.width === 390) {
      for (const resized of [{width: 767, height: 768}, {width: 430, height: 600}]) {
        await page.setViewportSize(resized);
        await page.reload();
        await waitDraw(page, 'fixture-hero');
        const shortLayout = await checkLaunchLayout(page);
        checkFullscreenGeometry(await captureGeometry(page), shortLayout);
        for (const [phase, at] of [['rising', 2510], ['radar', 25300], ['players', 27500], ['return', 30300]]) {
          const elapsed = await page.evaluate(() => performance.now() - window.loadingFixture.firstDrawAt);
          await page.waitForTimeout(Math.max(0, at - elapsed));
          checkFullscreenGeometry(await captureGeometry(page), shortLayout);
          if (phase === 'rising') await page.screenshot({path: path.join(screenshotDir, `${resized.width}x${resized.height}-rising-fullscreen.png`)});
        }
        await noOverflow(page);
      }
      await page.setViewportSize(viewport);
      await waitDraw(page, 'fixture-hero');
      const cdp = await page.context().newCDPSession(page);
      await cdp.send('Emulation.setCPUThrottlingRate', {rate: 4});
      await page.reload();
      await waitDraw(page, 'fixture-hero');
      await page.waitForTimeout(6500);
      const samples = await page.evaluate(() => window.loadingFixture.stageSamples);
      assert.ok(samples.length >= 40 && p95(samples) < 33.4, 'Mobile pitch/dissolve drawing fits 30 FPS at 4× CPU throttling');
      console.log(`PASS fullscreen 4× CPU: stage p95=${p95(samples).toFixed(2)}ms, samples=${samples.length}`);
      await cdp.send('Emulation.setCPUThrottlingRate', {rate: 1});
      await cdp.detach();
    }
    await page.setViewportSize({width: 844, height: 390});
    await waitDraw(page, 'fixture-hero');
    const landscape = await page.locator('#fixture-hero').boundingBox();
    assert.ok(Math.abs(landscape.width - 420) <= 1 && Math.abs(landscape.height - 280) <= 1, 'Landscape retains the standard scene dimensions');
    await noOverflow(page);
    await page.setViewportSize(viewport);
    await waitDraw(page, 'fixture-hero');
    await checkLaunchLayout(page);
    await page.emulateMedia({reducedMotion: 'reduce'});
    await stopped(page, ['fixture-hero', 'fixture-compact']);
    assert.equal(await page.locator('#fixture-hero .fm-loading-fallback').isVisible(), true,
      JSON.stringify(await page.locator('#fixture-hero').evaluate(node => ({ready: node.dataset.fmDrawing, reduced: matchMedia('(prefers-reduced-motion: reduce)').matches, visibility: getComputedStyle(node.querySelector('svg')).visibility, rect: node.getBoundingClientRect().toJSON()}))));
    const staticStand = await page.locator('#fixture-hero svg').evaluate(svg => ({
      sectors: [...svg.querySelectorAll('g[stroke^="var(--fm-stand"]')].map(group => getComputedStyle(group).stroke),
      benches: [...svg.querySelectorAll('[stroke-dasharray="4 1"] path')].map(path => getComputedStyle(path).stroke),
      rows: svg.querySelector('[stroke="#283940"]').getAttribute('d').match(/M374 /g).length
    }));
    assert.deepEqual(staticStand.benches,['rgb(247, 248, 252)','rgb(36, 86, 166)']);
    assert.equal(staticStand.rows,48);
    assert.equal(staticStand.sectors.length,16);
    assert.ok(staticStand.sectors.every(fill => fill === 'rgb(247, 248, 252)'), 'Static seats use the selected Madrid kit');
    await page.screenshot({path: path.join(screenshotDir, `${viewport.width}-fullscreen-reduced-motion.png`)});
    assert.deepEqual(errors, []);
    assert.deepEqual(external, []);
    await page.close();
  }
}

async function useReplayClock(page) {
  await page.addInitScript(() => {
    const native = window.requestAnimationFrame.bind(window);
    window.playTime = 0;
    window.requestAnimationFrame = cb => native(() => cb(1000+window.playTime));
  });
}
async function captureAt(page,t,key='fixture-hero') {
  const n = await page.evaluate(({t,key}) => {
    const stats = window.loadingFixture;
    stats.capture = true; stats.captureId = key; window.playTime = t;
    return stats.draws[key] || 0;
  },{t,key});
  await page.waitForFunction(({key,n}) => window.loadingFixture.draws[key] > n,{key,n});
  return page.evaluate(() => {
    window.loadingFixture.capture = false;
    return window.loadingFixture.geometry;
  });
}

async function pitchMarkingChecks(browser) {
  for (const width of [390, 1440]) {
    const {page} = await createPage(browser, width, {deviceScaleFactor: 2});
    await useReplayClock(page);
    for (const theme of ['light', 'dark']) {
      await page.goto(origin);
      await page.evaluate(theme => localStorage.setItem('futmondo.color-theme',theme), theme);
      await page.reload({waitUntil: 'domcontentloaded'});
      await page.waitForFunction(() => window.loadingFixture.draws['fixture-hero'] > 0);
      const fallbackSpots = await page.locator('#fixture-hero svg g[fill="#ffffff"] circle')
        .evaluateAll(nodes => nodes.map(n => [+n.getAttribute('cx'),+n.getAttribute('cy')]));
      assert.deepEqual(fallbackSpots,[[74.04,140],[345.96,140]]);
      const fallbackLines = await page.locator('#fixture-hero svg g[stroke="#ffffff"]')
        .locator(':scope > rect, :scope > path, :scope > circle')
        .evaluateAll(nodes => nodes.map(n => getComputedStyle(n).stroke));
      assert.deepEqual(fallbackLines,Array(3).fill('rgb(255, 255, 255)'));
      for (const id of ['fixture-hero', 'fixture-compact']) {
        const geometry = await captureAt(page,id === 'fixture-hero' ? 120 : 240,id), corners = pitchCorners(geometry);
        const lines = geometry.find(m => m.kind === 'stroke' && m.path.length > 50);
        assert.equal(lines.color,'#ffffff');
        assert.equal(lines.path.filter(p => p.op === 'moveTo').length,7);
        const spots = geometry.filter(m => m.kind === 'fill' && m.color === '#ffffff' && m.path.length === 12);
        assert.equal(spots.length,2);
        const fieldWidth = corners[1][0]-corners[0][0];
        for (const [i,spot] of spots.entries()) {
          const center = spot.path[0].args.map((n,j) => (n+spot.path[6].args[j])/2);
          const line = corners[i][0];
          assert.ok(Math.abs(Math.abs(center[0]-line)/fieldWidth-11/105)<.001);
          assert.ok(Math.abs(center[1]-(corners[0][1]+corners[3][1])/2)<.01);
        }
        const samples = await page.locator('#'+id+' canvas').evaluate((canvas,corners) => {
          const ctx = canvas.getContext('2d'), m = ctx.getTransform();
          const pixels = ctx.getImageData(0,0,canvas.width,canvas.height).data;
          function sample(x,y) {
            const k = (corners[1][0]-corners[0][0])/344;
            const col = Math.floor((corners[0][0]+(x-38)*k)*m.a+m.e);
            const row = Math.floor((corners[0][1]+(y-36)*k)*m.d+m.f);
            const start = (row*canvas.width+col)*4;
            return Array.from(pixels.slice(start,start+4));
          }
          return {paint: [[210,68],[87,112],[333,112],[56,133],[364,133],[210,104],
              [38+344*11/105,140],[382-344*11/105,140]].map(([x,y]) => sample(x,y)),
            turf: sample(80,145), mode: ctx.globalCompositeOperation};
        },corners);
        assert.ok(samples.turf[1] > samples.turf[0]);
        assert.ok(samples.paint.every(([r,g,b,a]) => Math.min(r,g,b) >= 195 && a > samples.turf[3]),
          width+' '+theme+' '+id+' white paint over grass '+JSON.stringify(samples));
        assert.equal(samples.mode, 'source-over', 'Later scene elements use normal drawing');
      }
    }
    await page.close();
  }
  console.log('PASS white pitch lines and both painted penalty spots on desktop and mobile in both themes');
}

async function ballStartChecks(browser) {
  const {page} = await createPage(browser, 390);
  for (const [seed, expected] of [['0,0,0.25,0.75', [165.2-6*(1.8*344/105/30),85.6]], ['0,0,0.75,0.25', [130+6*(1.8*344/105/30),160.4]]]) {
    await page.goto(origin + '/?kits=' + seed, {waitUntil: 'domcontentloaded'});
    for (const id of ['fixture-hero', 'fixture-compact']) {
      const frame = await captureGeometry(page,id);
      const [x,y] = frame.find(isContactShadow).path[0].args;
      const corners = pitchCorners(frame), scale = (corners[1][0]-corners[0][0])/344;
      assert.ok(frame.some(isBall) && Math.hypot(x-corners[0][0]-(expected[0]-38)*scale,
        y-corners[0][1]-(expected[1]-36)*scale) < .01,
        'The ball starts next to the chosen boot on both loaders');
    }
  }
  // The second seed starts at the left centre-back, then reaches the central midfielder.
  const elapsed = await page.evaluate(() => performance.now()-window.loadingFixture.firstDrawAt);
  await page.waitForTimeout(Math.max(0, 4410-elapsed));
  const received = await captureGeometry(page);
  const [contactX,contactY] = received.find(isContactShadow).path[0].args;
  const shoes = received.filter(mark => isBoot(mark) &&
    mark.path.every(p => p.op === 'moveTo' || p.op === 'lineTo'));
  assert.ok(shoes.some(shoe => shoe.path.some(p =>
    Math.hypot(p.args[0]-contactX,p.args[1]-contactY) < received.find(isBall).path[0].args[2]*3)), 'The pass arrives within a shoe length of a player');
  await page.close();
  console.log('PASS two seeded starts in both the hero and compact pitch');
}

async function shotChecks(browser) {
  for (const [seed,side] of [['0,0,0,0,0.9',1],['0,0,0,0.9,0.9',0]]) {
    const {page} = await createPage(browser,390);
    await useReplayClock(page);
    await page.goto(origin+'/?kits='+seed);
    await page.waitForFunction(() => window.loadingFixture.draws['fixture-hero'] > 0);
    const at = t => captureAt(page,t);
    const colors = await readTeamColors(page);
    const attacking = colors[side ? 0 : 1], defending = colors[side ? 1 : 0];
    function nearest(points,target) {
      return points.reduce((best,p) => Math.hypot(p[0]-target[0],p[1]-target[1]) <
        Math.hypot(best[0]-target[0],best[1]-target[1]) ? p : best);
    }
    function anchor(g,color,target) {
      const feet = g.filter(m => m.kind === 'fill' && m.color === color &&
        m.path.length === 1 && m.path[0].op === 'ellipse');
      return nearest(feet.map(m => m.path[0].args),target);
    }
    // Project a known turf position using the four corners actually drawn in this frame.
    function turfPoint(g,x,y) {
      const [a,b,c,d] = pitchCorners(g);
      const dx=b[0]-c[0], dy=b[1]-c[1], ex=d[0]-c[0], ey=d[1]-c[1];
      const fx=a[0]-b[0]+c[0]-d[0], fy=a[1]-b[1]+c[1]-d[1];
      const q=(fx*ey-fy*ex)/(dx*ey-dy*ex), r=(dx*fy-dy*fx)/(dx*ey-dy*ex);
      const u=(x-38)/344, v=(y-36)/208;
      return a.map((n,i) => (n+(b[i]-n+q*b[i])*u+(d[i]-n+r*d[i])*v)/(1+q*u+r*v));
    }
    function displacement(g,color,x,y) {
      const expected = turfPoint(g,x,y), actual = anchor(g,color,expected);
      return actual.slice(0,2).map((n,i) => n-expected[i]);
    }
    const strikerX = 50+(side ? .72 : .28)*320, keeperX = 50+(side ? .94 : .06)*320;
    async function checkKick(base,windDelay,targetX,targetY) {
      const wind = await at(base+windDelay), contact = await at(base+900), follow = await at(base+1000);
      const dx = targetX-strikerX, dy = targetY-140, len = Math.hypot(dx,dy);
      for (const [g,sign] of [[wind,-1],[follow,1]]) {
        const origin = turfPoint(g,strikerX,140), ahead = turfPoint(g,strikerX+dx/len,140+dy/len);
        const [sx,sy] = displacement(g,attacking,strikerX,140);
        const ax = ahead[0]-origin[0], ay = ahead[1]-origin[1];
        assert.ok(sign*(sx*ax+sy*ay)/(Math.hypot(sx,sy)*Math.hypot(ax,ay))>.98,
          'Backswing and follow-through align with the chosen target');
      }
      const [x,y,r] = contact.find(isBall).path[0].args;
      assert.ok(contact.filter(isBoot).some(m => m.path.some(p => Math.hypot(p.args[0]-x,p.args[1]-y) < r*2)),
        'The turned boot meets the ball at release');
    }
    const palms = g => g.filter(m => m.kind === 'fill' && m.color === '#ffad42');
    assert.equal(palms(await at(2550)).length,4,'Both keepers wear two mitts in the wide shot');
    const heights = [], liveFrames = [], ballXs = [];
    for (const t of [2950,4700,5125,5550,5975,6410]) {
      const g = await at(t), [x,y,r] = g.find(isBall).path[0].args;
      const index = g.findIndex(isContactShadow), [sx,sy] = g[index].path[0].args;
      heights.push((sy-y)/r);
      assert.ok(x-r>0 && x+r<420 && y-r>0 && y+r<280,'Pass stays in frame');
      if (t>=4700 && t<=5975) {
        liveFrames.push(pitchCorners(g)); ballXs.push(x);
        for (const [fx,fy] of [[.44,.22],[.64,.18]]) {
          const [px,py] = turfPoint(g,50+(side ? fx : 1-fx)*320,55+fy*170);
          assert.ok(px>10 && px<410 && py>15 && py<270,'Passer and receiver share the frame');
        }
      }
      if (t === 5550) {
        assert.deepEqual(g[index-1].path.at(-1).args,[x,y],'The lofted trail reaches the airborne ball');
        const rx = 50+(side ? .64 : .36)*320, ry = 55+.18*170;
        const expected = turfPoint(g,rx+(side ? -2.5 : 2.5),ry+3.5);
        const foot = anchor(g,attacking,expected);
        assert.ok(Math.hypot(foot[0]-expected[0],foot[1]-expected[1])<.05,'Receiver checks toward the pass');
      }
      if (t === 6410) {
        const rx = 50+(side ? .64 : .36)*320, ry = 55+.18*170;
        const center = turfPoint(g,rx,ry), reach = turfPoint(g,rx+1.25,ry+1.25);
        assert.ok(Math.hypot(sx-center[0],sy-center[1]) <= 2*Math.hypot(reach[0]-center[0],reach[1]-center[1]),
          'Chip lands within the receiver’s boot reach');
      }
    }
    assert.ok(heights[0] <= 1.05 && heights[1] <= 1.05 && heights[5] <= 1.05,
      'First pass rolls and the second starts and finishes on the turf');
    assert.ok(heights[2]>3 && heights[3]>heights[2] && heights[3]>heights[4] && heights[4]>3,
      'The chip visibly rises and comes down');
    assert.ok(liveFrames.every(frame => JSON.stringify(frame)===JSON.stringify(liveFrames[0])),
      'Main camera holds its view throughout the flight');
    assert.ok(Math.abs(ballXs[0]-ballXs.at(-1))>50,'The pass travels across the TV picture');
    await checkKick(9000,780,side ? 389 : 31,140+.58*7.32*344/105/2);
    const flight = await at(10350);
    const ball = flight.find(isBall).path[0].args, shadow = flight.find(isContactShadow).path[0].args;
    assert.ok(Math.hypot(ball[0]-shadow[0],ball[1]-shadow[1]) > 4*ball[2],'Shot lifts off the turf');
    const shifts = [], meshes = [];
    for (const t of [10830,11020,11650]) {
      const g = await at(t), point = g.find(isContactShadow).path[0].args;
      const net = turfPoint(g,side ? 382+7.4-.14*344/105 : 38-7.4+.14*344/105,140+.58*7.32*344/105/2);
      assert.ok(Math.hypot(point[0]-net[0],point[1]-net[1]) < .01,'Shot finishes inside the opposing net');
      const [x,y,r] = g.find(isBall).path[0].args;
      assert.ok(x-r>0 && x+r<420 && y-r>0 && y+r<280,'Camera contains the goal');
      assert.equal(palms(g).length,2,'The diving keeper keeps both mitts');
      const netting = g.find(m => m.kind === 'stroke' && ['#70867f','#c5d4cd'].includes(m.color));
      assert.ok(netting.path.length >= 600,'Goal close-up shows the finer mesh');
      meshes.push(netting.path);
      shifts.push(Math.hypot(...displacement(g,defending,keeperX,140)));
    }
    assert.ok(shifts[0] < 2 && shifts[1] > 10 && shifts[2] < .01,'Keeper dives late and recovers');
    const moved = meshes[1].filter((point,i) => Math.hypot(...point.args.map((v,j) => v-meshes[2][i].args[j])) > .1);
    assert.ok(moved.length > 5 && moved.length < meshes[1].length*.35,'Only the struck pocket ripples');
    const closeKits = await at(11950);
    for (const color of [attacking,'#384759','#36414b','#46342e']) {
      assert.ok(closeKits.some(m => m.kind === 'fill' && m.color === color),
        'Celebration close-up shows jerseys, shorts, boots and hair');
    }
    const celebrationHeads = g => g.filter(isPlayerHead)
      .map(m => m.path[0].args).filter(([x,y,r]) => x>80 && x<340 && y>20 && y<180 && r>5);
    const before = celebrationHeads(closeKits), jump = celebrationHeads(await at(12450));
    assert.equal(before.length,2); assert.equal(jump.length,2);
    const rise = jump.map((h,i) => before[i][1]-h[1]);
    assert.ok(Math.max(...rise)>9 && Math.abs(rise[0]-rise[1])>4,'Distinct reactions: '+rise);
    const sad = await at(15300), upright = await at(17750);
    const frown = g => g.some(m => m.path.some(p => p.op === 'quadraticCurveTo'));
    assert.ok(frown(sad) && !frown(upright),'Keeper frowns after conceding and recovers before the dissolve');
    const keeper = sad.filter(isPlayerHead)
      .map(m => m.path[0].args).find(([x,y,r]) => Math.abs(x-210)<50 && y>40 && y<180 && r>8);
    assert.ok(keeper,'Sad keeper is in close-up');
    const gloves = palms(sad);
    assert.equal(gloves.length,2);
    assert.ok(gloves.every(glove => polygonArea(glove.path.map(p => p.args)) > keeper[2]*keeper[2]),
      'Each mitt remains readable beside the slumped keeper');
    assert.equal(palms(await at(18550)).length,0,'Gloves dissolve with the upper body');
    await checkKick(31000+9000,800,50+(side ? .64 : .36)*320,55+.82*170);
    const pass = await at(31000+15300);
    assert.ok(!frown(pass) && pass.find(isBall).path[0].args[0]>0 && pass.find(isBall).path[0].args[0]<420,
      'Alternate loop keeps passing play in shot');
    const alternate = await at(62000+3810);
    const outlet = turfPoint(alternate,50+(side ? .25 : .75)*320,55+.62*170);
    const actual = alternate.find(isContactShadow).path[0].args;
    assert.ok(Math.hypot(actual[0]-outlet[0],actual[1]-outlet[1])<12,'The next scoring sequence uses another outlet');
    await page.close();
  }
  console.log('PASS passing and shooting gestures, both attacking directions, airborne finish, net hold and alternating passing loop');
}

async function clubChecks(browser) {
  const {page, errors, external} = await createPage(browser, 390, {deviceScaleFactor: 3});
  const catalog = Object.keys(clubKits);
  for (let i = 0; i < catalog.length; i++) {
    const seed = i === 0 ? '0' : i === 9 ? '0.999' : String((i + 0.5) / 10);
    await page.goto(origin + '/?kits=' + seed);
    await waitDraw(page, 'fixture-hero');
    const colors = await readTeamColors(page);
    checkStand(await captureGeometry(page), colors);
    assert.equal(colors.ids[0], catalog[i], 'Every catalog club can be selected on a new page load');
    await checkPairIdentity(page, colors.ids);
    assert.ok(await page.evaluate(() => typeof window.fixtureRestoreRandom === 'undefined' &&
      new Set([Math.random(), Math.random(), Math.random()]).size > 1),
    'Fixture restores native randomness immediately after the loader chooses kits');
  }
  console.log('PASS ten club choices: distinct primary families, shared hero/compact pair, native randomness restored');

  for (const variant of [
    {seed: '0.999', ids: ['liverpool', 'man-city']},
    {seed: '0.85', ids: ['man-city', 'juventus']},
    {seed: '0.75,0.7', ids: ['juventus', 'dortmund']}
  ]) {
    for (const theme of ['dark', 'light']) {
      // Inspect upright kit geometry on the pass-only loop. Shot checks sample
      // the same figures while the striker and opposing keeper tilt.
      const choices = variant.seed.split(',');
      while (choices.length < 4) choices.push(choices.at(-1));
      await page.goto(origin + '/?kits=' + choices.concat('0').join(','));
      await page.evaluate(theme => localStorage.setItem('futmondo.color-theme', theme), theme);
      await page.reload();
      await waitDraw(page, 'fixture-hero');
      const colors = await readTeamColors(page);
      assert.deepEqual(colors.ids, variant.ids, 'A new document can choose another known club pair');
      const phases = {};
      for (const [name, at] of [['pitch', 350], ['rising', 2510], ['morph', 18900], ['flock', 20500], ['players', 27500]]) {
        const elapsed = await page.evaluate(() => performance.now() - window.loadingFixture.firstDrawAt);
        await page.waitForTimeout(Math.max(0, at - elapsed));
        phases[name] = await captureGeometry(page);
        if (name === 'rising') checkGoalFacing(await captureGeometry(page, 'fixture-compact'), colors);
        if (['rising', 'flock'].includes(name))
          await page.locator('#fixture-parent').screenshot({path: path.join(screenshotDir, variant.ids.join('-') + '-' + theme + '-' + name + '.png')});
      }
      checkTeams(phases, colors);
      await checkPairIdentity(page, variant.ids);
      if (theme === 'light') {
        // Force a different choice only while remounting the decorative nodes;
        // an accidental re-roll is deterministic without perturbing app widgets.
        await page.evaluate(() => {
          window.fixtureSavedRandom = Math.random;
          Math.random = () => 0;
          document.documentElement.dataset.fmTheme = 'dark';
          const hero = document.getElementById('fixture-hero');
          hero.replaceWith(hero.cloneNode(true));
        });
        await waitDraw(page, 'fixture-hero');
        await checkPairIdentity(page, variant.ids);
        await page.evaluate(() => { Math.random = window.fixtureSavedRandom; delete window.fixtureSavedRandom; });
      }
      console.log(`PASS ${variant.ids.join('/')} ${theme}: club accents, readable edges, short shoes and persistent page identity`);
    }
  }
  // Both outlined bodies and black-accent shirts, at the maximum 320-particle
  // hero budget plus the compact instance, exercise the highest draw-call cost.
  await page.setViewportSize({width: 1440, height: 900});
  await page.evaluate(() => localStorage.setItem('futmondo.color-theme', 'light'));
  const cdp = await page.context().newCDPSession(page);
  await cdp.send('Emulation.setCPUThrottlingRate', {rate: 4});
  await page.goto(origin + '/?kits=0.75,0.7,0,0,0');
  await waitDraw(page, 'fixture-hero');
  await page.waitForTimeout(2420);
  const worstGeometry = await captureGeometry(page);
  assert.equal(particleMarks(worstGeometry).length, 0, 'Solid formation skips particle draws before the close-up');
  checkGoalFacing(worstGeometry, await readTeamColors(page));
  await page.locator('#fixture-parent').screenshot({path: path.join(screenshotDir, 'juventus-dortmund-light-worstcase.png')});
  await page.waitForTimeout(2200);
  const samples = await page.evaluate(() => window.loadingFixture.stageSamples);
  assert.ok(samples.length >= 40 && p95(samples) < 33.4, 'Outlined Juventus/Dortmund kits keep the 30 FPS frame budget at 4× CPU');
  console.log(`PASS outlined-kit 4× CPU: stage p95=${p95(samples).toFixed(2)}ms, samples=${samples.length}`);
  await cdp.send('Emulation.setCPUThrottlingRate', {rate: 1});
  await cdp.detach();
  await noOverflow(page);
  assert.deepEqual(errors, []);
  assert.deepEqual(external, []);
  await page.close();
}

async function cameraChecks(browser) {
  for (const [width, fullscreen] of [[1440, false], [390, true], [320, false]]) {
    const {page} = await createPage(browser, width);
    const cdp = await page.context().newCDPSession(page);
    await cdp.send('Emulation.setCPUThrottlingRate', {rate: 4});
    await page.goto(origin + (fullscreen ? '/?fullscreen=1' : '/'));
    await waitDraw(page, 'fixture-hero');
    const phases = {};
    const id = width === 320 ? 'fixture-compact' : 'fixture-hero';
    for (const [name, at] of [['rising', 2510], ['firstReceive', 4150], ['flyby', 6670], ['approach', 9300], ['release', 17950], ['dissolve', 18300]]) {
      const elapsed = await page.evaluate(() => performance.now() - window.loadingFixture.firstDrawAt);
      await page.waitForTimeout(Math.max(0, at - elapsed));
      phases[name] = await captureGeometry(page, id);
    }
    checkGoalFrames(phases.rising);
    checkGoalFacing(phases.rising, await readTeamColors(page));
    const first = pitchCorners(phases.firstReceive)[0], next = pitchCorners(phases.flyby)[0];
    assert.ok(Math.hypot(first[0]-next[0],first[1]-next[1]) > 10, 'Main camera reframes the next passing lane');
    checkAscent(phases);
    const samples = await page.evaluate(() => window.loadingFixture.stageSamples);
    assert.ok(samples.length > 100 && p95(samples) < 33.4, 'Camera sequence fits the 30 FPS budget at 4× CPU');
    console.log(`PASS ${width}px touchline coverage, close-up and release, 4× CPU p95=${p95(samples).toFixed(1)}ms`);
    await page.close();
  }
}

async function visualChecks(browser) {
  for (const width of [1440, 390, 320]) {
    const {page, errors, external} = await createPage(browser, width);
    await page.goto(origin + '/');
    await waitDraw(page, 'fixture-hero');
    const geometry = await page.locator('#fixture-hero canvas').evaluate(canvas => ({width: canvas.width, css: canvas.getBoundingClientRect().width}));
    assert.ok(geometry.width <= geometry.css * 1.5 + 2, 'Canvas device pixel ratio is bounded');
    await noOverflow(page);
    assert.equal(await page.locator('#fixture-hero').getAttribute('aria-hidden'), 'true');
    for (const theme of ['dark', 'light']) {
      await page.evaluate(theme => localStorage.setItem('futmondo.color-theme', theme), theme);
      // Reload resets the shared animation epoch as well as the real markup.
      await page.reload();
      await waitDraw(page, 'fixture-hero');
      const teamColors = await readTeamColors(page);
      assert.deepEqual(teamColors.ids, ['real-madrid', 'barcelona'], 'The main matrix uses a deterministic Madrid/Barcelona pair');
      await checkPairIdentity(page, teamColors.ids);
      const pictures = [], phases = {};
      for (const [name, at] of [['pitch', 350], ['tilted', 1850], ['rising', 2510], ['flyby', 6670], ['approach', 9300], ['release', 17950], ['dissolve', 18300], ['morph', 18900], ['flock', 20500], ['lateFlock', 23300], ['radar', 25300], ['players', 27500], ['return', 30300]]) {
        const elapsed = await page.evaluate(() => performance.now() - window.loadingFixture.firstDrawAt);
        await page.waitForTimeout(Math.max(0, at - elapsed));
        phases[name] = await captureGeometry(page);
        if (name === 'rising') checkGoalFacing(await captureGeometry(page, 'fixture-compact'), teamColors);
        pictures.push(await page.locator('#fixture-hero canvas').evaluate(canvas => canvas.toDataURL()));
        await page.locator('#fixture-parent').screenshot({path: path.join(screenshotDir, `${width}-${theme}-${name}.png`)});
        if (['tilted', 'rising', 'morph'].includes(name))
          await page.locator('#fixture-compact-parent').screenshot({path: path.join(screenshotDir, `${width}-${theme}-${name}-compact.png`)});
      }
      assert.equal(new Set(pictures).size, pictures.length, 'Each loop phase renders changing graphics');
      checkGeometry(phases);
      checkBall(phases);
      assert.deepEqual(particleMarks(phases.flock).map(mark => mark.alpha),
        particleMarks(phases.lateFlock).map(mark => mark.alpha), 'The cloud remains fully formed near the end of its longer stage');
      assert.notDeepEqual(particleMarks(phases.flock), particleMarks(phases.lateFlock), 'The cloud keeps moving throughout the longer stage');
      checkTeams(phases, teamColors);
      checkAscent(phases);
      checkGoalFacing(phases.rising, teamColors);
      const seamElapsed = await page.evaluate(() => performance.now() - window.loadingFixture.firstDrawAt);
      await page.waitForTimeout(Math.max(0, 31100 - seamElapsed));
      const seam = await captureGeometry(page);
      assert.deepEqual(seam, phases.pitch, 'The loop returns to identical field and particle geometry, including mark orientation');
      assert.equal(await page.locator('#fixture-hero canvas').evaluate(canvas => canvas.toDataURL()), pictures[0], 'The complete canvas is identical across the flat loop seam');
      await checkPairIdentity(page, teamColors.ids);
      await noOverflow(page);
      console.log(`PASS ${width}px ${theme}: thirteen loop phases, upward head-first dissolve, 22 solid goal-facing foosball figures, round heads and short shoes, eleven players per club, persistent kit colors, exact seam`);
    }
    const responseMs = await page.evaluate(() => new Promise(resolve => {
      const start = performance.now();
      document.getElementById('fixture-ping').click();
      requestAnimationFrame(() => resolve(performance.now() - start));
    }));
    assert.ok(responseMs < 500, `Control responds while drawing (${responseMs}ms)`);
    await page.locator('#fixture-input').fill('Keyboard remains responsive');
    assert.equal(await page.locator('#fixture-input').inputValue(), 'Keyboard remains responsive');
    const normalSamples = await page.evaluate(() => window.loadingFixture.samples.splice(0));
    const normalStageSamples = await page.evaluate(() => window.loadingFixture.stageSamples.splice(0));
    const cdp = await page.context().newCDPSession(page);
    const untilStage = await page.evaluate(() => (5400 - ((performance.now() - window.loadingFixture.firstDrawAt) % 31000) + 31000) % 31000);
    await page.waitForTimeout(untilStage);
    await page.evaluate(() => { window.loadingFixture.samples = []; window.loadingFixture.stageSamples = []; });
    await cdp.send('Emulation.setCPUThrottlingRate', {rate: 4});
    await page.waitForTimeout(2900);
    const throttledSamples = await page.evaluate(() => window.loadingFixture.samples.splice(0));
    const throttledStageSamples = await page.evaluate(() => window.loadingFixture.stageSamples.splice(0));
    await cdp.send('Emulation.setCPUThrottlingRate', {rate: 1});
    await cdp.detach();
    assert.ok(p95(normalSamples) < 16, 'Normal p95 draw work fits within frame budget');
    assert.ok(p95(throttledSamples) < 33.4, '4× throttled p95 draw work fits 30 FPS budget');
    assert.ok(normalStageSamples.length >= 30 && throttledStageSamples.length >= 20, 'Performance samples include the rotating pitch and rising players');
    assert.ok(p95(normalStageSamples) < 16 && p95(throttledStageSamples) < 33.4, 'The 3D stage stays within the frame budget');

    await page.locator('#fixture-dark').click();
    await page.waitForFunction(() => window.loadingFixture.goalColors['fixture-hero'] === '#e6eef4');
    await page.locator('#fixture-light').click();
    await page.waitForFunction(() => window.loadingFixture.goalColors['fixture-hero'] === '#43566a');
    await page.evaluate(() => document.getElementById('fixture-parent').style.width = '0px');
    await stopped(page, ['fixture-hero']);
    await page.evaluate(() => document.getElementById('fixture-parent').style.width = '');
    await waitDraw(page, 'fixture-hero');
    await page.locator('#fixture-hero canvas').evaluate(canvas => canvas.dispatchEvent(new Event('contextlost')));
    await stopped(page, ['fixture-hero']);
    assert.equal(await page.locator('#fixture-hero .fm-loading-fallback').isVisible(), true);
    await page.locator('#fixture-hero canvas').evaluate(canvas => canvas.dispatchEvent(new Event('contextrestored')));
    await waitDraw(page, 'fixture-hero');

    await page.evaluate(() => { document.getElementById('fixture-parent').style.display = 'none'; document.getElementById('fixture-compact-parent').style.display = 'none'; });
    await stopped(page, ['fixture-hero', 'fixture-compact']);
    const callbacksBefore = await page.evaluate(() => window.loadingFixture.callbacks);
    await page.waitForTimeout(300);
    assert.ok(await page.evaluate(() => window.loadingFixture.callbacks) - callbacksBefore <= 2, 'No recurring animation callbacks while all instances are hidden');
    await page.evaluate(() => { document.getElementById('fixture-parent').style.display = ''; document.getElementById('fixture-compact-parent').style.display = ''; });
    await waitDraw(page, 'fixture-hero');
    await page.evaluate(() => {
      Object.defineProperty(document, 'hidden', {configurable: true, get: () => window.fixtureHidden === true});
      window.fixtureHidden = true;
      document.dispatchEvent(new Event('visibilitychange'));
    });
    await stopped(page, ['fixture-hero', 'fixture-compact']);
    await page.evaluate(() => { window.fixtureHidden = false; document.dispatchEvent(new Event('visibilitychange')); });
    await waitDraw(page, 'fixture-hero');
    await page.emulateMedia({reducedMotion: 'reduce'});
    await stopped(page, ['fixture-hero', 'fixture-compact']);
    assert.equal(await page.locator('#fixture-hero .fm-loading-fallback').isVisible(), true);
    await page.emulateMedia({reducedMotion: 'no-preference'});
    await waitDraw(page, 'fixture-hero');
    for (let i = 0; i < 20; i++) {
      await page.evaluate(() => {
        const current = document.getElementById('fixture-hero');
        current.replaceWith(current.cloneNode(true));
      });
      await waitDraw(page, 'fixture-hero');
    }
    await checkPairIdentity(page, ['real-madrid', 'barcelona']);
    const countBefore = await draws(page, 'fixture-hero');
    await page.waitForTimeout(1000);
    const rate = await draws(page, 'fixture-hero') - countBefore;
    assert.ok(rate >= 10 && rate <= 33, `Remounts retain one capped renderer (${rate} frames/s)`);
    await page.evaluate(() => { document.getElementById('fixture-hero').remove(); document.getElementById('fixture-compact').remove(); });
    await stopped(page, ['fixture-hero', 'fixture-compact']);
    assert.deepEqual(errors, []);
    assert.deepEqual(external, []);
    console.log(`PASS ${width}px: response=${responseMs.toFixed(1)}ms, p95 draw=${p95(normalSamples).toFixed(2)}ms, 3D=${p95(normalStageSamples).toFixed(2)}ms, 3D 4x=${p95(throttledStageSamples).toFixed(2)}ms; hide/resume, visibility, motion preference, repeated mounts, removal, external requests=0`);
    await page.close();
  }
  for (const fallback of ['reduced-motion', 'canvas-unavailable']) {
    const {page, errors, external} = await createPage(browser, 320, fallback === 'reduced-motion' ? {reducedMotion: 'reduce'} : {});
    if (fallback === 'canvas-unavailable') await page.addInitScript(() => {
      const original = HTMLCanvasElement.prototype.getContext;
      HTMLCanvasElement.prototype.getContext = function(type, ...args) {
        return type === '2d' && this.closest('[data-fm-loading]') ? null : original.call(this, type, ...args);
      };
    });
    await page.goto(origin + '/');
    await page.locator('#fixture-hero .fm-loading-fallback').waitFor();
    await stopped(page, ['fixture-hero', 'fixture-compact']);
    assert.equal(await draws(page, 'fixture-hero'), 0);
    await noOverflow(page);
    await page.screenshot({path: path.join(screenshotDir, `320-${fallback}.png`)});
    assert.deepEqual(errors, []);
    assert.deepEqual(external, []);
    await page.close();
    console.log('PASS initial ' + fallback + ': static illustration, no animated draws');
  }
  await pitchMarkingChecks(browser);
  await ballStartChecks(browser);
  await shotChecks(browser);
  await fullscreenChecks(browser);
  await clubChecks(browser);
  const files = ['www/loading-visual.js', 'www/loading-visual.css', 'loading_visual.R'];
  const bytes = zlib.gzipSync(Buffer.concat(files.map(file => fs.readFileSync(file)))).length;
  assert.ok(bytes <= 23 * 1024, `New assets/helper gzip budget (${bytes} bytes)`);
  console.log(`PASS added assets + helper gzip=${bytes} bytes; screenshots=${screenshotDir}`);
}

async function appChecks(browser) {
  for (const width of [1440, 320]) {
    const {page, errors} = await createPage(browser, width);
    await page.goto(origin + '/', {waitUntil: 'domcontentloaded'});
    await page.locator('.waiter-overlay .fm-loading-launch').waitFor();
    if (width === 320) await checkLaunchLayout(page, '#fm-launch-visual');
    const publicId = 'login-welcome_visual';
    assert.equal(await draws(page, publicId), 0, 'The welcome animation defers to the launch overlay');
    await page.screenshot({path: path.join(screenshotDir, `${width}-app-launch.png`)});
    await page.locator('.waiter-overlay').waitFor({state: 'hidden'});
    const launch = await page.locator('.waiter-overlay [data-fm-loading]').getAttribute('id');
    await stopped(page, [launch]);
    await waitDraw(page, publicId);
    const control = page.locator('.main-header .fm-language-control');
    if (width === 320) await chooseLanguage(control, 'es-ES');
    await page.locator('#login-open_login').click();
    await stopped(page, [publicId]);
    await page.locator('#login-user_name').fill('offline@example.invalid');
    await page.locator('#login-password').fill('fixture');
    await page.locator('#login-login_button').click();
    const loading = page.locator('#startup_status [data-fm-loading]');
    await loading.waitFor();
    assert.equal(await loading.evaluate(el => el.closest('details') === null), true, 'Animation is outside the collapsed information disclosure');
    const caption = page.locator('#startup_status [role="status"]');
    const spanish = 'Has iniciado sesión. Cargando tus ligas…';
    const english = 'Signed in. Loading your leagues…';
    await caption.getByText(width === 320 ? spanish : english, {exact: true}).waitFor();
    if (width === 320) {
      await caption.getByText('Aún cargando los datos de LigaRadar...', {exact: true}).waitFor();
      assert.equal((await caption.innerText()).replace(/\s+/g, ' ').trim(),
        spanish + ' Aún cargando los datos de LigaRadar...');
      await chooseLanguage(control, 'en');
      assert.equal((await caption.innerText()).replace(/\s+/g, ' ').trim(),
        english + ' Still loading data from LigaRadar…');
    }
    const startupId = await loading.getAttribute('id');
    await waitDraw(page, startupId);
    await page.screenshot({path: path.join(screenshotDir, `${width}-app-leagues.png`)});
    await page.locator('.sidebar-menu a[data-value="today"]').evaluate(link=>link.click());
    await page.locator('#startup_status').filter({hasText: "Loading today's market…"}).waitFor();
    await loading.waitFor();
    await page.screenshot({path: path.join(screenshotDir, `${width}-app-market.png`)});
    await loading.waitFor({state: 'detached'});
    await stopped(page, [startupId, launch]);
    for (const stage of ['partial', 'failed', 'empty']) {
      await page.evaluate(stage => Shiny.setInputValue('fixture_startup_stage', stage, {priority: 'event'}), stage);
      const text = stage === 'partial' ? 'Some sections could not load' : stage === 'failed' ? 'The first page could not load' : 'No supported leagues are available';
      // The current disclosure manager adopts settled feedback into its page
      // information panel, leaving an origin marker in #startup_status.
      const feedback = page.locator('.fm-info-panel .startup-feedback').filter({hasText: text});
      await feedback.waitFor({state: 'attached'});
      const panel = page.locator('.fm-info-panel').filter({hasText: text});
      if (!await panel.evaluate(el => el.open)) await panel.locator(':scope > summary').click();
      await feedback.waitFor({state: 'visible'});
      assert.equal(await page.locator('#startup_status [data-fm-loading]').count(), 0, `${stage} has no continuing animation`);
      if (stage !== 'empty') {
        assert.equal(await page.locator('#retry_startup').isVisible(), true, `${stage} retains the Retry action`);
      } else assert.equal(await page.locator('#retry_startup').count(), 0);
    }
    await page.evaluate(() => {
      window.loadingAppStats = null;
      Shiny.addCustomMessageHandler('fixture-stats', stats => { window.loadingAppStats = stats; });
      Shiny.setInputValue('fixture_snapshot', Math.random(), {priority: 'event'});
    });
    await page.waitForFunction(() => window.loadingAppStats !== null);
    assert.equal(await page.evaluate(() => window.loadingAppStats.http), 0, 'Offline startup attempts no real HTTP');
    await noOverflow(page);
    assert.deepEqual(errors, []);
    console.log(`PASS actual app ${width}px: launch dismisses/stops; leagues → market → ready; partial/failed retain Retry, empty settles, no animation after completion, HTTP attempts=0`);
    await page.close();
  }
}

(async () => {
  const executablePath = process.env.FUTMONDO_TEST_CHROMIUM || '/tmp/futmondo-browsers/chromium_headless_shell-1194/chrome-linux/headless_shell';
  const browser = await chromium.launch({headless: true, executablePath, args: ['--no-sandbox']});
  try { await (fullApp ? appChecks(browser) : process.argv.includes("--shots-only") ? shotChecks(browser) : process.argv.includes("--markings-only") ? pitchMarkingChecks(browser) : process.argv.includes("--ball-start-only") ? ballStartChecks(browser) : process.argv.includes("--camera-only") ? cameraChecks(browser) : process.argv.includes("--fullscreen-only") ? fullscreenChecks(browser) : process.argv.includes("--clubs-only") ? clubChecks(browser) : visualChecks(browser)); }
  finally { await browser.close(); }
})().catch(error => { console.error(error.stack); process.exitCode = 1; });
