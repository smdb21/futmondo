(function () {
  'use strict';
  var selector = '[data-fm-loading]';
  var instances = new Map();
  var reduced = window.matchMedia('(prefers-reduced-motion: reduce)');
  var frame = 0;
  var epoch = null;
  var lastFrame = -Infinity;
  var tau = Math.PI * 2;
  var riseStart = .8, riseDuration = 1.15;
  var playStart = 1.2, possession = 2.6, trapTime = .9, shotTime = .9;
  var fieldStart = 2.85, shotLeg = 3, lastPassLeg = 6;
  var goalTime = playStart+shotLeg*possession+trapTime+shotTime;
  var celebrationCut = goalTime+1.1, keeperCut = celebrationCut+2.5;
  var takeoffStart = 18, takeoffDuration = 1.7;
  var flockStart = takeoffStart + takeoffDuration;
  var radarStart = flockStart + 4.3, radarDuration = 2;
  var detectionStart = radarStart + radarDuration;
  var returnStart = detectionStart + 3, returnDuration = 2;
  var loopDuration = returnStart + returnDuration;
  var root = document.documentElement;
  var palette;
  var pendingSync = false;
  // Classic club color schemes; select once per page, never per frame or theme.
  // Keep different primary-color families so both teams remain distinguishable.
  var clubs = [
    { id: 'real-madrid', family: 'white', base: ['#f7f8fc','#f7f8fc'] },
    { id: 'barcelona', family: 'blue', base: ['#356ed1','#2456a6'], stripe: ['#cf3659','#b9234b'] },
    { id: 'atletico', family: 'red', base: ['#e64a57','#b92338'], stripe: ['#f7f8fc','#f7f8fc'] },
    { id: 'betis', family: 'green', base: ['#36b97b','#087846'], stripe: ['#f7f8fc','#f7f8fc'] },
    { id: 'inter', family: 'blue', base: ['#4082df','#1759a8'], stripe: ['#111827','#111827'] },
    { id: 'milan', family: 'red', base: ['#e74a4f','#ba2331'], stripe: ['#111827','#111827'] },
    { id: 'dortmund', family: 'yellow', base: ['#f5d638','#f5d638'], stripe: ['#111827','#111827'], edge: '#806000' },
    { id: 'juventus', family: 'white', base: ['#f7f8fc','#f7f8fc'], stripe: ['#111827','#111827'] },
    { id: 'man-city', family: 'blue', base: ['#7dc9ef','#7dc9ef'], edge: '#376b83' },
    { id: 'liverpool', family: 'red', base: ['#ee4c5b','#bb1f38'] }
  ];
  var firstClub = clubs[Math.floor(Math.random()*clubs.length)];
  var opponents = clubs.filter(function (club) { return club.family !== firstClub.family; });
  var selectedClubs = [firstClub,opponents[Math.floor(Math.random()*opponents.length)]];
  var teamIds = selectedClubs.map(function (club) { return club.id; }).join(' ');
  var leftGoal = 38, rightGoal = 382, farTouchline = 36, nearTouchline = 244;
  var unitsPerMetre = (rightGoal-leftGoal)/105;
  var playerScale = 1.8*unitsPerMetre/30;
  var ballRadius = .14*unitsPerMetre, penaltySpotRadius = .11*unitsPerMetre;
  var penaltySpots = [leftGoal+11*unitsPerMetre,rightGoal-11*unitsPerMetre];
  var spotRing = [];
  for (var dot = 0; dot < 12; dot++) spotRing.push([Math.cos(dot*tau/12),Math.sin(dot*tau/12)]);
  var paths = [
    [[leftGoal,farTouchline],[rightGoal,farTouchline],[rightGoal,nearTouchline],[leftGoal,nearTouchline],[leftGoal,farTouchline]],
    [[210,farTouchline],[210,nearTouchline]],
    [[leftGoal,91],[87,91],[87,189],[leftGoal,189]],
    [[rightGoal,91],[333,91],[333,189],[rightGoal,189]],
    [[leftGoal,116],[56,116],[56,164],[leftGoal,164]],
    [[rightGoal,116],[364,116],[364,164],[rightGoal,164]]
  ];
  // Local coordinates are outward depth, position across the goal, and height.
  var goalHalf = 7.32*unitsPerMetre/2, crossbar = 2.44*unitsPerMetre;
  var postA = 140-goalHalf, postB = 140+goalHalf;
  // Tied diamonds share knot positions across a sagging roof, back and side curtains.
  function makeGoalNet(columns, rows) {
    var knots = [], edges = [], rim = [], pull = [];
    function sheet(cols, bands, point) {
      var stride = cols+1;
      for (var row = 0; row <= bands; row++) for (var col = 0; col <= cols; col++) {
        var index = knots.length;
        knots.push(point(col/cols,row/bands));
        if (row && (col+row)%2 === 0) {
          if (col) edges.push(index-stride-1,index);
          if (col < cols) edges.push(index,index-stride+1);
        }
        if (row === bands && col) rim.push(index-1,index);
        if (row && (col === 0 || col === cols)) rim.push(index-stride,index);
      }
    }
    function roofHeight(u,v) {
      return crossbar-v*(.65+.85*Math.sin(Math.PI*u))-.45*Math.sin(Math.PI*v);
    }
    sheet(columns,rows,function (u,v) {
      var bow = Math.sin(Math.PI*u)*Math.sin(Math.PI*v);
      return [6+1.4*v+.9*bow,mix(postA,postB,u),roofHeight(u,1)*(1-v)];
    });
    sheet(columns,rows/2,function (u,v) {
      return [6*v,mix(postA,postB,u),roofHeight(u,v)];
    });
    for (var end of [-1,1]) {
      sheet(rows/2,rows,function (u,v) {
        return [u*(6+1.4*v),140+end*(goalHalf+.25*Math.sin(Math.PI*u)*Math.sin(Math.PI*v)),
          roofHeight(0,u)*(1-v)];
      });
    }
    for (var p of knots) {
      var dy = (p[1]-netTarget.y)/5, dz = (p[2]-1.5)/2.8;
      pull.push(Math.max(0,1-dy*dy-dz*dz)*Math.min(1,p[2])*Math.min(1,p[0]/6));
    }
    return {knots:knots,edges:edges,rim:rim,pull:pull,xy:new Float64Array(knots.length*2)};
  }
  var circle = [];
  for (var c = 0; c <= 48; c++) circle.push([210 + 36 * Math.cos(c * tau / 48), 140 + 36 * Math.sin(c * tau / 48)]);
  paths.push(circle);
  // A continuous stand runs from the left goal end through a quarter circle
  // to the far touchline. Stations follow each section; Y sets the row radius.
  var standLeft = 46, cornerY = 52, endY = 238;
  var roofRear = -99, roofFront = -24, roofHeight = 99;
  var endStand = {length:endY-cornerY, bays:5, colorOffset:0};
  var cornerStand = {length:123, bays:3, colorOffset:5};
  var sideStand = {length:328, bays:8, colorOffset:8};
  var stands = [endStand,cornerStand,sideStand];
  var terraceFaces = [], standBounds = [];
  function standPanel(tone, points, shade) {
    terraceFaces.push({tone:tone, points:points, shade:shade || 1});
  }
  function strip(left, right, front, top, rear, back) {
    return [[left,front,top],[right,front,top],[right,rear,back],[left,rear,back]];
  }
  function standPoint(section, station, y, z) {
    if (section === sideStand) return [standLeft+station,y,z];
    if (section === endStand) return [standLeft-cornerY+y,endY-station,z];
    var angle = Math.PI/2*station/section.length, radius = cornerY-y;
    return [standLeft-radius*Math.cos(angle),cornerY-radius*Math.sin(angle),z];
  }
  function band(section, left, right, front, top, rear, back) {
    var points = [], step = section.length/12;
    while (left < right) {
      var next = section === cornerStand ? Math.min(right,(Math.floor(left/step)+1)*step) : right;
      points.push(standPoint(section,left,front,top),standPoint(section,next,front,top),
        standPoint(section,next,rear,back),standPoint(section,left,rear,back));
      left = next;
    }
    return points;
  }
  function deck(section, front, level, rows, rise) {
    var rear = front-2.5*rows, back = level+rows*rise;
    var length = section.length, bay = length/section.bays;
    standPanel('#68777e',band(section,0,length,front,level === 35 ? 26 : 0,front,level));
    if (section !== cornerStand) {
      var tip = section === sideStand ? length : 0;
      standPanel('#78888c',[standPoint(section,tip,front,0),standPoint(section,tip,front,level),
        standPoint(section,tip,rear,back),standPoint(section,tip,rear,0)]);
    }
    standPanel('#b6c1bf',band(section,0,length,front,level,rear,back));
    for (var sector = 0; sector < section.bays; sector++) {
      standPanel((sector+section.colorOffset)%2 ? 'homeStripe' : 'homeBase',
        band(section,sector*bay+1.6,(sector+1)*bay-1.6,front,level,rear,back));
    }
    var joints = [], rowEdges = [];
    for (var seat = 2; seat < length-1; seat += 2)
      joints.push.apply(joints,band(section,seat,seat+.4,front,level,rear,back));
    standPanel('#273944',joints,.38);
    for (var row = 0; row < rows; row++) {
      var y = front-row*2.5, z = level+row*rise;
      rowEdges.push.apply(rowEdges,band(section,0,length,y,z,y-.65,z+.26*rise));
    }
    standPanel('#283940',rowEdges,.46);
  }
  stands.forEach(function(section) {
    var length = section.length, bay = length/section.bays;
    for (var pier = 0; pier < section.bays; pier++)
      standPanel('#50666d',band(section,pier*bay,pier*bay+1.5,roofRear,0,roofRear,94));
  });
  stands.forEach(function(section) { deck(section,-25,35,28,1.8); });
  stands.forEach(function(section) {
    var length = section.length, bay = length/section.bays;
    standPanel('#455860',band(section,0,length,-25,26,-25,35));
    for (var door = 1; door < section.bays; door++) {
      var center = door*bay;
      standPanel('#25343b',band(section,center-3.5,center+3.5,-25,26,-25,32.5));
    }
    standPanel('#d1d9d6',band(section,0,length,-22,26,-25,26));
    standPanel('#d1d9d6',band(section,0,length,-25,33.5,-25,35));
  });
  stands.forEach(function(section) { deck(section,28,2,20,1.2); });
  // The tunnel cuts through the lowest rows and exits at halfway.
  standPanel('#839397',strip(200,220,35,0,23,0));
  standPanel('#243239',strip(200,220,28,0,28,9));
  standPanel('#586b71',[[200,31,0],[202,28,0],[202,28,8],[200,31,8]]);
  standPanel('#667980',[[218,28,0],[220,31,0],[220,31,8],[218,28,8]]);
  standPanel('#b9c7c8',strip(198,222,31,9,13,9.2));
  standPanel('#71858a',strip(198,222,31,8,31,9));
  // Pale metal roof, raised leading edge and exposed diagonal truss bracing.
  stands.forEach(function(section) {
    var length = section.length, ribWidth = length/(section.bays*2);
    var roof = band(section,0,length,roofFront,roofHeight,roofRear,94);
    standPanel('#8da3a8',roof);
    standPanel('#415962',band(section,0,length,roofFront,roofHeight-4,roofFront,roofHeight));
    var seams = [], braces = [];
    for (var rib = 0; rib < section.bays*2; rib++) {
      var x = rib*ribWidth;
      seams.push.apply(seams,band(section,x,x+.8,roofFront,roofHeight,roofRear,94));
      braces.push(standPoint(section,x,roofFront,roofHeight-3.5),standPoint(section,x+1.8,roofFront,roofHeight-3.5),
        standPoint(section,x+ribWidth,roofFront,roofHeight-.5),standPoint(section,x+ribWidth-1.8,roofFront,roofHeight-.5));
    }
    standPanel('#c5d1d0',seams);
    standPanel('#acbdbf',braces);
    for (var q = 0; q < roof.length; q += 4) standBounds.push(roof[q],roof[q+3]);
    standBounds.push(roof[roof.length-2],roof[roof.length-3],standPoint(section,0,28,0),
      standPoint(section,length,28,0));
  });
  // The open fronts face the pitch. Clear shelters leave the seats visible from behind.
  var dugoutFaces = [];
  [146,230].forEach(function(left, team) {
    var right = left+44;
    function panel(tone, points, shade) { dugoutFaces.push({tone:tone, points:points, shade:shade || 1}); }
    panel('#718187',strip(left,right,250,0,260,0));
    var seats = [];
    for (var i = 0; i < 8; i++) {
      var x = left+2+i*5;
      seats.push.apply(seats,strip(x,x+4,252.5,1.6,256,1.6));
      seats.push.apply(seats,strip(x,x+4,256,1.6,257,3.8));
    }
    panel(team ? 'awayBase' : 'homeBase',seats);
    panel('#b3cbd0',strip(left,right,249.5,8.5,260,7),.35);
    panel('#a7bdc4',strip(left,right,260,7,260,0),.22);
    panel('#455d68',strip(left,right,249.5,8.5,249.5,7.9));
    for (var end of [left,right-1]) {
      panel('#526c75',strip(end,end+1,249.5,8.5,260,7));
      panel('#526c75',strip(end,end+1,260,7,260,0));
    }
    standBounds.push([left,260,0],[right,260,0],[left,249.5,8.5],[right,249.5,8.5]);
  });
  var formation = [[.06,.5],[.22,.15],[.25,.38],[.25,.62],[.22,.85],[.44,.22],[.41,.5],[.44,.78],[.64,.18],[.72,.5],[.64,.82]];
  var actors = [];
  for (var team = 0; team < 2; team++) {
    formation.forEach(function (f, index) {
      actors.push({ x: 50 + (team ? 1-f[0] : f[0])*320, y: 55+f[1]*170,
        skin: (team+index)%4, team: team, keeper: index === 0, facing: team ? -1 : 1, delay: (index % 4)*.12 });
    });
  }
  // Start at a random outfield player's boot, then exchange passes within that team.
  var passOrder = [1,5,8,9,10,7,4,3,6,2];
  var firstReceiver = Math.floor(Math.random()*passOrder.length);
  var teamOffset = Math.random() < .5 ? 0 : formation.length;
  var passRoute = passOrder.map(function (_, i) {
    return actors[teamOffset+passOrder[(firstReceiver+i)%passOrder.length]];
  });
  // Alternate passing and finishing loops; all instances share the same play.
  var firstShotLoop = Math.random() < .5 ? 1 : 0;
  var striker = actors[teamOffset+9];
  if (passOrder[(firstReceiver+shotLeg-1)%passOrder.length] === 9) striker = actors[teamOffset+10];
  var opposingKeeper = actors[teamOffset ? 0 : formation.length];
  var netTarget = {x:striker.facing > 0 ? rightGoal+7.4-ballRadius : leftGoal-7.4+ballRadius,
    y:140+(striker.y <= 140 ? 1 : -1)*goalHalf*.58};
  var distantNet = makeGoalNet(8,4), matchNet = makeGoalNet(24,8);
  function wrapAngle(angle) { return Math.atan2(Math.sin(angle),Math.cos(angle)); }
  var markers = actors.filter(function (actor) { return actor.team !== striker.team && !actor.keeper; });
  function passSequence(finishing,variation) {
    var last = finishing ? shotLeg : lastPassLeg, steps = [];
    for (var i = 0; i <= last; i++) {
      var slot = variation && i === 1 ? lastPassLeg+1 : i;
      var actor = finishing && i === last ? striker : passRoute[slot];
      steps.push({actor:actor,style:(firstReceiver+i+variation)%3});
    }
    var reach = 6*playerScale;
    // Work backwards from each receiving boot so the release axis is the pass line.
    for (var j = last; j >= 0; j--) {
      var s = steps[j], a = s.actor, next = steps[j+1];
      var end = next ? next.catchPoint : finishing ? netTarget : a;
      s.send = next || finishing ? wrapAngle(Math.atan2(end.y-a.y,end.x-a.x)-(a.facing<0 ? Math.PI : 0)) : 0;
      var previous = j ? steps[j-1].actor : a;
      var incoming = Math.atan2(previous.y-a.y,previous.x-a.x)-(a.facing<0 ? Math.PI : 0);
      s.receive = j ? wrapAngle(s.send+Math.max(-1,Math.min(1,wrapAngle(incoming-s.send)))*.85) : 0;
      s.catchPoint = {x:a.x+reach*a.facing*Math.cos(s.receive),y:a.y+reach*a.facing*Math.sin(s.receive)};
      s.x = a.x+reach*a.facing*Math.cos(s.send); s.y = a.y+reach*a.facing*Math.sin(s.send);
      s.end = end; s.distance = Math.hypot(end.x-s.x,end.y-s.y);
      s.marker = markers.reduce(function (m,n) {
        return Math.hypot(end.x-n.x,end.y-n.y) < Math.hypot(end.x-m.x,end.y-m.y) ? n : m;
      });
      var gap = Math.max(1,Math.hypot(end.x-s.marker.x,end.y-s.marker.y));
      s.coverX = 3*(end.x-s.marker.x)/gap; s.coverY = 3*(end.y-s.marker.y)/gap;
      s.frameX = mix(a.x,end.x,.53); s.frameY = mix(a.y,end.y,.53);
      var angle = Math.atan2(210-s.frameX,520-s.frameY);
      var dx = end.x-a.x, dy = end.y-a.y;
      s.width = Math.abs(dx*Math.cos(angle)-dy*Math.sin(angle))+8;
      s.height = .65*Math.abs(dx*Math.sin(angle)+dy*Math.cos(angle))+14;
    }
    var distance = 0;
    steps.forEach(function (s) { s.start = distance; distance += s.distance; });
    return steps;
  }
  var passingPlays = [passSequence(false,0),passSequence(false,1)];
  var scoringPlays = [passSequence(true,0),passSequence(true,1)];
  var teammate = actors.filter(function (actor) {
    return actor.team === striker.team && actor !== striker && actor !== actors[teamOffset];
  }).reduce(function (nearest,actor) {
    return Math.hypot(actor.x-striker.x,actor.y-striker.y) <
      Math.hypot(nearest.x-striker.x,nearest.y-striker.y) ? actor : nearest;
  });
  var joinX = striker.x-5.5*striker.facing-teammate.x, joinY = striker.y+2-teammate.y;

  // Molded table-football body with a short shoe, not a projecting plinth.
  var figurine = [[-2,24],[-5.5,22],[-6,16],[-3.5,14],[-2.5,3],[-3.2,3],
    [-3.2,0],[3.2,0],[3.2,3],[2.5,3],[3.5,14],[6,16],[5.5,22],[2,24]];
  // Local X is forward toward the opponent's goal; shirt width lies across Y.
  function frontDepth(width, z) { return z < 3 || (z === 3 && Math.abs(width) >= 3) ? 3.2 : z < 14 ? 2.2 : 3; }
  var frontFace = figurine.map(function (v) { return [frontDepth(v[0],v[1]),v[0],v[1]]; });
  var backFace = figurine.map(function (v) { return [v[1] <= 3 ? -1.6 : -2.5,v[0],v[1]]; });
  var sideFace = frontFace.slice(7).concat(backFace.slice(7).reverse());
  var shirtTop = [[-2.5,-2,24],[3,-2,24],[3,2,24],[-2.5,2,24]];
  var footTop = [[-1.6,-3.2,3],[3.2,-3.2,3],[3.2,3.2,3],[-1.6,3.2,3]];
  function oppositeSide(vertices) { return vertices.map(function (v) { return [v[0],-v[1],v[2]]; }); }
  // Horizontal sections in local (height, forward, lateral, depth, width) units.
  // Bevels give the kit a rounded silhouette with just eight reusable side panels.
  var bevel = [[1,-.48],[1,.48],[.65,1],[-.65,1],[-1,.48],[-1,-.48],[-.65,-1],[.65,-1]];
  function mold(sections, hand) {
    var rings = sections.map(function (s) {
      return bevel.map(function (p) {
        return [s[1]+p[0]*s[3],hand*s[2]+p[1]*s[4],s[0]];
      });
    });
    var panels = bevel.map(function (p,i) {
      var j = (i+1)%8, a = rings.map(function (r) { return r[i]; });
      return a.concat(rings.map(function (r) { return r[j]; }).reverse());
    });
    // At match distance each garment needs only its outer contour. Join the
    // four visible panels and their cap once for each of the eight viewpoints.
    var top = rings[rings.length-1], bottom = rings[0];
    var profiles = bevel.map(function (_,i) {
      var far = (i+4)%8;
      return [bottom[i],bottom[(i+1)%8],bottom[(i+2)%8],bottom[(i+3)%8]].concat(
        rings.map(function (ring) { return ring[far]; }),
        [top[(i+5)%8],top[(i+6)%8],top[(i+7)%8]],
        rings.slice(1).reverse().map(function (ring) { return ring[i]; }));
    });
    return {panels:panels, top:top, profiles:profiles};
  }
  var jersey = mold([[13,0,0,2.5,3.6],[16,0,0,2.9,4],[20.3,.1,0,3.2,5],
    [22.6,0,0,2.6,4.7],[23.7,0,0,1.7,2.2]],1);
  var collar = mold([[23.2,0,0,1.6,2],[24.8,.1,0,1.5,1.6]],1);
  var limbs = [-1,1].map(function (hand) {
    // Stagger the boots along X so both legs read even from the touchline.
    var step = hand*.95;
    return {
      boot:mold([[0,step+.7,2.6,2.8,1.5],[.8,step+1,2.6,2.9,1.65],
        [1.6,step+.8,2.6,2.4,1.5],[2.4,step-.3,2.6,1.35,1.3]],hand),
      sock:mold([[1.7,step-.3,2.6,1.25,1.2],[4.8,step-.45,2.55,1.6,1.45],
        [7.6,step+.25,2.4,1.5,1.5]],hand),
      thigh:mold([[7.5,step+.25,2.4,1.45,1.5],[10.9,.4*step,2.15,1.95,1.85]],hand),
      shorts:mold([[10.2,.4*step,2.15,2.15,2.05],[13.5,0,1.9,2.65,2.15],[14.2,0,1.9,2.3,1.9]],hand),
      sleeve:mold([[18.1,.3,5.25,1.85,1.65],[20.8,.1,4.9,2.15,2.05],[22.2,0,4.1,1.7,1.8]],hand),
      arm:mold([[12.8,2.8,6.55,1.05,1.05],[14.6,2.4,6.65,1.25,1.25],
        [16.6,.25,6.2,1.4,1.3],[18.8,.3,5.5,1.5,1.35]],hand),
      keeperArm:mold([[16.3,2.8,7.5,1.35,1.4],[17.4,1.2,7.2,1.55,1.5],[19.1,.3,5.5,1.6,1.4]],hand)
    };
  });
  function paintTones(hex) {
    var n = parseInt(hex.slice(1),16);
    return [1,.86,.69,1.09].map(function (light) {
      return '#' + [n>>16,(n>>8)&255,n&255].map(function (v) {
        return Math.min(255,Math.round(v*light)).toString(16).padStart(2,'0');
      }).join('');
    });
  }
  var boots = paintTones('#36414b'), shorts = paintTones('#384759');
  var complexions = ['#cf9069','#995f43','#e3ad85','#ac7453'].map(paintTones);
  var chestStripe = [[2.5,-1.2,13],[2.5,1.2,13],[3.3,1.35,20.3],[2.6,1.3,22.6],
    [1.7,1,23.7],[1.7,-1,23.7],[2.6,-1.3,22.6],[3.3,-1.35,20.3]];
  var backChestStripe = chestStripe.map(function (p) { return [-p[0],p[1],p[2]]; });
  // Mitten outlines in hand space. The thumb extends sideways from the palm.
  var glovePalm = [[-.46,.15],[-.57,.4],[-.56,.78],[-.45,.94],[-.28,1.02],
    [.18,1.04],[.36,.98],[.43,.85],[.40,.57],[.55,.66],[.69,.66],[.77,.54],
    [.76,.43],[.59,.25],[.4,.14]];
  var gloveCuff = [[-.4,-.1],[-.48,.18],[.43,.22],[.39,-.09]];
  var oppositeFace = oppositeSide(sideFace);
  // A stripe on both shirt planes stays readable while players face the goals.
  var frontStripe = [[3,-1.6,14],[3,1.6,14],[3,1.6,23],[3,-1.6,23]];
  var backStripe = frontStripe.map(function (v) { return [-2.5,v[1],v[2]]; });
  var sideStripe = [[-.5,6,16],[1.8,6,16],[1.8,5.5,22],[-.5,5.5,22]];
  var oppositeStripe = oppositeSide(sideStripe);
  function clamp(x) { return Math.max(0, Math.min(1, x)); }
  function ease(x) { x = clamp(x); return x * x * x * (x * (x * 6 - 15) + 10); }
  function mix(a, b, w) { return a + (b - a) * w; }
  function laneScale(lane,height) {
    return Math.min(6.5,315/lane.width,.65*height/lane.height);
  }
  function cameraAt(t, instance, play) {
    var turn = ease((t-.8)/1.75);
    var yaw = turn*(-.32 + .54*ease((t-1.9)/.6));
    var tilt = turn*.96;
    // Initialize projection and pose slots together; every stadium vertex uses this object.
    var camera = { cy: Math.cos(yaw), sy: Math.sin(yaw), ct: Math.cos(tilt),
      st: Math.sin(tilt), zoom: 1-.08*turn, lift: 0, approach: 0, turn: turn,
      aimX: 142, aimY: 140, aimZ: 0, range: 600, firstPanel: 0, bodyCos: 1, bodySin: 0, viewX: 0, viewY: 0,
      px: 0, py: 0, k: 1, eyeX: 0, eyeY: 0, kick: 0, wobble: 0, dive: 0,
      join: 0, cheer: 0, sad: 0, hop: 0, walkX: 0, height: instance.height, offset: instance.offset, posed: false, pivot: 0, kickSin: 0, kickCos: 1, leanSin: 0, leanCos: 1, slide: 0 };
    // Fit the board/shadow in short portrait scenes before placing it below
    // the sky. Extra scaling is needed only when perspective exceeds the box.
    var top, bottom, halfWidth;
    for (var pass = 0; pass < 2 && t < fieldStart+1.15; pass++) {
      top = Infinity; bottom = -Infinity; halfWidth = 0;
      for (var i = 0; i < 4; i++) {
        project(camera,paths[0][i][0],paths[0][i][1],0);
        top = Math.min(top,camera.py); bottom = Math.max(bottom,camera.py);
        halfWidth = Math.max(halfWidth,Math.abs(camera.px-210)+4);
        project(camera,paths[0][i][0],paths[0][i][1],-9);
        top = Math.min(top,camera.py+3); bottom = Math.max(bottom,camera.py+3);
      }
      for (var j = 0; j < standBounds.length; j++) {
        var bound = standBounds[j];
        project(camera,bound[0],bound[1],bound[2]*turn);
        top = Math.min(top,camera.py); bottom = Math.max(bottom,camera.py);
        halfWidth = Math.max(halfWidth,Math.abs(camera.px-210));
      }
      if (!pass) camera.zoom *= Math.min(1,(instance.height-14)/(bottom-top),203/halfWidth);
    }
    if (bottom !== undefined) camera.lift = 140-(top+bottom)/2;
    if (t > fieldStart && play) {
      var enter = ease((t-fieldStart)/1.15);
      var closeScale = Math.min(100,instance.height*.36)/(30*playerScale);
      var lane = play.from, previous = play.previous;
      // Pan on the receiver's first touch, then hold a two-player composition through the pass.
      var reframe = ease(play.seconds/.85);
      var aimX = mix(previous.frameX,lane.frameX,reframe), aimY = mix(previous.frameY,lane.frameY,reframe);
      // Fixed high touchline position for live play; only pan, tilt and the lens change.
      var aimZ = 2.7, direction = striker.facing;
      var angle = Math.atan2(210-aimX,520-aimY), distance = Math.hypot(210-aimX,520-aimY);
      var pitchTilt = Math.atan2(distance,245-aimZ), range = Math.hypot(distance,245-aimZ);
      var scale = mix(laneScale(previous,instance.height),laneScale(lane,instance.height),reframe);
      if (play.shooting && play.seconds >= trapTime+.72) {
        // Cut on the shot to a camera on the same side, holding the keeper and both posts.
        aimX = (netTarget.x+opposingKeeper.x)/2; aimY = 140; scale = 6.3;
        angle = .48*direction; pitchTilt = 1.14; range = 450;
        camera.join = ease((t-goalTime)/1.1);
        if (t >= celebrationCut && t < keeperCut) {
          aimX = striker.x-2.75*direction; aimY = striker.y+1;
          aimZ = 3.4; scale = closeScale; camera.cheer = t-celebrationCut;
        } else if (t >= keeperCut) {
          aimX = opposingKeeper.x; aimY = opposingKeeper.y;
          scale = closeScale*1.15; angle = opposingKeeper.facing*.52; pitchTilt = 1.24;
          camera.sad = ease((t-keeperCut)/.45)*(1-ease((t-16.8)/.7));
        }
      }
      camera.approach = ease((t-16.8)/1.0);
      scale = mix(scale,Math.min(135,instance.height*.5)/(30*playerScale),camera.approach);
      if (!play.shooting && play.leg === lastPassLeg) {
        aimX = mix(aimX,lane.actor.x,camera.approach);
        aimY = mix(aimY,lane.actor.y,camera.approach);
        angle = mix(angle,direction*.52,camera.approach);
        pitchTilt = mix(pitchTilt,1.24,camera.approach);
        range = mix(range,450,camera.approach);
      }
      aimZ = mix(aimZ,15*playerScale,camera.approach);
      yaw = mix(yaw,angle,enter); tilt = mix(tilt,pitchTilt,enter);
      camera.cy = Math.cos(yaw); camera.sy = Math.sin(yaw);
      camera.ct = Math.cos(tilt); camera.st = Math.sin(tilt);
      camera.range = mix(600,range,enter);
      camera.aimX = mix(camera.aimX,aimX,enter); camera.aimY = mix(camera.aimY,aimY,enter);
      camera.aimZ = aimZ*enter; camera.zoom = mix(camera.zoom,scale*camera.range/600,enter);
      camera.lift *= 1-enter;
    }
    camera.eyeX = camera.aimX+camera.range*camera.sy*camera.st;
    camera.eyeY = camera.aimY+camera.range*camera.cy*camera.st;
    return camera;
  }
  // Perspective is a small projection of the same 2D pitch coordinates, not a
  // second render engine. Reuse the camera's output slots instead of point arrays.
  function project(camera, x, y, z) {
    x -= camera.aimX; y -= camera.aimY; z -= camera.aimZ;
    var rx = camera.cy*x-camera.sy*y;
    var ry = camera.sy*x+camera.cy*y;
    var depth = ry*camera.st+z*camera.ct;
    camera.k = camera.zoom*600/(camera.range-depth);
    var vertical = ry*camera.ct-z*camera.st;
    camera.px = 210+rx*camera.k;
    camera.py = 140+vertical*camera.k+camera.lift;
  }
  function readPalette() {
    var style = window.getComputedStyle(root);
    function token(name) { return style.getPropertyValue('--fm-' + name).trim(); }
    palette = { ink: token('text'), muted: token('muted'), accent: token('accent'), surface: token('surface') };
    palette.light = root.getAttribute('data-fm-theme') === 'light';
    var mode = palette.light ? 1 : 0;
    palette.teams = selectedClubs.map(function (club) { return club.base[mode]; });
    palette.fabric = palette.teams.map(paintTones);
    palette.stripes = selectedClubs.map(function (club) { return club.stripe ? club.stripe[mode] : null; });
    root.style.setProperty('--fm-away-seat',palette.teams[1]);
    root.style.setProperty('--fm-stand-base',palette.teams[0]);
    root.style.setProperty('--fm-stand-stripe',palette.stripes[0] || palette.teams[0]);
    palette.whiteEdge = palette.light ? '#657286' : '#a5afbf';
    palette.edges = selectedClubs.map(function (club) {
      return club.family === 'white' ? palette.whiteEdge : palette.light && club.edge || null;
    });
    palette.particleEdges = palette.stripes.map(function (color, team) {
      return color === '#111827' ? palette.teams[team] :
        color === '#f7f8fc' && palette.light ? palette.whiteEdge : null;
    });
  }
  function makeParticles(count) {
    var result = [];
    for (var i = 0; i < count; i++) {
      var angle = i * 2.399963229728653;
      // Keep longitudinal position independent of the golden-angle cross-section.
      // Correlating both sequences collapses the cloud into one thin curve.
      var u = (i + .5) / count * 2 - 1;
      var ring = i % 3;
      // Distribute material through the head, shirt, legs and shoe of one figure.
      var z = 30*(1-(i+.5)/count);
      var halfWidth = z > 24 ? Math.sqrt(Math.max(0,9-(z-27)*(z-27))) :
        z >= 16 ? mix(6,5.5,(z-16)/8) : z >= 14 ? mix(3.5,6,(z-14)/2) :
        z > 3 ? mix(2.5,3.5,(z-3)/11) : 3.2;
      var across = ((i*.618033989)%1)*2-1;
      var bodyY = across*halfWidth;
      if (z < 13.5) bodyY = (i%2 ? 1 : -1)*(2.5+across*(z < 8 ? 1.25 : 1.8));
      // Seed particles on the visible surface of the final close-up.
      var bodyX = z > 24 ? Math.sqrt(Math.max(0,halfWidth*halfWidth-bodyY*bodyY)) : z < 13.5 ? (i%2 ? .95 : -.95)+(z < 2 ? 2.7 : 1.3) : frontDepth(bodyY,z);
      result.push({ bodyX: bodyX, bodyY: bodyY, bodyZ: z, stripe: z >= 16 && z <= 23 && Math.abs(bodyY) < 1.6,
        release: takeoffStart + (1-z/30)*.85,
        angle: angle, u: u, radius: Math.sqrt(((i * .754877666) % 1)), ring: 32 + ring * 32,
        ringAngle: Math.floor(i / 3) / Math.ceil(count / 3) * tau, depth: (Math.sin(angle) + 1) * .5 });
    }
    return result;
  }
  function pitch(ctx, opacity, markScale, camera) {
    if (opacity <= .001) return;
    ctx.globalAlpha = opacity;
    ctx.lineWidth = 1.5 * markScale;
    ctx.beginPath();
    paths.forEach(function (path, index) {
      for (var i = 0; i < path.length; i++) {
        var x = path[i][0], y = path[i][1];
        if (camera) { project(camera,x,y,0); x = camera.px; y = camera.py; }
        if (i === 0) ctx.moveTo(x,y); else ctx.lineTo(x,y);
      }
      if (index === 0) {
        ctx.fillStyle = palette.light ? '#8dbb91' : '#286844';
        ctx.fill();
      }
    });
    ctx.globalAlpha = Math.min(1,opacity/.56);
    ctx.strokeStyle = ctx.fillStyle = '#ffffff';
    ctx.stroke();
    for (var spot of penaltySpots) {
      project(camera,spot,140,0);
      var radius = Math.max(penaltySpotRadius,markScale*Math.max(1.35,.85/camera.ct)/camera.k);
      ctx.beginPath();
      for (var j = 0; j < spotRing.length; j++) {
        project(camera,spot+radius*spotRing[j][0],140+radius*spotRing[j][1],0);
        if (j) ctx.lineTo(camera.px,camera.py); else ctx.moveTo(camera.px,camera.py);
      }
      ctx.fill();
    }
  }
  function drawPanels(ctx, camera, opacity, faces) {
    if (opacity <= .001) return;
    for (var face = 0; face < faces.length; face++) {
      var panel = faces[face];
      ctx.globalAlpha = opacity*panel.shade;
      ctx.beginPath();
      for (var i = 0; i < panel.points.length; i++) {
        var p = panel.points[i], x = p[0], y = p[1];
        if (camera) { project(camera,x,y,p[2]*camera.turn); x = camera.px; y = camera.py; }
        if (i % 4 === 0) ctx.moveTo(x,y); else ctx.lineTo(x,y);
      }
      ctx.fillStyle = panel.tone === 'homeBase' ? palette.teams[0] :
        panel.tone === 'homeStripe' ? palette.stripes[0] || palette.teams[0] :
        panel.tone === 'awayBase' ? palette.teams[1] : panel.tone;
      ctx.fill();
    }
  }
  function netThreads(ctx,xy,edges) {
    ctx.beginPath();
    for (var i = 0; i < edges.length; i += 2) {
      var a = 2*edges[i], b = 2*edges[i+1];
      ctx.moveTo(xy[a],xy[a+1]); ctx.lineTo(xy[b],xy[b+1]);
    }
    ctx.stroke();
  }
  function goals(ctx, camera, opacity, markScale, play) {
    if (opacity <= .001 || !camera) return;
    var elapsed = play.seconds-trapTime-shotTime;
    var billow = play.shooting && elapsed > 0 && elapsed < .8 ?
      1.7*Math.sin(elapsed*12)*Math.pow(1-elapsed/.8,2) : 0;
    ctx.save(); ctx.lineJoin = ctx.lineCap = 'round';
    for (var side of [-1,1]) {
      var gx = side < 0 ? leftGoal : rightGoal;
      project(camera,gx,140,0);
      var scale = camera.k, margin = 20*scale;
      if (camera.px < -margin || camera.px > 420+margin ||
          camera.py < -camera.offset-margin || camera.py > camera.height-camera.offset+margin) continue;
      var mesh = scale > 2 ? matchNet : distantNet;
      var movement = side === striker.facing ? billow : 0;
      for (var j = 0; j < mesh.knots.length; j++) {
        var p = mesh.knots[j];
        project(camera,gx+side*(p[0]+movement*mesh.pull[j]),p[1],p[2]*camera.turn);
        mesh.xy[2*j] = camera.px; mesh.xy[2*j+1] = camera.py;
      }
      ctx.globalAlpha = opacity*.22;
      ctx.fillStyle = '#3c5c50'; ctx.beginPath();
      for (var k = 0; k < 4; k++) {
        project(camera,gx+side*(k === 1 || k === 2 ? 7.4 : 0),k < 2 ? postA : postB,0);
        if (k) ctx.lineTo(camera.px,camera.py); else ctx.moveTo(camera.px,camera.py);
      }
      ctx.fill();
      ctx.strokeStyle = palette.light ? '#70867f' : '#c5d4cd';
      ctx.lineWidth = Math.max(.34*markScale,scale*.115);
      ctx.globalAlpha = opacity*(mesh === matchNet ? .60 : .31);
      netThreads(ctx,mesh.xy,mesh.edges);
      ctx.strokeStyle = palette.light ? '#eff6ef' : '#e3ece5';
      ctx.globalAlpha = opacity*.85;
      ctx.lineWidth = Math.max(.24*markScale,scale*.065);
      if (mesh === matchNet) ctx.stroke();
      ctx.lineWidth *= 1.55;
      netThreads(ctx,mesh.xy,mesh.rim);
      ctx.beginPath();
      for (var n = 0; n < 4; n++) {
        project(camera,gx,n < 2 ? postA : postB,(n === 1 || n === 2 ? crossbar : 0)*camera.turn);
        if (n) ctx.lineTo(camera.px,camera.py); else ctx.moveTo(camera.px,camera.py);
      }
      ctx.globalAlpha = opacity;
      ctx.strokeStyle = palette.light ? '#43566a' : '#e6eef4';
      ctx.lineWidth = Math.max(.95*markScale,scale*.43); ctx.stroke();
      ctx.strokeStyle = '#fffdf6'; ctx.lineWidth *= .72; ctx.stroke();
    }
    ctx.restore();
  }
  function travelProgress(play,seconds) {
    var elapsed = seconds-trapTime;
    if (play.shooting) return clamp(elapsed/shotTime);
    var fraction = elapsed/(possession-trapTime);
    return play.peak ? clamp(fraction) : ease(fraction);
  }
  function ballLift(peak,progress) {
    return 4*peak*progress*(1-progress);
  }
  // One sample drives the camera, ball and figures in both loading canvases.
  function samplePlay(play,t,finishing,variation) {
    var steps = (finishing ? scoringPlays : passingPlays)[variation];
    var time = Math.max(0,t-playStart);
    var leg = Math.min(Math.floor(time/possession),steps.length-1);
    var from = steps[leg], seconds = time-leg*possession;
    play.leg = leg; play.seconds = seconds; play.shooting = finishing && leg === shotLeg;
    play.from = from; play.to = from.end; play.next = steps[leg+1];
    play.previous = leg ? steps[leg-1] : from;
    play.peak = play.shooting ? 1.6*unitsPerMetre : leg%2 ? Math.min(2.6*unitsPerMetre,from.distance*.1) : 0;
    var progress = leg === lastPassLeg ? 0 : travelProgress(play,seconds);
    play.progress = progress; play.lift = ballLift(play.peak,progress);
    // Carry the ball around the planted foot while turning from reception to release.
    var heading = seconds < .62 ? from.receive+wrapAngle(from.send-from.receive)*ease(seconds/.62) : from.send;
    var reach = 6*playerScale*from.actor.facing;
    play.xField = mix(from.actor.x+reach*Math.cos(heading),from.end.x,progress);
    play.yField = mix(from.actor.y+reach*Math.sin(heading),from.end.y,progress);
    play.heading = wrapAngle(heading)*(1-ease((seconds-trapTime-.4)/.78));
    play.open = ease((seconds-trapTime)/1.1);
    play.checkRun = Math.sin(Math.PI*progress);
  }
  function kickAngle(seconds, release, shot) {
    if (seconds >= release+.38) return 0;
    var back = shot ? 1 : .72, swing = shot ? -1.22 : -.78;
    var peak = release*.5;
    if (seconds < peak) return back*ease(seconds/peak);
    // The toe meets the ball at the same instant its travel begins.
    if (seconds < release) return mix(back,-.09,ease((seconds-peak)/(release-peak)));
    if (seconds < release+.10) return mix(-.09,swing,ease((seconds-release)/.10));
    return swing*(1-ease((seconds-release-.10)/.28));
  }
  function drawBallPlay(ctx, ball, opacity, camera) {
    var seconds = ball.seconds, progress = ball.progress, shooting = ball.shooting;
    var from = ball.from, to = ball.to;
    var windTime = shooting ? .24 : .18+.03*from.style;
    if (ball.leg !== lastPassLeg && seconds >= trapTime-windTime)
      camera.kick = camera.turn*kickAngle(seconds-trapTime+windTime,windTime,shooting)*(shooting ? 1 : .75+.22*from.style);
    if (ball.leg > 0 && seconds < .56) {
      var wobble = seconds/.56;
      camera.wobble = camera.turn*(.22+.18*from.style)*Math.sin((from.style+1)*Math.PI*wobble)*(1-wobble);
    }
    var afterGoal = seconds-trapTime-shotTime;
    if (shooting && afterGoal > 0 && afterGoal < .77) {
      var direction = Math.sign(netTarget.y-opposingKeeper.y);
      camera.dive = direction*ease(afterGoal/.19)*(1-ease((afterGoal-.24)/.53));
    }
    var worldX = ball.xField, worldY = ball.yField;
    var worldRadius = ballRadius;
    project(camera,worldX,worldY,0);
    var footX = camera.px, footY = camera.py, footprint = worldRadius*camera.k;
    ball.depth = camera.sy*worldX+camera.cy*worldY;
    ball.rotation = (from.start+progress*from.distance)/worldRadius;
    // Ground passes leave a turf trail. Chips and shots trace the ball in flight.
    if (progress > 0 && (!shooting || seconds < trapTime+shotTime+.16)) {
      ctx.strokeStyle = shooting ? palette.ink : palette.light ? '#365b40' : '#9fc9a7';
      var previousX, previousY;
      for (var i = 0; i <= 4; i++) {
        var sample = seconds-.16*(1-i/4);
        var past = travelProgress(ball,sample);
        var trailZ = ball.peak ? worldRadius+ballLift(ball.peak,past) : 0;
        project(camera,mix(from.x,to.x,past),mix(from.y,to.y,past),trailZ);
        if (i) {
          ctx.globalAlpha = opacity*(shooting ? .8 : .32)*i/4;
          ctx.lineWidth = shooting ? .8 : footprint*(.18+.08*i);
          ctx.beginPath(); ctx.moveTo(previousX,previousY); ctx.lineTo(camera.px,camera.py); ctx.stroke();
        }
        previousX = camera.px; previousY = camera.py;
      }
    }
    ctx.fillStyle = '#122619';
    ctx.globalAlpha = opacity*.38;
    ctx.beginPath();
    ctx.ellipse(footX,footY,footprint*1.12,footprint*camera.ct*.85,
      0,0,tau);
    ctx.fill();
    project(camera,worldX,worldY,worldRadius+ball.lift);
    ball.x = camera.px; ball.y = camera.py; ball.radius = worldRadius*camera.k;
  }
  function soccerBall(ctx, ball, opacity) {
    var x = ball.x, y = ball.y, radius = ball.radius;
    ctx.globalAlpha = opacity;
    ctx.fillStyle = '#ffffff';
    ctx.strokeStyle = '#263345';
    ctx.lineWidth = radius*.16;
    ctx.beginPath(); ctx.arc(x,y,radius,0,tau); ctx.fill(); ctx.stroke();
    // A rotating pentagon and five rim panels remain readable at compact sizes.
    ctx.fillStyle = ctx.strokeStyle;
    ctx.beginPath();
    var rotation = ball.rotation;
    for (var j = 0; j < 5; j++) {
      var angle = rotation+j*tau/5;
      var px = x+.44*radius*Math.cos(angle), py = y+.44*radius*Math.sin(angle);
      if (!j) ctx.moveTo(px,py); else ctx.lineTo(px,py);
    }
    ctx.closePath();
    for (var k = 0; k < 5; k++) {
      var edge = rotation+(k+.5)*tau/5;
      ctx.moveTo(x+.7*radius*Math.cos(edge),y+.7*radius*Math.sin(edge));
      ctx.arc(x,y,radius,edge-.26,edge+.26);
      ctx.closePath();
    }
    ctx.fill();
  }
  function raisedBoard(ctx, opacity, markScale, camera) {
    if (opacity <= .001 || camera.turn <= .001) return;
    var corners = paths[0];
    // A thin lower edge and a restrained shadow make the turning plane readable.
    ctx.fillStyle = palette.ink;
    ctx.globalAlpha = opacity*camera.turn*.045;
    ctx.beginPath();
    for (var i = 0; i < corners.length; i++) {
      project(camera,corners[i][0],corners[i][1],-9);
      if (i === 0) ctx.moveTo(camera.px+3,camera.py+3); else ctx.lineTo(camera.px+3,camera.py+3);
    }
    ctx.fill();
    ctx.strokeStyle = palette.ink;
    ctx.lineWidth = .75*markScale;
    ctx.globalAlpha = opacity*camera.turn*.3;
    ctx.beginPath();
    for (var j = 0; j < corners.length; j++) {
      project(camera,corners[j][0],corners[j][1],-4);
      if (j === 0) ctx.moveTo(camera.px,camera.py); else ctx.lineTo(camera.px,camera.py);
    }
    for (var k = 0; k < corners.length-1; k++) {
      project(camera,corners[k][0],corners[k][1],0); ctx.moveTo(camera.px,camera.py);
      project(camera,corners[k][0],corners[k][1],-4); ctx.lineTo(camera.px,camera.py);
    }
    ctx.stroke();
  }
  function projectPlayer(camera, actor, x, y, z) {
    if (camera.posed) {
      var dx = x*camera.kickCos+(z-camera.pivot)*camera.kickSin;
      var up = camera.pivot-x*camera.kickSin+(z-camera.pivot)*camera.kickCos;
      z = up*camera.leanCos-y*camera.leanSin;
      y = y*camera.leanCos+up*camera.leanSin;
      x = dx;
      z += camera.hop/playerScale;
    }
    x *= actor.facing;
    project(camera,actor.x+camera.walkX+(camera.bodyCos*x-camera.bodySin*y)*playerScale,
      actor.y+camera.slide+(camera.bodySin*x+camera.bodyCos*y)*playerScale,z*playerScale);
  }
  // Clip cached volume faces in local height, so the dissolve follows Z even
  // when a shoulder spans Y. Intersections reuse camera slots, without arrays.
  function playerFace(ctx, camera, actor, vertices, rise, cut, outline) {
    var started = false;
    ctx.beginPath();
    for (var i = 0; i < vertices.length; i++) {
      var v = vertices[i], previous = vertices[(i+vertices.length-1)%vertices.length];
      var inside = v[2] <= cut, previousInside = previous[2] <= cut;
      if (inside !== previousInside) {
        var w = (cut-previous[2])/(v[2]-previous[2]);
        projectPlayer(camera,actor,mix(previous[0],v[0],w),mix(previous[1],v[1],w),cut*rise);
        if (started) ctx.lineTo(camera.px,camera.py); else { ctx.moveTo(camera.px,camera.py); started = true; }
      }
      if (inside) {
        projectPlayer(camera,actor,v[0],v[1],v[2]*rise);
        if (started) ctx.lineTo(camera.px,camera.py); else { ctx.moveTo(camera.px,camera.py); started = true; }
      }
    }
    if (started) { ctx.closePath(); ctx.fill(); if (outline) ctx.stroke(); }
  }
  function drawMold(ctx,camera,actor,part,tones,rise,cut) {
    if (part.panels[0][0][2] > cut) return;
    if (camera.flatKit) {
      ctx.fillStyle = tones[0];
      playerFace(ctx,camera,actor,part.profiles[camera.firstPanel],rise,cut);
      return;
    }
    // The camera sees a contiguous half of a convex section. Its first panel
    // is selected once per figure from the local viewing direction.
    for (var i = 0; i < 4; i++) {
      var side = (camera.firstPanel+i)%8;
      ctx.fillStyle = tones[i === 0 ? 2 : i === 1 ? 1 : i === 2 ? 0 : 1];
      playerFace(ctx,camera,actor,part.panels[side],rise,cut);
    }
    if (part.top[0][2] <= cut) {
      ctx.fillStyle = tones[3];
      playerFace(ctx,camera,actor,part.top,rise,cut);
    }
  }
  function dressedPlayer(ctx,camera,actor,rise,cut,front,near,skin) {
    var kit = palette.fabric[actor.team];
    var vx = camera.viewX, vy = camera.viewY;
    if (camera.posed) {
      var vz = camera.aimZ+camera.range*camera.ct;
      var up = vy*camera.leanSin+vz*camera.leanCos;
      vy = vy*camera.leanCos-vz*camera.leanSin;
      vx = vx*camera.kickCos-up*camera.kickSin;
    }
    camera.firstPanel = (Math.floor(Math.atan2(vy,vx)/(Math.PI/4))+7)%8;
    for (var i = 0; i < 2; i++) {
      var side = i ? near : 1-near, leg = limbs[side];
      drawMold(ctx,camera,actor,leg.boot,boots,rise,cut);
      drawMold(ctx,camera,actor,leg.sock,kit,rise,cut);
      drawMold(ctx,camera,actor,leg.thigh,skin,rise,cut);
      drawMold(ctx,camera,actor,leg.shorts,shorts,rise,cut);
    }
    for (var j = 0; j < 2; j++) {
      var hand = j ? near : 1-near, arm = limbs[hand];
      if (j) {
        drawMold(ctx,camera,actor,jersey,kit,rise,cut);
        if (palette.stripes[actor.team]) {
          ctx.fillStyle = palette.stripes[actor.team];
          playerFace(ctx,camera,actor,front ? chestStripe : backChestStripe,rise,cut);
        }
        drawMold(ctx,camera,actor,collar,skin,rise,cut);
      }
      drawMold(ctx,camera,actor,actor.keeper ? arm.keeperArm : arm.arm,skin,rise,cut);
      drawMold(ctx,camera,actor,arm.sleeve,kit,rise,cut);
      if (actor.keeper) keeperGlove(ctx,camera,actor,hand,rise,cut);
    }
  }
  function keeperGlove(ctx,camera,actor,side,rise,cut) {
    if (cut <= 16) return;
    var hand = side ? 1 : -1;
    projectPlayer(camera,actor,2.8,hand*7.3,17*rise);
    var x = camera.px, y = camera.py;
    projectPlayer(camera,actor,5.7,hand*12,(22.8-camera.sad)*rise);
    var dx = camera.px-x, dy = camera.py-y;
    // Give the palm visible thickness even when a foosball wrist turns edge-on.
    var palmWidth = 5*playerScale*camera.k*rise;
    var width = palmWidth/Math.max(.001,Math.hypot(dx,dy));
    var acrossX = -dy*width*hand*actor.facing, acrossY = dx*width*hand*actor.facing;
    if (cut < 25) {
      projectPlayer(camera,actor,4,hand*9,cut*rise);
      ctx.save(); ctx.beginPath(); ctx.rect(0,camera.py,420,420); ctx.clip();
    }
    ctx.strokeStyle = '#593922';
    for (var i = 0; i < 2; i++) {
      var outline = i ? gloveCuff : glovePalm;
      ctx.fillStyle = i ? '#fff2cf' : '#ffad42';
      ctx.beginPath();
      for (var j = 0; j < outline.length; j++) {
        var w = outline[j][0], h = outline[j][1];
        var px = x+w*acrossX+h*dx, py = y+w*acrossY+h*dy;
        if (j) ctx.lineTo(px,py); else ctx.moveTo(px,py);
      }
      ctx.closePath(); ctx.fill(); ctx.stroke();
    }
    if (palmWidth > 3) {
      ctx.fillStyle = '#ffd078';
      ctx.beginPath();
      ctx.moveTo(x-.38*acrossX+.4*dx,y-.38*acrossY+.4*dy);
      ctx.lineTo(x-.43*acrossX+.76*dx,y-.43*acrossY+.76*dy);
      ctx.lineTo(x-.25*acrossX+.93*dx,y-.25*acrossY+.93*dy);
      ctx.lineTo(x+.22*acrossX+.92*dx,y+.22*acrossY+.92*dy);
      ctx.lineTo(x+.17*acrossX+.72*dx,y+.17*acrossY+.72*dy);
      ctx.closePath(); ctx.fill();
      ctx.beginPath();
      for (var seam = -1; seam <= 0; seam++) {
        var seamX = x+seam*.24*acrossX, seamY = y+seam*.24*acrossY;
        ctx.moveTo(seamX+.99*dx,seamY+.99*dy);
        ctx.lineTo(seamX+.76*dx,seamY+.76*dy);
      }
      ctx.stroke();
    }
    if (cut < 25) ctx.restore();
  }
  function risingPlayers(ctx, opacity, markScale, camera, lifts, t, ballDepth, foreground, subject, play) {
    if (opacity <= .001) return;
    for (var i = 0; i < actors.length; i++) {
      var actor = actors[i], rise = lifts[i];
      var dive = actor === opposingKeeper ? camera.dive || 0 : 0;
      var arriving = actor === teammate ? camera.join : 0;
      var walkX = joinX*arriving;
      var slide = dive*5.5+joinY*arriving;
      var receiver = play.next && actor === play.next.actor;
      if (receiver) {
        var check = (play.next.style-1)*play.checkRun;
        walkX -= actor.facing*2.5*check;
        slide += 3.5*check;
      }
      if (actor === play.from.marker) {
        walkX += play.from.coverX*play.checkRun; slide += play.from.coverY*play.checkRun;
      }
      if (ballDepth !== undefined && (camera.sy*(actor.x+walkX)+camera.cy*(actor.y+slide) >= ballDepth) !== foreground) continue;
      var alpha = actor === subject ? opacity : opacity*(1-camera.approach);
      if (rise <= .001 || alpha <= .001) continue;
      var kick = actor === play.from.actor ? camera.kick : 0;
      var roll = dive || (actor === play.from.actor ? camera.wobble || 0 : 0);
      var sad = actor === opposingKeeper ? camera.sad : 0, hop = 0;
      if (camera.cheer && (actor === striker || actor === teammate)) {
        var beat = clamp((camera.cheer-(actor === teammate ? .20 : .05))/1.8);
        hop = (actor === teammate ? 1.3 : 1.8)*Math.pow(Math.sin((actor === teammate ? 1 : 2)*Math.PI*beat),2);
        roll += .45*Math.sin(4*Math.PI*beat);
      }
      kick += sad*.36;
      camera.posed = !!(kick || roll || arriving || hop);
      var heading = actor === play.from.actor ? play.heading : receiver ? play.next.receive*play.open : 0;
      camera.bodyCos = heading ? Math.cos(heading) : 1; camera.bodySin = heading ? Math.sin(heading) : 0;
      camera.walkX = walkX; camera.slide = slide;
      var shadowX = actor.x+walkX, shadowY = actor.y+slide;
      if (camera.posed) {
        camera.pivot = 13*rise;
        camera.kickSin = Math.sin(kick); camera.kickCos = Math.cos(kick);
        camera.leanSin = Math.sin(roll); camera.leanCos = Math.cos(roll);
        camera.hop = hop;
        var bootX = -actor.facing*camera.pivot*camera.kickSin*playerScale;
        var bootY = camera.pivot*(1-camera.kickCos)*camera.leanSin*playerScale;
        shadowX += camera.bodyCos*bootX-camera.bodySin*bootY;
        shadowY += camera.bodySin*bootX+camera.bodyCos*bootY;
      }
      var color = palette.teams[actor.team];
      project(camera,shadowX,shadowY,0);
      var footX = camera.px, footY = camera.py;
      var margin = camera.k*9;
      if (footX < -margin || footX > 420+margin || footY < -camera.offset-margin ||
          footY > camera.height-camera.offset+margin) continue;
      ctx.fillStyle = color;
      ctx.globalAlpha = alpha*rise*.14;
      ctx.beginPath(); ctx.ellipse(footX,footY,4*playerScale*camera.k,1.5*playerScale*camera.k,0,0,tau); ctx.fill();
      var cut = actor === subject ? 30*(1-clamp((t-takeoffStart)/.85)) : 30;
      if (cut <= 0) continue;
      // Select the camera-facing X surface, then shade the visible lateral side.
      // This gives opposing teams actual depth rather than rotated billboards.
      var vx = camera.eyeX-actor.x-walkX, vy = camera.eyeY-actor.y-slide;
      camera.viewX = actor.facing*(vx*camera.bodyCos+vy*camera.bodySin);
      camera.viewY = vy*camera.bodyCos-vx*camera.bodySin;
      var front = camera.viewX >= 0, positiveSide = camera.viewY >= 0;
      var outline = palette.edges[actor.team];
      ctx.lineWidth = Math.min(.55*markScale,1.4*playerScale*camera.k);
      ctx.globalAlpha = alpha*rise*.9;
      var figureHeight = 30*playerScale*camera.k*rise;
      var detailed = figureHeight > 12;
      camera.flatKit = figureHeight < 48 && cut === 30;
      var skin = complexions[actor.skin];
      if (detailed) {
        ctx.globalAlpha = alpha*rise;
        dressedPlayer(ctx,camera,actor,rise,cut,front,positiveSide ? 1 : 0,skin);
      } else {
        if (actor.keeper) keeperGlove(ctx,camera,actor,positiveSide ? 0 : 1,rise,cut);
        ctx.fillStyle = color;
        ctx.strokeStyle = outline || color;
        playerFace(ctx,camera,actor,front ? frontFace : backFace,rise,cut,outline);
        ctx.globalAlpha = alpha*rise*.58;
        playerFace(ctx,camera,actor,positiveSide ? sideFace : oppositeFace,rise,cut,outline);
        ctx.globalAlpha = alpha*rise*.75;
        playerFace(ctx,camera,actor,shirtTop,rise,cut,outline);
        ctx.globalAlpha = alpha*rise*.8;
        playerFace(ctx,camera,actor,footTop,rise,cut,outline);
        if (palette.stripes[actor.team]) {
          ctx.fillStyle = palette.stripes[actor.team];
          ctx.globalAlpha = alpha*rise*.95;
          playerFace(ctx,camera,actor,front ? frontStripe : backStripe,rise,cut);
          playerFace(ctx,camera,actor,positiveSide ? sideStripe : oppositeStripe,rise,cut);
          ctx.fillStyle = color;
        }
        if (actor.keeper) {
          ctx.globalAlpha = alpha*rise*.9;
          keeperGlove(ctx,camera,actor,positiveSide ? 1 : 0,rise,cut);
          ctx.fillStyle = color;
          ctx.strokeStyle = outline || color;
        }
      }
      if (cut > 24) {
        var clipped = cut < 30;
        if (clipped) {
          projectPlayer(camera,actor,0,0,cut*rise);
          ctx.save(); ctx.beginPath(); ctx.rect(0,camera.py,420,420); ctx.clip();
        }
        ctx.globalAlpha = detailed ? alpha*rise : alpha*rise*.9;
        ctx.fillStyle = detailed ? skin[0] : color;
        projectPlayer(camera,actor,2*sad,0,(27-3*sad)*rise);
        ctx.beginPath(); ctx.arc(camera.px,camera.py,2.9*playerScale*camera.k*rise,0,tau); ctx.fill();
        if (!detailed && outline) ctx.stroke();
        if (detailed) {
          var hx = camera.px, hy = camera.py, hr = 2.9*playerScale*camera.k*rise;
          var facing = (camera.cy*camera.bodyCos-camera.sy*camera.bodySin >= 0 ? 1 : -1)*actor.facing;
          ctx.fillStyle = '#46342e';
          ctx.beginPath(); ctx.arc(hx,hy,hr,Math.PI,2*Math.PI);
          ctx.lineTo(hx+facing*.65*hr,hy-.22*hr);
          ctx.lineTo(hx-facing*.45*hr,hy-.34*hr);
          ctx.lineTo(hx-facing*.75*hr,hy+.26*hr); ctx.closePath(); ctx.fill();
          if (front && sad <= .05) {
            ctx.fillRect(hx+facing*.43*hr-.09*hr,hy,.18*hr,.19*hr);
          }
        }
        if (sad > .05) {
          var r = 2.9*playerScale*camera.k, x = camera.px+actor.facing*.18*r, y = camera.py;
          ctx.globalAlpha *= sad;
          ctx.strokeStyle = '#322522';
          ctx.lineWidth = .11*r; ctx.beginPath();
          ctx.moveTo(x-.55*r,y+.03*r); ctx.lineTo(x-.2*r,y+.17*r);
          ctx.moveTo(x+.2*r,y+.17*r); ctx.lineTo(x+.55*r,y+.03*r);
          ctx.moveTo(x-.28*r,y+.62*r); ctx.quadraticCurveTo(x,y+.3*r,x+.28*r,y+.62*r); ctx.stroke();
        }
        if (clipped) ctx.restore();
      }
    }
    camera.posed = false; camera.bodyCos = 1; camera.bodySin = 0; camera.walkX = 0; camera.slide = 0;
  }
  function radar(ctx, opacity, t, markScale, fit) {
    if (opacity <= .001) return;
    ctx.strokeStyle = palette.ink;
    ctx.lineWidth = .6 * markScale;
    ctx.globalAlpha = opacity * .24;
    ctx.beginPath();
    [32,64,96].forEach(function (r) { r *= fit; ctx.moveTo(210+r,140); ctx.arc(210,140,r,0,tau); });
    ctx.moveTo(210-109*fit,140); ctx.lineTo(210+109*fit,140);
    ctx.moveTo(210,140-109*fit); ctx.lineTo(210,140+109*fit);
    ctx.stroke();
    ctx.globalAlpha = opacity * .45;
    ctx.beginPath();
    for (var i = 0; i < 48; i++) {
      var a = i * tau / 48, outer = (i % 4 ? 101 : 105)*fit;
      ctx.moveTo(210 + 98*fit*Math.cos(a), 140 + 98*fit*Math.sin(a));
      ctx.lineTo(210 + outer*Math.cos(a), 140 + outer*Math.sin(a));
    }
    ctx.stroke();
    var beam = t * tau / 4 - Math.PI / 2;
    var beamRadius = mix(96*fit,176,ease((t-detectionStart)/.8));
    ctx.save();
    ctx.beginPath(); ctx.rect(leftGoal,farTouchline,rightGoal-leftGoal,nearTouchline-farTouchline); ctx.clip();
    ctx.fillStyle = palette.accent;
    for (var j = 0; j < 14; j++) {
      ctx.globalAlpha = opacity * .095 * (1-j/14);
      ctx.beginPath(); ctx.moveTo(210,140);
      ctx.arc(210,140,beamRadius,beam-(j+1)*.045,beam-j*.045); ctx.closePath(); ctx.fill();
    }
    ctx.globalAlpha = opacity * .8;
    ctx.strokeStyle = palette.accent;
    ctx.lineWidth = markScale;
    ctx.beginPath(); ctx.moveTo(210,140); ctx.lineTo(210 + beamRadius*Math.cos(beam),140 + beamRadius*Math.sin(beam)); ctx.stroke();
    ctx.restore();
    ctx.globalAlpha = opacity * .65;
    ctx.fillStyle = palette.accent;
    ctx.beginPath(); ctx.arc(210,140,2,0,tau); ctx.fill();
  }
  function players(ctx, opacity, t, camera) {
    if (opacity <= .001) return;
    var beam = t * tau / 4 - Math.PI / 2;
    for (var team = 0; team < 2; team++) {
      for (var i = 0; i < formation.length; i++) {
        var phase = i * 1.7 + team * 2.1;
        var x = actors[team*formation.length+i].x + Math.sin(t*.9+phase) * (i ? 5 : 1.5);
        var y = actors[team*formation.length+i].y + Math.cos(t*.7+phase) * (i ? 6 : 2);
        var angle = Math.atan2(y-140,x-210);
        if (camera) { project(camera,x,y,0); x = camera.px; y = camera.py; }
        var elapsed = ((beam-angle) % tau + tau) % tau;
        var pulse = Math.exp(-elapsed*3.3);
        var color = palette.teams[team];
        ctx.strokeStyle = color;
        ctx.fillStyle = color;
        ctx.globalAlpha = opacity * pulse * .32;
        ctx.lineWidth = .7;
        ctx.beginPath(); ctx.arc(x,y,4+(1-pulse)*7,0,tau); ctx.stroke();
        ctx.globalAlpha = opacity * (.65+.35*pulse);
        ctx.beginPath(); ctx.arc(x,y,1.92+pulse*.52,0,tau);
        ctx.fill();
        ctx.strokeStyle = palette.stripes[team] || palette.edges[team] || color;
        ctx.lineWidth = palette.stripes[team] ? 1.2 : .8;
        ctx.stroke();
      }
    }
  }
  function draw(instance, t, finishing, variation) {
    var ctx = instance.ctx;
    ctx.setTransform(instance.scale,0,0,instance.scale,0,instance.offset*instance.scale);
    ctx.clearRect(0,-instance.offset,420,instance.height);
    var leave = ease((t-takeoffStart)/takeoffDuration);
    var gather = ease((t-radarStart)/radarDuration);
    var returnPitch = ease((t-returnStart)/returnDuration);
    var radarWeight = gather * (1-returnPitch);
    var flockWeight = leave * (1-gather);
    // The camera finishes rotating before takeoff so particles leave stable body points.
    var subject = finishing ? opposingKeeper : passRoute[lastPassLeg];
    var ball = instance.ball;
    samplePlay(ball,t < flockStart ? t : 0,finishing,variation);
    var camera = t < flockStart ? cameraAt(t,instance,ball) : null;
    var board = (1-leave)*.56 + ease((t-detectionStart)/1.2)*(.25+.31*returnPitch);
    if (camera) raisedBoard(ctx,1-leave,instance.markScale,camera);
    var fieldCamera = camera || (board > .001 ? cameraAt(0,instance) : null);
    if (!camera && fieldCamera) {
      // The detected formation starts on the centered radar, then returns
      // smoothly to the opening stadium frame as the rings fade.
      var widen = ease((t-returnStart)/(returnDuration/2));
      fieldCamera.zoom = mix(Math.min(1,(instance.height-14)/214),fieldCamera.zoom,widen);
      fieldCamera.lift *= widen;
      fieldCamera.aimX = mix(210,fieldCamera.aimX,widen);
    }
    var standOpacity = camera ? 1-ease((t-fieldStart)/1.15) : ease((t-returnStart-returnDuration/2)/(returnDuration/2));
    drawPanels(ctx,fieldCamera,standOpacity,terraceFaces);
    pitch(ctx,board,instance.markScale,fieldCamera);
    for (var actorIndex = 0; actorIndex < actors.length; actorIndex++)
      instance.lifts[actorIndex] = ease((t-riseStart-actors[actorIndex].delay)/riseDuration);
    var ballOpacity = camera ? 1-camera.approach : returnPitch;
    goals(ctx,fieldCamera,ballOpacity,instance.markScale,ball);
    var ballDepth;
    if (ballOpacity > .001) {
      drawBallPlay(ctx,ball,ballOpacity,fieldCamera);
      ballDepth = ball.depth;
      if (camera) risingPlayers(ctx,1-leave,instance.markScale,camera,instance.lifts,t,ballDepth,false,subject,ball);
      soccerBall(ctx,ball,ballOpacity);
    }
    if (camera) risingPlayers(ctx,1-leave,instance.markScale,camera,instance.lifts,t,ballDepth,true,subject,ball);
    drawPanels(ctx,fieldCamera,standOpacity,dugoutFaces);
    var radarFit = Math.min(1,(instance.height-8)/218);
    radar(ctx,radarWeight,t,instance.markScale,radarFit);
    // Start the same flock motion relative to the figures' takeoff.
    var flockTime = t-takeoffStart+4.5;
    var yaw = .18*Math.sin(flockTime*.65), cos = Math.cos(yaw), sin = Math.sin(yaw);
    // Material appears on the featured player and fades out with the radar rings.
    var material = ease((t-takeoffStart+.3)/.25)*(1-returnPitch);
    var particles = instance.particles;
    for (var i = 0; material > .001 && i < particles.length; i++) {
      var p = particles[i];
      var phi = p.angle+flockTime*.48;
      var width = (8+34*Math.sqrt(1-p.u*p.u))*p.radius;
      var fx = p.u*(instance.mobile ? 182 : 133) + Math.cos(phi)*width*.65;
      var fy = Math.sin(p.u*3.2+flockTime*.92)*22 + Math.sin(p.u*5.2-flockTime*.4)*10 + Math.sin(phi)*width;
      var depth = Math.cos(phi)*width;
      var flockX = 210 + fx*cos-fy*sin + depth*.24;
      var sky = instance.mobile ? instance.height*.38-instance.offset : 82;
      var spread = instance.mobile ? instance.height/170 : .72;
      var flockY = sky + (fx*sin+fy*cos)*spread + Math.sin(flockTime*.7)*5;
      var ringAngle = p.ringAngle + .08*Math.sin(t*.8);
      var flight = ease((t-p.release)/(flockStart-p.release));
      var x, y;
      if (camera) {
        projectPlayer(camera,subject,p.bodyX,p.bodyY,p.bodyZ);
        var originX = camera.px, originY = camera.py;
        // A cubic path starts upward, then opens into the moving sky cloud.
        // Ease at both ends keeps detachment and arrival continuous.
        var remaining = 1-flight;
        var a = remaining*remaining*remaining, b = 3*remaining*remaining*flight;
        var c = 3*remaining*flight*flight, d = flight*flight*flight;
        var curl = Math.sin(p.angle)*6;
        x = a*originX + b*(originX+curl) + c*(flockX-curl) + d*flockX;
        var up = Math.max(8-instance.offset,originY-48);
        y = a*originY + b*up + c*(flockY+28) + d*flockY;
      } else {
        x = mix(flockX,210+p.ring*radarFit*Math.cos(ringAngle),gather);
        y = mix(flockY,140+p.ring*radarFit*Math.sin(ringAngle),gather);
      }
      // Keep each particle's color identity through the silhouette/flock morph.
      var team = subject.team;
      var stripe = p.stripe && palette.stripes[team];
      ctx.fillStyle = stripe || palette.teams[team];
      ctx.globalAlpha = material*(mix(.7,.9,p.depth)*flockWeight + .8*(1-leave) + .22*gather);
      var size = (.75 + flockWeight*(.3+p.depth*.35)) * instance.markScale;
      ctx.beginPath(); ctx.ellipse(x,y,size*(1+flockWeight*.35),size*.6,-.25+flockWeight*Math.sin(phi)*.3,0,tau); ctx.fill();
      var edge = stripe ? palette.particleEdges[team] : palette.light ? palette.edges[team] : null;
      if (edge) {
        ctx.strokeStyle = edge;
        ctx.lineWidth = .65*instance.markScale;
        ctx.stroke();
      }
    }
    players(ctx,ease((t-detectionStart)/.9)*(1-returnPitch),t,fieldCamera);
    ctx.globalAlpha = 1;
  }
  function visible(instance) {
    if (!instance.node.isConnected || document.hidden || reduced.matches || !instance.inView || instance.lost) return false;
    if (instance.node.hasAttribute('data-fm-loading-paused')) return false;
    if (instance.node.closest('.fm-welcome-art')) {
      var launch = document.querySelector('.waiter-overlay');
      if (launch && launch.getClientRects().length) return false;
    }
    var rect = instance.node.getBoundingClientRect();
    if (rect.width <= 0 || rect.height <= 0) return false;
    var style = window.getComputedStyle(instance.node);
    return style.visibility !== 'hidden' && style.visibility !== 'collapse';
  }
  function size(instance) {
    var rect = instance.node.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    instance.mobile = window.getComputedStyle(instance.node).getPropertyValue('--fm-loading-mobile').trim() === '1';
    // A tall mobile scene has extra sky, not vertically stretched figures.
    instance.markScale = Math.max(1,Math.min(2,420/rect.width));
    var dpr = Math.min(window.devicePixelRatio || 1,1.5);
    var pixels = Math.max(1,Math.round(rect.width*dpr));
    var height = Math.max(1,Math.round(rect.height*dpr));
    instance.scale = pixels/420;
    instance.height = height/instance.scale;
    instance.offset = (instance.height-280)/2;
    if (instance.canvas.width !== pixels || instance.canvas.height !== height) {
      instance.canvas.width = pixels;
      instance.canvas.height = height;
    }
    var count = instance.mobile || window.innerWidth < 480 || instance.node.classList.contains('fm-loading-visual--compact') ? 180 : 320;
    // Resizing a toolbar/viewport does not recreate the bounded particle pool.
    if (instance.count !== count) {
      instance.count = count;
      instance.particles = makeParticles(count);
      instance.lifts = new Float32Array(actors.length);
    }
  }
  function tick(now) {
    frame = 0;
    if (document.hidden || reduced.matches) return;
    if (epoch === null) epoch = now;
    if (now-lastFrame >= 1000/30-.25) {
      lastFrame = now;
      var elapsed = (now-epoch)/1000;
      var loop = Math.floor(elapsed/loopDuration), finishing = loop%2 === firstShotLoop;
      instances.forEach(function (instance) {
        if (!instance.active) return;
        try {
          draw(instance,elapsed%loopDuration,finishing,Math.floor(loop/2)%2);
          if (!instance.ready) {
            instance.ready = true;
            instance.node.setAttribute('data-fm-drawing','true');
          }
        } catch (error) {
          // A lost/unavailable graphics context must leave a useful static mark.
          instance.onLost();
        }
      });
    }
    if (Array.from(instances.values()).some(function (instance) { return instance.active; })) frame = window.requestAnimationFrame(tick);
  }
  function sync() {
    pendingSync = false;
    instances.forEach(function (instance,node) {
      if (!node.isConnected) {
        if (intersection) intersection.unobserve(node);
        if (resize) resize.unobserve(node);
        instance.canvas.removeEventListener('contextlost',instance.onLost);
        instance.canvas.removeEventListener('contextrestored',instance.onRestored);
        instances.delete(node);
        return;
      }
      instance.active = visible(instance);
      if (instance.active) {
        size(instance);
      } else if (reduced.matches) {
        instance.ready = false;
        node.removeAttribute('data-fm-drawing');
      }
    });
    var active = Array.from(instances.values()).some(function (instance) { return instance.active; });
    if (active && !frame) frame = window.requestAnimationFrame(tick);
    if (!active && frame) { window.cancelAnimationFrame(frame); frame = 0; }
  }
  function scheduleSync() {
    if (pendingSync) return;
    pendingSync = true;
    // Microtasks coalesce DOM changes without leaving an idle polling timer.
    Promise.resolve().then(sync);
  }
  var intersection = typeof IntersectionObserver === 'function' ? new IntersectionObserver(function (entries) {
    entries.forEach(function (entry) { var instance = instances.get(entry.target); if (instance) instance.inView = entry.isIntersecting; });
    scheduleSync();
  }) : null;
  var resize = typeof ResizeObserver === 'function' ? new ResizeObserver(function (entries) {
    entries.forEach(function (entry) { var instance = instances.get(entry.target); if (instance) size(instance); });
    scheduleSync();
  }) : null;
  function mount(node) {
    if (instances.has(node)) return;
    node.setAttribute('data-fm-teams',teamIds);
    // DOM clones copy readiness attributes, but never the canvas bitmap.
    node.removeAttribute('data-fm-drawing');
    var canvas = node.querySelector('.fm-loading-canvas');
    var ctx;
    try { ctx = canvas && canvas.getContext('2d'); } catch (error) { return; }
    if (!ctx) return;
    var instance = { node: node, canvas: canvas, ctx: ctx, ball: {}, inView: !intersection, active: false, count: 0, ready: false, lost: false };
    instance.onLost = function () {
      instance.lost = true;
      instance.active = false;
      instance.ready = false;
      node.removeAttribute('data-fm-drawing');
      scheduleSync();
    };
    instance.onRestored = function () { instance.lost = false; scheduleSync(); };
    canvas.addEventListener('contextlost',instance.onLost);
    canvas.addEventListener('contextrestored',instance.onRestored);
    instances.set(node,instance);
    if (intersection) intersection.observe(node);
    if (resize) resize.observe(node);
    size(instance);
  }
  function discover(node, deep) {
    if (node.nodeType !== 1) return false;
    var count = instances.size;
    if (node.matches(selector)) mount(node);
    if (deep && node.childElementCount) node.querySelectorAll(selector).forEach(mount);
    return instances.size !== count;
  }
  function start() {
    readPalette();
    discover(document.body,true);
    var observer = new MutationObserver(function (records) {
      var changed = false;
      records.forEach(function (record) {
        if (record.type === 'childList') {
          // Nested app tables are not loader hosts. Only known mount locations
          // need subtree discovery; a directly inserted loader works anywhere.
          var deep = record.target === document.body || (record.target.nodeType === 1 &&
            record.target.closest('#startup_status, [data-fm-loading-host]'));
          record.addedNodes.forEach(function (node) { if (discover(node,deep)) changed = true; });
          record.removedNodes.forEach(function (node) {
            if (node.nodeType !== 1) return;
            instances.forEach(function (instance) {
              if (node === instance.node || node.contains(instance.node)) changed = true;
            });
          });
        } else if (record.target === root && record.attributeName === 'data-fm-theme') {
          readPalette(); changed = true;
        } else if (record.type === 'attributes') {
          instances.forEach(function (instance) {
            if (record.target === instance.node || record.target.contains(instance.node)) changed = true;
          });
        }
      });
      if (changed) scheduleSync();
    });
    observer.observe(document.body,{childList:true,subtree:true,attributes:true,attributeFilter:['style','class','hidden','data-fm-loading-paused']});
    observer.observe(root,{attributes:true,attributeFilter:['data-fm-theme','style','class','hidden']});
    document.addEventListener('visibilitychange',scheduleSync);
    window.addEventListener('resize',scheduleSync);
    if (reduced.addEventListener) reduced.addEventListener('change',scheduleSync);
    else reduced.addListener(scheduleSync);
    window.addEventListener('pagehide',function () {
      if (frame) window.cancelAnimationFrame(frame);
      frame = 0;
    });
    window.addEventListener('pageshow',scheduleSync);
    scheduleSync();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded',start,{once:true});
  else start();
})();
