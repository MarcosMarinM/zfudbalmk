/* Lazy-loaded Canvas PNG snapshot generator for @zfudbalmk.
 * Loaded on demand when the user clicks any 'Share PNG' button.
 */
function _snapLang() {
  return (typeof currentLang !== 'undefined' && currentLang) || document.documentElement.lang || 'mk';
}

// ========================================================================
// GLOBAL SNAPSHOT HELPERS (used by both hub and match profiles)
// ========================================================================


// ========================================================================
// SOCIAL MEDIA SNAPSHOT (9:16 canvas render)
// ========================================================================
// --- Helpers for snapshot ---
function extractCurrentLangText(htmlString, lang) {
    if (!htmlString) return '';
    const div = document.createElement('div');
    div.innerHTML = htmlString;
    const span = div.querySelector(`.lang-${lang}`) || (lang !== 'mk' ? div.querySelector('.lang-lat') : null);
    return span ? span.textContent : (div.textContent || div.innerText || '').trim();
}

function formatMatchDate(fechaStr) {
    if (!fechaStr) return '';
    const parts = fechaStr.split('.');
    if (parts.length !== 3) return fechaStr;
    const d = new Date(parseInt(parts[2]), parseInt(parts[1]) - 1, parseInt(parts[0]));
    const dayNames = {
      mk: ['\u041d\u0435\u0434', '\u041f\u043e\u043d', '\u0412\u0442\u043e', '\u0421\u0440\u0435', '\u0427\u0435\u0442', '\u041f\u0435\u0442', '\u0421\u0430\u0431'],
      sq: ['Die', 'H\u00ebn', 'Mar', 'M\u00ebr', 'Enj', 'Pre', 'Sht'],
      es: ['Dom', 'Lun', 'Mar', 'Mi\u00e9', 'Jue', 'Vie', 'S\u00e1b'],
      en: ['Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat']
    };
    const names = dayNames[currentLang] || dayNames.en;
    return `${names[d.getDay()]}, ${fechaStr}`;
}

// ========================================================================
// MATCH PROFILE SNAPSHOT (9:16 canvas render)
// ========================================================================

function wrapText(ctx, text, x, y, maxWidth, lineHeight) {
    const words = text.split(' ');
    let line = '';
    let currentY = y;
    for (let i = 0; i < words.length; i++) {
      const testLine = line + words[i] + ' ';
      const metrics = ctx.measureText(testLine);
      if (metrics.width > maxWidth && i > 0) {
        ctx.fillText(line.trim(), x, currentY);
        line = words[i] + ' ';
        currentY += lineHeight;
      } else {
        line = testLine;
      }
    }
    ctx.fillText(line.trim(), x, currentY);
}

function roundRect(ctx, x, y, w, h, r) {
    ctx.beginPath();
    ctx.moveTo(x + r, y);
    ctx.lineTo(x + w - r, y);
    ctx.quadraticCurveTo(x + w, y, x + w, y + r);
    ctx.lineTo(x + w, y + h - r);
    ctx.quadraticCurveTo(x + w, y + h, x + w - r, y + h);
    ctx.lineTo(x + r, y + h);
    ctx.quadraticCurveTo(x, y + h, x, y + h - r);
    ctx.lineTo(x, y + r);
    ctx.quadraticCurveTo(x, y, x + r, y);
    ctx.closePath();
}

// >>> MATCH_SNAPSHOT_RENDER_START
var MATCH_SNAPSHOT_FALLBACK_FONT = '-apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
var MATCH_SNAPSHOT_FONT = 'Rubik, ' + MATCH_SNAPSHOT_FALLBACK_FONT;

function ensureRubikFont() {
    if (window.__rubikReady && window.__rubikCyrillicLoaded) return window.__rubikReady;
    window.__rubikReady = new Promise(function (resolve) {
      var settled = false;
      var noop = function () {};
      var checkLoaded = function () {
        var cyr600 = false;
        var cyr400 = false;
        if (document.fonts && typeof document.fonts.forEach === 'function') {
          document.fonts.forEach(function (face) {
            var fam = String(face.family || '').replace(/["']/g, '').trim();
            var ur = String(face.unicodeRange || 'U+0-10FFFF');
            var hasCyr = /U\+0*400|U\+0-10FFFF/i.test(ur);
            if (fam === 'Rubik' && hasCyr && face.status === 'loaded') {
              var w = String(face.weight || '').trim();
              if (w === '600') cyr600 = true;
              if (w === '400' || w === 'normal') cyr400 = true;
            }
          });
        }
        window.__rubikCyrillicLoaded = cyr600 && cyr400;
        if (!window.__rubikCyrillicLoaded) {
          window.__rubikReady = null;
        }
      };
      var done = function () {
        if (!settled) {
          settled = true;
          checkLoaded();
          resolve();
        }
      };
      var loadFaces = function () {
        if (!document.fonts) { done(); return; }
        var promises = [];
        if (typeof document.fonts.forEach === 'function') {
          document.fonts.forEach(function (face) {
            var fam = String(face.family || '').replace(/["']/g, '').trim();
            var ur = String(face.unicodeRange || 'U+0-10FFFF');
            var needed = /U\+0*(?:0000|0-10FFFF|100|301|400|460)\b|U\+0-/i.test(ur);
            if (fam === 'Rubik' && needed && typeof face.load === 'function') {
              promises.push(face.load().then(noop, noop));
            }
          });
        }
        if (document.fonts.load) {
          var samples = ['R', '\u010c\u0161\u017e', '\u0420\u0403\u0409\u045c', '\u0462'];
          var specs = ['400 40px Rubik', '600 99px Rubik'];
          specs.forEach(function (spec) {
            samples.forEach(function (s) {
              promises.push(document.fonts.load(spec, s).then(noop, noop));
            });
          });
        }
        Promise.all(promises).then(function () {
          if (document.fonts && document.fonts.ready) {
            document.fonts.ready.then(done, done);
          } else {
            done();
          }
        }, done);
      };
      var scheduleLoadFaces = function () {
        setTimeout(loadFaces, 0);
      };
      try {
        var existing = document.getElementById('rubik-font-link');
        if (existing) {
          if (existing.sheet) {
            scheduleLoadFaces();
          } else {
            existing.addEventListener('load', scheduleLoadFaces, { once: true });
            existing.addEventListener('error', done, { once: true });
          }
        } else {
          var link = document.createElement('link');
          link.id = 'rubik-font-link';
          link.rel = 'stylesheet';
          link.href = 'https://fonts.googleapis.com/css2?family=Rubik:wght@400;600&display=swap';
          link.onload = scheduleLoadFaces;
          link.onerror = done;
          document.head.appendChild(link);
        }
        setTimeout(done, 5000);
      } catch (e) {
        done();
      }
    });
    return window.__rubikReady;
}

function buildScorerGroups(goals, extractName, ogLabel) {
    var order = [];
    var byKey = {};
    (goals || []).forEach(function (g) {
      var rawName = extractName(g.player || '') || '';
      var ownGoalText = String(ogLabel || '(OG)').replace(/[()]/g, '').trim();
      var isOg = !!g.is_autogol;
      var name = isOg ? ownGoalText : rawName;
      var key = (isOg ? 'og:' : 'p:') + name;
      var minute = String(g.minute || '').replace(/'/g, '').trim();
      if (!byKey[key]) { byKey[key] = { name: name, minutes: [], isOwnGoal: isOg }; order.push(key); }
      if (minute) byKey[key].minutes.push(minute);
    });
    return order.map(function (k) { return byKey[k]; });
}

function snapshotFont(ctx, weight, size) {
    var useRubik = (typeof document === 'undefined') || (typeof window !== 'undefined' && !!window.__rubikCyrillicLoaded);
    var family = useRubik ? MATCH_SNAPSHOT_FONT : MATCH_SNAPSHOT_FALLBACK_FONT;
    var effWeight = (!useRubik && String(weight) === '600') ? '700' : weight;
    ctx.font = effWeight + ' ' + size + 'px ' + family;
}

function snapshotText(ctx, text, x, y, maxWidth, size, weight, color, align, baseline, trackingEm) {
    var supportsTracking = typeof ctx.letterSpacing === 'string';
    var fontSize = size;
    var applyFont = function (fs) {
      snapshotFont(ctx, weight, fs);
      if (supportsTracking) ctx.letterSpacing = ((trackingEm || 0) * fs).toFixed(2) + 'px';
    };
    ctx.fillStyle = color;
    ctx.textAlign = align;
    ctx.textBaseline = baseline;
    applyFont(fontSize);
    while (fontSize > 12 && ctx.measureText(text).width > maxWidth) {
      fontSize -= 2;
      applyFont(fontSize);
    }
    ctx.fillText(text, x, y);
    if (supportsTracking) ctx.letterSpacing = '0px';
}

function snapshotTextTight(ctx, text, x, y, maxWidth, size, weight, color, align, baseline, trackingEm, minTrackingEm) {
    var supportsTracking = typeof ctx.letterSpacing === 'string';
    var fontSize = size;
    var tr = trackingEm || 0;
    var minTr = typeof minTrackingEm === 'number' ? minTrackingEm : -0.095;
    var applyFont = function (fs, tEm) {
      snapshotFont(ctx, weight, fs);
      if (supportsTracking) ctx.letterSpacing = (tEm * fs).toFixed(2) + 'px';
    };
    ctx.fillStyle = color;
    ctx.textAlign = align;
    ctx.textBaseline = baseline;
    applyFont(fontSize, tr);
    if (supportsTracking) {
      while (ctx.measureText(text).width > maxWidth && tr > minTr) {
        tr = Math.max(minTr, +(tr - 0.005).toFixed(4));
        applyFont(fontSize, tr);
      }
    }
    while (fontSize > 14 && ctx.measureText(text).width > maxWidth) {
      fontSize -= 1;
      applyFont(fontSize, tr);
    }
    ctx.fillText(text, x, y);
    if (supportsTracking) ctx.letterSpacing = '0px';
}

function snapshotFits(ctx, text, maxWidth, size, weight, trackingEm) {
    var supportsTracking = typeof ctx.letterSpacing === 'string';
    snapshotFont(ctx, weight, size);
    if (supportsTracking) ctx.letterSpacing = ((trackingEm || 0) * size).toFixed(2) + 'px';
    var fits = ctx.measureText(text).width <= maxWidth;
    if (supportsTracking) ctx.letterSpacing = '0px';
    return fits;
}

function withAlpha(hex, alpha) {
    var h = String(hex || '#ffffff').replace('#', '');
    if (h.length === 3) h = h.charAt(0) + h.charAt(0) + h.charAt(1) + h.charAt(1) + h.charAt(2) + h.charAt(2);
    var n = parseInt(h, 16);
    if (isNaN(n)) return hex;
    return 'rgba(' + ((n >> 16) & 255) + ', ' + ((n >> 8) & 255) + ', ' + (n & 255) + ', ' + alpha + ')';
}

function cleanSnapshotStadium(text) {
    var s = String(text || '').replace(/\s+/g, ' ').trim();
    if (!s || s.toUpperCase() === 'NA') return '';
    return s;
}

function wrapSnapshotLines(ctx, text, maxWidth, size, weight) {
    var clean = String(text || '').replace(/\s+/g, ' ').trim();
    if (!clean) return [];
    var supportsTracking = typeof ctx.letterSpacing === 'string';
    snapshotFont(ctx, weight, size);
    if (supportsTracking) ctx.letterSpacing = '0px';
    var words = clean.split(' ');
    var lines = [];
    var current = '';
    var pushBrokenWord = function (word) {
      var chars = Array.from(word);
      var piece = '';
      for (var ci = 0; ci < chars.length; ci++) {
        var next = piece + chars[ci];
        if (piece && ctx.measureText(next).width > maxWidth) {
          lines.push(piece);
          piece = chars[ci];
        } else {
          piece = next;
        }
      }
      return piece;
    };
    for (var i = 0; i < words.length; i++) {
      var w = words[i];
      var candidate = current ? current + ' ' + w : w;
      if (ctx.measureText(candidate).width <= maxWidth) {
        current = candidate;
      } else {
        if (current) lines.push(current);
        if (ctx.measureText(w).width <= maxWidth) {
          current = w;
        } else {
          current = pushBrokenWord(w);
        }
      }
    }
    if (current) lines.push(current);
    return lines;
}

function drawMatchSnapshot(ctx, W, H, data, logos) {
    var theme = data.theme || {};
    var OUTER = theme.outer || '#c2281b';
    var INNER = theme.inner || '#be372c';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    var card = { x: 42, y: 129, w: 996, h: 1663, r: 42 };
    ctx.fillStyle = INNER;
    roundRect(ctx, card.x, card.y, card.w, card.h, card.r);
    ctx.fill();

    snapshotText(ctx, data.title || '', W / 2, 212, card.w - 120, 102, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, W / 2, 295, card.w - 140, 38, '600', ACCENT, 'center', 'middle', -0.02);

    var scoreY = 916;
    var tileCy = 916;
    var tile = 198;
    var tileR = 34;
    var pad = 2;
    var homeCx = 286;
    var awayCx = 798;

    var drawTile = function (img, cx) {
      ctx.fillStyle = '#ffffff';
      roundRect(ctx, cx - tile / 2, tileCy - tile / 2, tile, tile, tileR);
      ctx.fill();
      if (img) {
        var box = tile - pad * 2;
        var ratio = Math.min(box / img.width, box / img.height);
        var dw = img.width * ratio;
        var dh = img.height * ratio;
        ctx.drawImage(img, cx - dw / 2, tileCy - dh / 2, dw, dh);
      }
    };
    drawTile(logos && logos.home, homeCx);
    drawTile(logos && logos.away, awayCx);

    var scoreText = (data.homeScore || '0') + ':' + (data.awayScore || '0');
    snapshotText(ctx, scoreText, W / 2, scoreY, 520, 81, '600', TEXT, 'center', 'middle', -0.02);
    if (data.penScoreText) {
      snapshotText(ctx, data.penScoreText, W / 2, scoreY + 62, 340, 28, '600', ACCENT, 'center', 'middle', -0.01);
    }

    var drawCenteredTight = function (text, cx, y, maxW, baseSize, minTrack) {
      var str = String(text || '');
      var supportsTrack = typeof ctx.letterSpacing === 'string';
      var fs = baseSize;
      var tr = -0.02;
      var measure = function (sPx, tEm) {
        snapshotFont(ctx, '600', sPx);
        if (supportsTrack) ctx.letterSpacing = (tEm * sPx).toFixed(2) + 'px';
        return ctx.measureText(str).width;
      };
      if (measure(fs, tr) > maxW && supportsTrack) {
        while (tr > minTrack && measure(fs, tr) > maxW) {
          tr = Math.max(minTrack, +(tr - 0.005).toFixed(4));
        }
      }
      if (measure(fs, tr) > maxW) {
        tr = Math.max(minTrack, -0.055);
        while (fs > 14 && measure(fs, tr) > maxW) {
          fs -= 1;
        }
      }
      ctx.fillStyle = TEXT;
      ctx.textAlign = 'center';
      ctx.textBaseline = 'middle';
      snapshotFont(ctx, '600', fs);
      if (supportsTrack) ctx.letterSpacing = (tr * fs).toFixed(2) + 'px';
      ctx.fillText(str, cx, y);
      if (supportsTrack) ctx.letterSpacing = '0px';
    };
    drawCenteredTight(data.homeName, homeCx, 1040, 420, 44, -0.065);
    drawCenteredTight(data.awayName, awayCx, 1040, 420, 44, -0.065);

    var scorersTop = 1098;
    var scorerLead = 41;
    var scorerBarrier = W / 2;
    var scorerGap = 24;
    var homeColW = 2 * Math.max(140, scorerBarrier - scorerGap - homeCx);
    var awayColW = 2 * Math.max(140, awayCx - scorerBarrier - scorerGap);
    var drawScorers = function (groups, x, colW) {
      var y = scorersTop;
      (groups || []).forEach(function (g) {
        var minutes = g.minutes && g.minutes.length ? '(' + g.minutes.join(', ') + ')' : '';
        var oneLine = minutes ? g.name + ' ' + minutes : g.name;
        if (!minutes || snapshotFits(ctx, oneLine, colW, 36, '400', -0.04)) {
          snapshotText(ctx, oneLine, x, y, colW, 36, '400', TEXT, 'center', 'middle', -0.04);
          y += scorerLead;
        } else {
          snapshotText(ctx, g.name, x, y, colW, 36, '400', TEXT, 'center', 'middle', -0.04);
          y += scorerLead;
          snapshotText(ctx, minutes, x, y, colW, 36, '400', TEXT, 'center', 'middle', -0.04);
          y += scorerLead;
        }
      });
      return y;
    };
    var homeEndY = drawScorers(data.homeScorers, homeCx, homeColW);
    var awayEndY = drawScorers(data.awayScorers, awayCx, awayColW);
    var hasScorers = (data.homeScorers && data.homeScorers.length > 0) || (data.awayScorers && data.awayScorers.length > 0);
    var scorersBottom = hasScorers ? Math.max(homeEndY, awayEndY) - Math.round(scorerLead * 0.25) : 1082;

    var stadiumText = cleanSnapshotStadium(data.stadium);
    var noteText = String(data.refereeNote || '').replace(/\s+/g, ' ').trim();
    var noteTitle = String(data.refereeNoteTitle || '').trim();

    var hasPenKickers = (data.homePenalties && data.homePenalties.length > 0) || (data.awayPenalties && data.awayPenalties.length > 0);
    if (noteText) {
      var footerSafeY = 1712;
      var infoBlockH = (data.dateLine && stadiumText) ? 88 : ((data.dateLine || stadiumText) ? 38 : 0);
      var boxX = card.x + 68;
      var boxW = card.w - 136;
      var boxPadX = 32;
      var boxPadY = 22;
      var textMaxW = boxW - boxPadX * 2;
      var bandTop = scorersBottom + 28;
      var bandBottom = footerSafeY - (infoBlockH > 0 ? infoBlockH + 34 : 0);
      var availH = Math.max(96, bandBottom - bandTop);

      var sizes = [28, 26, 24, 22, 20, 18];
      var chosen = null;
      for (var si = 0; si < sizes.length; si++) {
        var fs = sizes[si];
        var ls = noteTitle ? Math.max(18, Math.min(23, fs - 3)) : 0;
        var lg = noteTitle ? 14 : 0;
        var lead = Math.round(fs * 1.34);
        var wrapped = wrapSnapshotLines(ctx, noteText, textMaxW, fs, '400');
        var bh = boxPadY * 2 + ls + lg + wrapped.length * lead;
        chosen = { fs: fs, ls: ls, lg: lg, lead: lead, lines: wrapped, bh: bh };
        if (bh <= availH) break;
      }
      if (chosen.bh > availH) {
        var maxLines = Math.max(1, Math.floor((availH - boxPadY * 2 - chosen.ls - chosen.lg) / chosen.lead));
        if (chosen.lines.length > maxLines) {
          var trimmed = chosen.lines.slice(0, maxLines);
          var lastLine = trimmed[maxLines - 1];
          snapshotFont(ctx, '400', chosen.fs);
          if (typeof ctx.letterSpacing === 'string') ctx.letterSpacing = '0px';
          var lastChars = Array.from(lastLine);
          while (lastChars.length > 1 && ctx.measureText(lastChars.join('') + '\u2026').width > textMaxW) {
            lastChars.pop();
          }
          trimmed[maxLines - 1] = lastChars.join('').replace(/[\s,.;:]+$/, '') + '\u2026';
          chosen.lines = trimmed;
          chosen.bh = boxPadY * 2 + chosen.ls + chosen.lg + chosen.lines.length * chosen.lead;
        }
      }

      var boxY = Math.round(bandTop + Math.max(0, (bandBottom - bandTop - chosen.bh) * 0.42));
      ctx.fillStyle = withAlpha(TEXT, 0.09);
      roundRect(ctx, boxX, boxY, boxW, chosen.bh, 22);
      ctx.fill();
      ctx.strokeStyle = withAlpha(TEXT, 0.20);
      ctx.lineWidth = 2;
      roundRect(ctx, boxX, boxY, boxW, chosen.bh, 22);
      ctx.stroke();

      var curY = boxY + boxPadY;
      if (noteTitle) {
        snapshotText(ctx, noteTitle.toUpperCase(), W / 2, curY + chosen.ls / 2, textMaxW, chosen.ls, '600', ACCENT, 'center', 'middle', 0.02);
        curY += chosen.ls + chosen.lg;
      }
      for (var li = 0; li < chosen.lines.length; li++) {
        snapshotText(ctx, chosen.lines[li], W / 2, curY + chosen.lead / 2, textMaxW, chosen.fs, '400', withAlpha(TEXT, 0.94), 'center', 'middle', 0);
        curY += chosen.lead;
      }

      var maxInfoStartY = footerSafeY - (data.dateLine && stadiumText ? 72 : 20);
      var infoYNote = Math.min(maxInfoStartY, Math.max(1480, boxY + chosen.bh + 44));
      if (data.dateLine) {
        snapshotText(ctx, data.dateLine, W / 2, infoYNote, card.w - 200, 34, '400', withAlpha(TEXT, 0.85), 'center', 'middle', 0);
        infoYNote += 54;
      }
      if (stadiumText) {
        snapshotText(ctx, stadiumText, W / 2, infoYNote, card.w - 200, 30, '400', withAlpha(TEXT, 0.62), 'center', 'middle', 0);
      }
    } else if (hasPenKickers) {
      var hp = data.homePenalties || [];
      var ap = data.awayPenalties || [];
      var maxRows = Math.max(hp.length, ap.length);
      var penBoxX = card.x + 68;
      var penBoxW = card.w - 136;
      var penBandTop = scorersBottom + 24;
      var penBandBottom = 1445;
      var penAvail = Math.max(120, penBandBottom - penBandTop);
      var penTitleH = 26;
      var penPadY = 20;
      var penRowH = Math.min(34, Math.max(22, Math.floor((penAvail - penPadY * 2 - penTitleH - 12) / Math.max(1, maxRows))));
      var penFs = Math.min(24, Math.max(16, Math.round(penRowH * 0.72)));
      var penBoxH = penPadY * 2 + penTitleH + 12 + maxRows * penRowH;
      var penBoxY = Math.round(penBandTop + Math.max(0, (penBandBottom - penBandTop - penBoxH) * 0.4));

      ctx.fillStyle = withAlpha(TEXT, 0.09);
      roundRect(ctx, penBoxX, penBoxY, penBoxW, penBoxH, 22);
      ctx.fill();
      ctx.strokeStyle = withAlpha(TEXT, 0.20);
      ctx.lineWidth = 2;
      roundRect(ctx, penBoxX, penBoxY, penBoxW, penBoxH, 22);
      ctx.stroke();

      var pTitleStr = (data.penTitle || 'PENALTIES').toUpperCase() + (data.penScoreText ? '  ' + data.penScoreText : '');
      snapshotText(ctx, pTitleStr, W / 2, penBoxY + penPadY + penTitleH / 2, penBoxW - 60, 21, '600', ACCENT, 'center', 'middle', 0.02);

      var colWPen = penBoxW / 2 - 44;
      var leftCx = penBoxX + penBoxW * 0.25;
      var rightCx = penBoxX + penBoxW * 0.75;
      var rowStartY = penBoxY + penPadY + penTitleH + 12;
      for (var pi = 0; pi < maxRows; pi++) {
        var ry = rowStartY + pi * penRowH + penRowH / 2;
        if (hp[pi]) {
          var hMark = hp[pi].scored ? '\u2713 ' : '\u2715 ';
          snapshotText(ctx, hMark + hp[pi].name, leftCx, ry, colWPen, penFs, hp[pi].scored ? '600' : '400', hp[pi].scored ? TEXT : withAlpha(TEXT, 0.65), 'center', 'middle', -0.01);
        }
        if (ap[pi]) {
          var aMark = ap[pi].scored ? '\u2713 ' : '\u2715 ';
          snapshotText(ctx, aMark + ap[pi].name, rightCx, ry, colWPen, penFs, ap[pi].scored ? '600' : '400', ap[pi].scored ? TEXT : withAlpha(TEXT, 0.65), 'center', 'middle', -0.01);
        }
      }

      var infoYPen = Math.max(1495, penBoxY + penBoxH + 46);
      if (data.dateLine) {
        snapshotText(ctx, data.dateLine, W / 2, infoYPen, card.w - 200, 34, '400', withAlpha(TEXT, 0.85), 'center', 'middle', 0);
        infoYPen += 54;
      }
      if (stadiumText) {
        snapshotText(ctx, stadiumText, W / 2, infoYPen, card.w - 200, 30, '400', withAlpha(TEXT, 0.62), 'center', 'middle', 0);
      }
    } else {
      var infoY = 1480;
      if (data.dateLine) {
        snapshotText(ctx, data.dateLine, W / 2, infoY, card.w - 200, 34, '400', withAlpha(TEXT, 0.85), 'center', 'middle', 0);
        infoY += 54;
      }
      if (stadiumText) {
        snapshotText(ctx, stadiumText, W / 2, infoY, card.w - 200, 30, '400', withAlpha(TEXT, 0.62), 'center', 'middle', 0);
      }
    }

    snapshotText(ctx, '@zfudbalmk', W / 2, 1757, card.w - 200, 28, '600', ACCENT, 'center', 'middle', -0.02);
}

function snapshotClamp(value, lo, hi) {
    return Math.max(lo, Math.min(hi, value));
}

function normalizeScorerToken(word) {
    return String(word || '').split('-').map(function (seg) {
      var chars = Array.from(seg);
      if (!chars.length) return '';
      var first = chars[0].toUpperCase();
      var rest = chars.slice(1).join('');
      var isAllUpper = seg.length > 1 && seg === seg.toUpperCase() && seg !== seg.toLowerCase();
      return first + (isAllUpper ? rest.toLowerCase() : rest);
    }).join('-');
}

function roundScorerNameGroups(groups) {
    var list = groups || [];
    var entries = list.map(function (g) {
      var raw = String(g.name || '').replace(/\s+/g, ' ').trim();
      if (g.isOwnGoal) return { parts: [raw], label: raw, isOwnGoal: true };
      var parts = raw ? raw.split(' ').filter(Boolean) : [];
      if (parts.length === 0) return { parts: [], label: '', isOwnGoal: false };
      var surname = normalizeScorerToken(parts[parts.length - 1]);
      if (parts.length === 1) return { parts: [surname], surname: surname, label: surname, isOwnGoal: false };
      var firstChars = Array.from(parts[0]);
      var initial = firstChars.length ? firstChars[0].toUpperCase() : '';
      var label = initial ? initial + '. ' + surname : surname;
      return { parts: parts, surname: surname, label: label, isOwnGoal: false };
    });
    var labelCount = {};
    entries.forEach(function (e) {
      if (!e.isOwnGoal && e.label) labelCount[e.label] = (labelCount[e.label] || 0) + 1;
    });
    return list.map(function (g, i) {
      var e = entries[i];
      var outName = e.label;
      if (!e.isOwnGoal && e.parts.length > 1 && labelCount[e.label] > 1) {
        outName = normalizeScorerToken(e.parts[0]) + ' ' + e.surname;
      }
      return { name: outName, minutes: g.minutes };
    });
}

function roundScorerLines(ctx, groups, colW, size) {
    var lines = [];
    (groups || []).forEach(function (g) {
      var minutes = g.minutes && g.minutes.length ? '(' + g.minutes.join(', ') + ')' : '';
      var oneLine = minutes ? g.name + ' ' + minutes : g.name;
      if (!minutes || snapshotFits(ctx, oneLine, colW, size, '400', -0.02)) {
        lines.push(oneLine);
      } else {
        lines.push(g.name);
        lines.push(minutes);
      }
    });
    return lines;
}

function snapshotChunkMatches(matches, maxPer) {
    var list = matches || [];
    var limit = maxPer || 6;
    if (list.length <= limit) return [list];
    var parts = Math.ceil(list.length / limit);
    var per = Math.ceil(list.length / parts);
    var chunks = [];
    for (var i = 0; i < list.length; i += per) chunks.push(list.slice(i, i + per));
    return chunks;
}

function drawRoundSnapshot(ctx, W, H, data) {
    var theme = data.theme || {};
    var OUTER = theme.outer || '#c2281b';
    var INNER = theme.inner || '#be372c';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    var card = { x: 72, y: 72, w: W - 144, h: H - 144, r: 40 };
    ctx.fillStyle = INNER;
    roundRect(ctx, card.x, card.y, card.w, card.h, card.r);
    ctx.fill();

    snapshotText(ctx, data.title || '', W / 2, 145, card.w - 80, 99, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, W / 2, 220, card.w - 60, 31, '600', ACCENT, 'center', 'middle', -0.02);

    var matches = data.matches || [];
    var n = Math.max(matches.length, 1);
    var rowsTop = 250;
    var rowsBottom = 1167;
    var rowH = (rowsBottom - rowsTop) / n;

    var nameGap = 6;
    var tile = snapshotClamp(rowH * 0.77, 66, 126);
    var nameSize = Math.round(snapshotClamp(tile * 0.285, 20, 36));
    var nameBox = nameSize * 1.15;
    if (tile + nameBox + nameGap > rowH) {
      tile = snapshotClamp(rowH - nameBox - nameGap, 66, 126);
      nameSize = Math.round(snapshotClamp(tile * 0.285, 20, 36));
      nameBox = nameSize * 1.15;
    }
    var blockH = tile + nameGap + nameBox;
    var tileR = Math.round(tile * 0.17);
    var scoreSize = Math.round(snapshotClamp(tile * 0.45, 34, 57));
    var scorerSize = Math.round(snapshotClamp(tile * 0.17, 16, 22));
    var scorerLead = Math.round(scorerSize * 1.11);
    var homeCx = W / 2 - 128;
    var awayCx = W / 2 + 128;
    var sideGap = 12;
    var sidePad = 16;
    var nameW = Math.min(tile + 120, 246);
    var scoreW = Math.max(120, awayCx - homeCx - tile - 12);

    matches.forEach(function (m, i) {
      var centerY = rowsTop + (i + 0.5) * rowH;
      var blockTop = centerY - blockH / 2;
      var tileCy = blockTop + tile / 2;
      var nameY = blockTop + tile + nameGap + nameBox / 2;

      var drawTile = function (img, cx) {
        ctx.fillStyle = '#ffffff';
        roundRect(ctx, cx - tile / 2, tileCy - tile / 2, tile, tile, tileR);
        ctx.fill();
        if (img) {
          var box = tile - 4;
          var ratio = Math.min(box / img.width, box / img.height);
          var dw = img.width * ratio;
          var dh = img.height * ratio;
          ctx.drawImage(img, cx - dw / 2, tileCy - dh / 2, dw, dh);
        }
      };
      drawTile(m.homeImg, homeCx);
      drawTile(m.awayImg, awayCx);

      snapshotText(ctx, m.scoreText || '', W / 2, tileCy, scoreW, scoreSize, '600', TEXT, 'center', 'middle', -0.02);

      var measureRoundName = function (str, sPx, tEm) {
        var supportsTrack = typeof ctx.letterSpacing === 'string';
        snapshotFont(ctx, '600', sPx);
        if (supportsTrack) ctx.letterSpacing = (tEm * sPx).toFixed(2) + 'px';
        var w = ctx.measureText(str).width;
        if (supportsTrack) ctx.letterSpacing = '0px';
        return w;
      };
      var drawRoundCenteredTight = function (str, cx, maxW) {
        var supportsTrack = typeof ctx.letterSpacing === 'string';
        var fs = nameSize;
        var tr = -0.02;
        var minTr = -0.07;
        if (measureRoundName(str, fs, tr) > maxW && supportsTrack) {
          while (tr > minTr && measureRoundName(str, fs, tr) > maxW) {
            tr = Math.max(minTr, +(tr - 0.005).toFixed(4));
          }
        }
        if (measureRoundName(str, fs, tr) > maxW) {
          tr = -0.06;
          while (fs > 14 && measureRoundName(str, fs, tr) > maxW) {
            fs -= 1;
          }
        }
        ctx.fillStyle = TEXT;
        ctx.textAlign = 'center';
        ctx.textBaseline = 'middle';
        snapshotFont(ctx, '600', fs);
        if (supportsTrack) ctx.letterSpacing = (tr * fs).toFixed(2) + 'px';
        ctx.fillText(str, cx, nameY);
        if (supportsTrack) ctx.letterSpacing = '0px';
      };

      var homeStr = String(m.homeName || '');
      var awayStr = String(m.awayName || '');
      var distCenters = awayCx - homeCx;
      var pairGutter = 18;
      var homeEdgeMaxW = 2 * (homeCx - (card.x + sidePad));
      var awayEdgeMaxW = 2 * ((card.x + card.w - sidePad) - awayCx);
      var baseSymmetricW = distCenters - pairGutter;
      var homeBaseHalf = Math.min(homeEdgeMaxW / 2, measureRoundName(homeStr, nameSize, -0.02) / 2);
      var awayBaseHalf = Math.min(awayEdgeMaxW / 2, measureRoundName(awayStr, nameSize, -0.02) / 2);
      var homeMaxW = Math.min(homeEdgeMaxW, Math.max(baseSymmetricW, 2 * (distCenters - pairGutter - Math.min(awayBaseHalf, baseSymmetricW / 2))));
      var awayMaxW = Math.min(awayEdgeMaxW, Math.max(baseSymmetricW, 2 * (distCenters - pairGutter - Math.min(homeBaseHalf, baseSymmetricW / 2))));
      drawRoundCenteredTight(homeStr, homeCx, homeMaxW);
      drawRoundCenteredTight(awayStr, awayCx, awayMaxW);

      var homeAnchor = homeCx - tile / 2 - sideGap;
      var homeColW = homeAnchor - (card.x + sidePad);
      var awayAnchor = awayCx + tile / 2 + sideGap;
      var awayColW = (card.x + card.w - sidePad) - awayAnchor;

      var drawLines = function (lines, x, colW, align) {
        var startY = tileCy - (lines.length - 1) * scorerLead / 2;
        lines.forEach(function (t, li) {
          snapshotText(ctx, t, x, startY + li * scorerLead, colW, scorerSize, '400', TEXT, align, 'middle', -0.02);
        });
      };
      drawLines(roundScorerLines(ctx, roundScorerNameGroups(m.homeScorers), homeColW, scorerSize), homeAnchor, homeColW, 'right');
      drawLines(roundScorerLines(ctx, roundScorerNameGroups(m.awayScorers), awayColW, scorerSize), awayAnchor, awayColW, 'left');
    });

    snapshotText(ctx, data.footer || '@zfudbalmk', W / 2, 1235, card.w - 80, 23, '600', ACCENT, 'center', 'middle', -0.02);

    if (data.part) {
      snapshotText(ctx, data.part, card.x + card.w - sidePad, 1235, 120, 23, '600', withAlpha(TEXT, 0.7), 'right', 'middle', -0.02);
    }
}
// >>> MATCH_SNAPSHOT_RENDER_END

// >>> SCORERS_SNAPSHOT_RENDER_START
function drawScorersSnapshot(ctx, W, H, data) {
    var s = W / 4000;
    var theme = data.theme || {};
    var OUTER = theme.outer || '#791bc2';
    var INNER = theme.inner || '#852cbe';
    var TILE = theme.tile || '#b14af3';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    ctx.fillStyle = INNER;
    roundRect(ctx, 254 * s, 319 * s, 3492 * s, 4362 * s, 100 * s);
    ctx.fill();

    snapshotText(ctx, data.title || '', 2000 * s, 560 * s, 3260 * s, 367 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, 2000 * s, 815 * s, 3360 * s, 113.5 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var items = (data.scorers || []).slice(0, 10);
    var goalSingular = data.goalSingular || 'goal';
    var goalPlural = data.goalPlural || 'goals';
    var rowY0 = 937 * s;
    var rowStride = 356.7 * s;
    var rowH = 339.5 * s;
    var tileR = 35 * s;

    for (var i = 0; i < items.length; i++) {
      var item = items[i];
      var rowY = rowY0 + i * rowStride;
      var prev = i > 0 ? items[i - 1] : null;
      var isTied = !!prev && (item.pos === prev.pos || item.goals === prev.goals);

      if (!isTied) {
        ctx.fillStyle = TILE;
        roundRect(ctx, 518 * s, rowY, 354 * s, rowH, tileR);
        ctx.fill();
        snapshotText(ctx, String(item.pos), 695 * s, rowY + 176.5 * s, 310 * s, 166.7 * s, '600', TEXT, 'center', 'middle', -0.02);
      }

      ctx.fillStyle = TILE;
      roundRect(ctx, 889 * s, rowY, 2211 * s, rowH, tileR);
      ctx.fill();

      snapshotText(ctx, item.name || '', 1827.5 * s, rowY + 176.5 * s, 1780 * s, 133.3 * s, '600', TEXT, 'center', 'middle', -0.02);

      var crestX = 2766 * s;
      var crestY = rowY + 1.5 * s;
      var crestSize = 336 * s;
      ctx.fillStyle = '#ffffff';
      roundRect(ctx, crestX, crestY, crestSize, crestSize, tileR);
      ctx.fill();
      if (item.logoImg) {
        var box = 326 * s;
        var ratio = Math.min(box / item.logoImg.width, box / item.logoImg.height);
        var dw = item.logoImg.width * ratio;
        var dh = item.logoImg.height * ratio;
        ctx.drawImage(item.logoImg, crestX + (crestSize - dw) / 2, crestY + (crestSize - dh) / 2, dw, dh);
      }

      ctx.fillStyle = TILE;
      roundRect(ctx, 3122 * s, rowY, 356 * s, rowH, tileR);
      ctx.fill();
      snapshotText(ctx, String(item.goals), 3300 * s, rowY + 120 * s, 320 * s, 166.7 * s, '600', TEXT, 'center', 'middle', -0.02);
      var lbl = Number(item.goals) === 1 ? goalSingular : goalPlural;
      snapshotText(ctx, lbl, 3300 * s, rowY + 246 * s, 326 * s, 91.7 * s, '600', TEXT, 'center', 'middle', -0.02);
    }

    snapshotText(ctx, data.footer || '@zfudbalmk', 2000 * s, 4574.5 * s, 3000 * s, 84.4 * s, '600', ACCENT, 'center', 'middle', -0.02);
}

function drawGoalkeepersSnapshot(ctx, W, H, data) {
    var s = W / 4000;
    var theme = data.theme || {};
    var OUTER = theme.outer || '#d95700';
    var INNER = theme.inner || '#e06c2d';
    var TILE = theme.tile || '#e17d47';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    ctx.fillStyle = INNER;
    roundRect(ctx, 254 * s, 319 * s, 3492 * s, 4362 * s, 100 * s);
    ctx.fill();

    snapshotText(ctx, data.title || '', 2000 * s, 550 * s, 3260 * s, 367 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, 2000 * s, 813 * s, 3360 * s, 113.5 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var drawTwoLineHdr = function (raw, cx, maxW) {
      var parts = String(raw || '').split('|').map(function (p) { return p.trim(); }).filter(Boolean);
      if (parts.length >= 2) {
        snapshotText(ctx, parts[0], cx, 1132 * s, maxW, 74 * s, '600', TEXT, 'center', 'middle', -0.02);
        snapshotText(ctx, parts[1], cx, 1208 * s, maxW, 74 * s, '600', TEXT, 'center', 'middle', -0.02);
      } else if (parts.length === 1) {
        snapshotText(ctx, parts[0], cx, 1170 * s, maxW, 74 * s, '600', TEXT, 'center', 'middle', -0.02);
      }
    };
    drawTwoLineHdr(data.colCs || 'clean|sheets', 2823 * s, 330 * s);
    drawTwoLineHdr(data.colGa || 'goals /|90 min', 3181.5 * s, 330 * s);
    drawTwoLineHdr(data.colMins || 'minutes|played', 3540.5 * s, 340 * s);

    var items = (data.goalkeepers || []).slice(0, 5);
    var rowY0 = 1278 * s;
    var rowStride = 600 * s;
    var rowH = 340 * s;
    var tileR = 34 * s;

    for (var i = 0; i < items.length; i++) {
      var item = items[i];
      var rowY = rowY0 + i * rowStride;
      var prev = i > 0 ? items[i - 1] : null;
      var isExactTie = !!prev && item.pos === prev.pos;

      if (!isExactTie) {
        ctx.fillStyle = TILE;
        roundRect(ctx, 310 * s, rowY, 354 * s, rowH, tileR);
        ctx.fill();
        snapshotText(ctx, String(item.pos), 487 * s, rowY + 176.5 * s, 310 * s, 166.9 * s, '600', TEXT, 'center', 'middle', -0.02);
      }

      ctx.fillStyle = TILE;
      roundRect(ctx, 704 * s, rowY, 1918 * s, rowH, tileR);
      ctx.fill();

      snapshotText(ctx, item.name || '', 1494.5 * s, rowY + 176.5 * s, 1490 * s, 133.3 * s, '600', TEXT, 'center', 'middle', -0.02);

      var crestX = 2285 * s;
      var crestY = rowY + 2 * s;
      var crestSize = 336 * s;
      ctx.fillStyle = '#ffffff';
      roundRect(ctx, crestX, crestY, crestSize, crestSize, 35 * s);
      ctx.fill();
      if (item.logoImg) {
        var box = 326 * s;
        var ratio = Math.min(box / item.logoImg.width, box / item.logoImg.height);
        var dw = item.logoImg.width * ratio;
        var dh = item.logoImg.height * ratio;
        ctx.drawImage(item.logoImg, crestX + (crestSize - dw) / 2, crestY + (crestSize - dh) / 2, dw, dh);
      }

      ctx.fillStyle = TILE;
      roundRect(ctx, 2663 * s, rowY, 320 * s, rowH, tileR);
      ctx.fill();
      snapshotText(ctx, String(item.cs), 2823 * s, rowY + 174 * s, 290 * s, 130 * s, '600', TEXT, 'center', 'middle', -0.02);

      ctx.fillStyle = TILE;
      roundRect(ctx, 3022 * s, rowY, 319 * s, rowH, tileR);
      ctx.fill();
      snapshotText(ctx, String(item.ga90), 3181.5 * s, rowY + 174 * s, 290 * s, 130 * s, '600', TEXT, 'center', 'middle', -0.02);

      ctx.fillStyle = TILE;
      roundRect(ctx, 3381 * s, rowY, 319 * s, rowH, tileR);
      ctx.fill();
      snapshotText(ctx, String(item.mins), 3540.5 * s, rowY + 174 * s, 295 * s, 130 * s, '600', TEXT, 'center', 'middle', -0.02);
    }

    if (data.footnote) {
      snapshotText(ctx, data.footnote, 2000 * s, 4287 * s, 3360 * s, 91.8 * s, '400', TEXT, 'center', 'middle', -0.02);
    }

    snapshotText(ctx, data.footer || '@zfudbalmk', 2000 * s, 4574.5 * s, 3000 * s, 84.4 * s, '600', ACCENT, 'center', 'middle', -0.02);
}

function drawStandingsSnapshot(ctx, W, H, data) {
    var s = W / 4000;
    var theme = data.theme || {};
    var OUTER = theme.outer || '#1b23c2';
    var INNER = theme.inner || '#2c33be';
    var ROW = theme.row || '#646bfe';
    var GREEN = theme.green || '#58b742';
    var YELLOW = theme.yellow || '#ffcb10';
    var RED = theme.red || '#fe647e';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#ffffff';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    ctx.fillStyle = INNER;
    roundRect(ctx, 254 * s, 319 * s, 3492 * s, 4362 * s, 100 * s);
    ctx.fill();

    snapshotText(ctx, data.title || '', 2000 * s, 545 * s, 3260 * s, 367 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, 2000 * s, 813 * s, 3360 * s, 113.5 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var rows = data.rows || [];
    var n = rows.length;
    var rowH = 274;
    var gap = 56.5;
    var y0 = 1126;
    var headerY = 1035;

    if (n === 8) {
      rowH = 274; gap = 109; y0 = 1256; headerY = 1165;
    } else if (n < 10) {
      rowH = 274;
      gap = n === 9 ? 80 : 118;
      var headerGap = 91;
      var totalBlockH = headerGap + n * rowH + Math.max(0, n - 1) * gap;
      headerY = Math.max(1020, Math.round(2690 - totalBlockH / 2 + 28));
      y0 = headerY + headerGap;
    } else if (n > 10) {
      y0 = 1090;
      headerY = 1012;
      var availH = 3330;
      gap = Math.max(20, Math.round(availH * 0.14 / (n - 1)));
      rowH = (availH - (n - 1) * gap) / n;
    }

    var rf = rowH / 274;
    var colCxs = [2247.5, 2520, 2792.5, 3065, 3337.5, 3610];
    var divXs = [2111, 2384, 2656, 2929, 3201, 3474];
    var cols = data.cols || ['PTS', 'P', 'W', 'D', 'L', 'GD'];

    for (var ci = 0; ci < 6; ci++) {
      var hdrWeight = ci === 0 ? '600' : '400';
      snapshotText(ctx, cols[ci] || '', colCxs[ci] * s, headerY * s, 240 * s, 78.9 * s, hdrWeight, TEXT, 'center', 'middle', -0.02);
    }

    var crestX = 602 * s;
    var crestSize = rowH * s;
    var nameX = (602 + rowH + 65) * s;
    var maxTeamW = (2085 - (602 + rowH + 65)) * s;
    var rowR = Math.max(18, 35 * rf) * s;
    var crestR = Math.max(14, 24 * rf) * s;
    var supportsTracking = typeof ctx.letterSpacing === 'string';

    for (var i = 0; i < n; i++) {
      var r = rows[i];
      var ry = (y0 + i * (rowH + gap)) * s;
      var rh = rowH * s;
      var fillCol = ROW;
      if (r.zone === 'green') fillCol = GREEN;
      else if (r.zone === 'yellow') fillCol = YELLOW;
      else if (r.zone === 'red') fillCol = RED;

      ctx.fillStyle = fillCol;
      roundRect(ctx, 255 * s, ry, 3489 * s, rh, rowR);
      ctx.fill();

      // Rank number
      snapshotText(ctx, String(r.pos), 428 * s, ry + rh * 0.525, 315 * s, 268 * rf * s, '600', TEXT, 'center', 'middle', -0.03);

      // White crest square
      ctx.fillStyle = '#ffffff';
      roundRect(ctx, crestX, ry, crestSize, crestSize, crestR);
      ctx.fill();
      if (r.logoImg) {
        var cbox = crestSize * 0.94;
        var cratio = Math.min(cbox / r.logoImg.width, cbox / r.logoImg.height);
        var dw = r.logoImg.width * cratio;
        var dh = r.logoImg.height * cratio;
        ctx.drawImage(r.logoImg, crestX + (crestSize - dw) / 2, ry + (crestSize - dh) / 2, dw, dh);
      }

      // Team name + optional smaller italic lighter-weight point deduction suffix e.g. (-12)
      var teamStr = r.team || '';
      var ded = Number(r.deduction || 0);
      var dedStr = ded > 0 ? (' (\u2013' + ded + ')') : '';
      var fs = 127 * rf * s;
      var measureTeam = function (sizePx) {
        snapshotFont(ctx, '600', sizePx);
        if (supportsTracking) ctx.letterSpacing = (-0.02 * sizePx).toFixed(2) + 'px';
        var w1 = ctx.measureText(teamStr).width;
        var w2 = 0;
        if (dedStr) {
          var dedFsM = Math.max(10, sizePx * 0.78);
          snapshotFont(ctx, '400', dedFsM);
          if (supportsTracking) ctx.letterSpacing = (-0.01 * dedFsM).toFixed(2) + 'px';
          w2 = ctx.measureText(dedStr).width + sizePx * 0.08;
        }
        return { w1: w1, total: w1 + w2 };
      };
      var mTeam = measureTeam(fs);
      while (fs > 12 && mTeam.total > maxTeamW) {
        fs -= 1.5;
        mTeam = measureTeam(fs);
      }
      ctx.fillStyle = TEXT;
      ctx.textAlign = 'left';
      ctx.textBaseline = 'middle';
      snapshotFont(ctx, '600', fs);
      if (supportsTracking) ctx.letterSpacing = (-0.02 * fs).toFixed(2) + 'px';
      ctx.fillText(teamStr, nameX, ry + rh * 0.515);
      if (dedStr) {
        var dedFs = Math.max(10, fs * 0.78);
        ctx.save();
        ctx.translate(nameX + mTeam.w1 + fs * 0.06, ry + rh * 0.525);
        ctx.transform(1, 0, -0.18, 1, 0, 0);
        ctx.fillStyle = withAlpha(TEXT, 0.88);
        snapshotFont(ctx, '400', dedFs);
        if (supportsTracking) ctx.letterSpacing = (-0.01 * dedFs).toFixed(2) + 'px';
        ctx.fillText(dedStr, 0, 0);
        ctx.restore();
      }
      if (supportsTracking) ctx.letterSpacing = '0px';

      // 6 vertical column dividers across the row bar
      ctx.fillStyle = INNER;
      for (var di = 0; di < 6; di++) {
        ctx.fillRect(divXs[di] * s, ry, 5 * s, rh);
      }

      // 6 stat columns
      var gdNum = Number(r.gd || 0);
      var gdStr = gdNum > 0 ? ('+' + gdNum) : (gdNum < 0 ? ('\u2013' + Math.abs(gdNum)) : '0');
      var vals = [String(r.pts), String(r.p), String(r.w), String(r.d), String(r.l), gdStr];
      for (var vi = 0; vi < 6; vi++) {
        var vw = vi === 0 ? '600' : '400';
        var vmaxW = vi === 5 ? 250 * s : 240 * s;
        snapshotText(ctx, vals[vi], colCxs[vi] * s, ry + rh * 0.515, vmaxW, 125 * rf * s, vw, TEXT, 'center', 'middle', -0.02);
      }
    }

    snapshotText(ctx, data.footer || '@zfudbalmk', 2000 * s, 4574.5 * s, 3000 * s, 84.4 * s, '600', ACCENT, 'center', 'middle', -0.02);
}

function formatNextRoundDate(dateStr, lang) {
    var raw = String(dateStr || '').trim();
    if (!raw || raw.toUpperCase() === 'NA') return '';
    var day, month, year;
    var mDmy = /^(\d{1,2})\.(\d{1,2})\.(\d{4})$/.exec(raw);
    var mYmd = /^(\d{4})-(\d{1,2})-(\d{1,2})$/.exec(raw);
    if (mDmy) {
      day = parseInt(mDmy[1], 10);
      month = parseInt(mDmy[2], 10);
      year = parseInt(mDmy[3], 10);
    } else if (mYmd) {
      year = parseInt(mYmd[1], 10);
      month = parseInt(mYmd[2], 10);
      day = parseInt(mYmd[3], 10);
    } else {
      return raw;
    }
    var dt = new Date(Date.UTC(year, month - 1, day));
    if (isNaN(dt.getTime())) return raw;
    var wd = dt.getUTCDay();
    var weekdays = {
      mk: ['\u041d\u0435\u0434\u0435\u043b\u0430', '\u041f\u043e\u043d\u0435\u0434\u0435\u043b\u043d\u0438\u043a', '\u0412\u0442\u043e\u0440\u043d\u0438\u043a', '\u0421\u0440\u0435\u0434\u0430', '\u0427\u0435\u0442\u0432\u0440\u0442\u043e\u043a', '\u041f\u0435\u0442\u043e\u043a', '\u0421\u0430\u0431\u043e\u0442\u0430'],
      sq: ['E diel', 'E h\u00ebn\u00eb', 'E mart\u00eb', 'E m\u00ebrkur\u00eb', 'E enjte', 'E premte', 'E shtun\u00eb'],
      es: ['Domingo', 'Lunes', 'Martes', 'Mi\u00e9rcoles', 'Jueves', 'Viernes', 'S\u00e1bado'],
      en: ['Sunday', 'Monday', 'Tuesday', 'Wednesday', 'Thursday', 'Friday', 'Saturday']
    };
    var months = {
      mk: ['\u0458\u0430\u043d\u0443\u0430\u0440\u0438', '\u0444\u0435\u0432\u0440\u0443\u0430\u0440\u0438', '\u043c\u0430\u0440\u0442', '\u0430\u043f\u0440\u0438\u043b', '\u043c\u0430\u0458', '\u0458\u0443\u043d\u0438', '\u0458\u0443\u043b\u0438', '\u0430\u0432\u0433\u0443\u0441\u0442', '\u0441\u0435\u043f\u0442\u0435\u043c\u0432\u0440\u0438', '\u043e\u043a\u0442\u043e\u043c\u0432\u0440\u0438', '\u043d\u043e\u0435\u043c\u0432\u0440\u0438', '\u0434\u0435\u043a\u0435\u043c\u0432\u0440\u0438'],
      sq: ['janar', 'shkurt', 'mars', 'prill', 'maj', 'qershor', 'korrik', 'gusht', 'shtator', 'tetor', 'n\u00ebntor', 'dhjetor'],
      es: ['enero', 'febrero', 'marzo', 'abril', 'mayo', 'junio', 'julio', 'agosto', 'septiembre', 'octubre', 'noviembre', 'diciembre'],
      en: ['January', 'February', 'March', 'April', 'May', 'June', 'July', 'August', 'September', 'October', 'November', 'December']
    };
    var l = weekdays[lang] ? lang : 'mk';
    var wdName = weekdays[l][wd];
    var mName = months[l][month - 1] || '';
    if (l === 'es') return wdName + ', ' + day + ' de ' + mName;
    return wdName + ', ' + day + ' ' + mName;
}

function formatNextRoundTime(timeStr, lang) {
    var raw = String(timeStr || '').trim();
    if (!raw || raw.toUpperCase() === 'NA') return '';
    var m = /^(\d{1,2}):(\d{2})(?::\d{2})?/.exec(raw);
    if (!m) return '';
    var hh = m[1].length === 1 ? '0' + m[1] : m[1];
    var mm = m[2];
    if (hh === '00' && mm === '00') return '';
    var hm = hh + ':' + mm;
    if (lang === 'mk') return hm + ' \u0447';
    if (lang === 'es') return hm + ' h';
    return hm;
}

function formatNextRoundStadium(rawStadium, lang) {
    var raw = String(rawStadium || '').replace(/\s+/g, ' ').trim();
    if (!raw || raw.toUpperCase() === 'NA' || raw.replace(/[\s,.\-–—]/g, '').length < 2) {
      return { line1: '', line2: '' };
    }
    var l = (lang === 'mk' || lang === 'sq' || lang === 'es' || lang === 'en') ? lang : 'mk';

    // Split trailing parenthetical location
    var main = raw;
    var paren = '';
    var pm = /^(.*?)\s*\(([^()]+)\)\s*$/.exec(raw);
    if (pm) {
      main = pm[1].trim();
      paren = pm[2].trim();
    }

    // Extract last city from comma-separated parenthetical location
    var parenParts = paren ? paren.split(',').map(function (p) { return p.trim(); }).filter(Boolean) : [];
    var city = parenParts.length > 0 ? parenParts[parenParts.length - 1] : '';

    var prepSpecs = {
      mk: { re: /^(.*?)\s+\u0432\u043e\s+(.+)$/i, prep: '\u0432\u043e', generic: /^(\u0438\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435|\u0441\u0442\u0430\u0434\u0438\u043e\u043d|\u0442\u0435\u0440\u0435\u043d|\u0444\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0438 \u0442\u0435\u0440\u0435\u043d|\u0433\u0440\u0430\u0434\u0441\u043a\u0438 \u0441\u0442\u0430\u0434\u0438\u043e\u043d|\u0433\u0440\u0430\u0434\u0441\u043a\u043e \u0438\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435)$/i },
      es: { re: /^(.*?)\s+en\s+(.+)$/i, prep: 'en', generic: /^(campo de f\u00fatbol|campo|estadio|estadio municipal|campo de f\u00fatbol municipal)$/i },
      sq: { re: /^(.*?)\s+n\u00eb\s+(.+)$/i, prep: 'n\u00eb', generic: /^(fusha e futbollit|fusha|stadiumi|stadiumi i qytetit|fusha e futbollit e qytetit)$/i },
      en: { re: /^(.*?)\s+in\s+(.+)$/i, prep: 'in', generic: /^(football pitch|pitch|stadium|city stadium|city football pitch)$/i }
    };
    var spec = prepSpecs[l];
    var venueRaw = main;
    var locationRaw = paren;
    var prepMatch = spec.re.exec(main);

    if (prepMatch) {
      var beforePrep = prepMatch[1].trim();
      var subPlace = prepMatch[2].trim();
      var isGeneric = spec.generic.test(beforePrep);
      if (isGeneric) {
        venueRaw = beforePrep + ' ' + spec.prep + ' ' + subPlace;
      } else {
        venueRaw = beforePrep;
      }
      if (city) {
        var subLow = subPlace.toLowerCase();
        var cityLow = city.toLowerCase();
        if (subLow === cityLow || subLow.indexOf(cityLow) !== -1) {
          locationRaw = subPlace;
        } else {
          locationRaw = subPlace + ', ' + city;
        }
      } else {
        locationRaw = subPlace;
      }
    } else if (parenParts.length >= 2) {
      // Avoid repeating district when it is already part of the stadium name
      var firstPart = parenParts[0];
      if (venueRaw.toLowerCase().indexOf(firstPart.toLowerCase()) !== -1) {
        locationRaw = parenParts.slice(1).join(', ');
      }
    }

    // Abbreviate standard venue prefixes when followed by a specific name
    var v = venueRaw;
    if (l === 'mk') {
      if (/^\u0413\u0440\u0430\u0434\u0441\u043a\u0438 \u0441\u0442\u0430\u0434\u0438\u043e\u043d\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0413\u0440\u0430\u0434\u0441\u043a\u0438 \u0441\u0442\u0430\u0434\u0438\u043e\u043d\s+/i, '\u0413.\u0421. ');
      } else if (/^\u0413\u0440\u0430\u0434\u0441\u043a\u043e \u0438\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0413\u0440\u0430\u0434\u0441\u043a\u043e \u0438\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435\s+/i, '\u0413.\u0418. ');
      } else if (/^\u0422\u0440\u0435\u043d\u0438\u043d\u0433 \u0446\u0435\u043d\u0442\u0430\u0440\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0422\u0440\u0435\u043d\u0438\u043d\u0433 \u0446\u0435\u043d\u0442\u0430\u0440\s+/i, '\u0422.\u0426. ');
      } else if (/^\u0422\u0435\u0440\u0435\u043d \u0441\u043e \u0432\u0435\u0448\u0442\u0430\u0447\u043a\u0430 \u0442\u0440\u0435\u0432\u0430\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0422\u0435\u0440\u0435\u043d \u0441\u043e \u0432\u0435\u0448\u0442\u0430\u0447\u043a\u0430 \u0442\u0440\u0435\u0432\u0430\s+/i, '\u0422. ');
      } else if (/^\u0421\u0442\u0430\u0434\u0438\u043e\u043d\s+(?!\u0432\u043e\s)(?:\u043d\u0430\s+)?(.+)$/i.test(v)) {
        v = v.replace(/^\u0421\u0442\u0430\u0434\u0438\u043e\u043d\s+(?:\u043d\u0430\s+)?/i, '\u0421. ');
      } else if (/^\u0418\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435\s+(?!\u0432\u043e\s|\u043d\u0430\s+\u0410\u041c\u0421(?:\s|$)|\u0441\u043e\s+\u0432\u0435\u0448\u0442\u0430\u0447\u043a\u0430)(.+)$/i.test(v)) {
        v = v.replace(/^\u0418\u0433\u0440\u0430\u043b\u0438\u0448\u0442\u0435\s+/i, '\u0418. ');
      } else if (/^\u0422\u0435\u0440\u0435\u043d\s+(?!\u0432\u043e\s)(.+)$/i.test(v)) {
        v = v.replace(/^\u0422\u0435\u0440\u0435\u043d\s+/i, '\u0422. ');
      } else if (/^\u0424\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0438 \u0442\u0435\u0440\u0435\u043d\s+\u0432\u043e\s+(.+)$/i.test(v)) {
        v = v.replace(/^\u0424\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0438 \u0442\u0435\u0440\u0435\u043d\s+/i, '\u0422\u0435\u0440\u0435\u043d ');
      }
    } else if (l === 'es') {
      if (/^Estadio Municipal\s+(.+)$/i.test(v)) {
        v = v.replace(/^Estadio Municipal\s+/i, 'E.M. ');
      } else if (/^Centro de entrenamiento\s+(.+)$/i.test(v)) {
        v = v.replace(/^Centro de entrenamiento\s+/i, 'C.E. ');
      } else if (/^Campo de f\u00fatbol de c\u00e9sped artificial\s+(.+)$/i.test(v)) {
        v = v.replace(/^Campo de f\u00fatbol de c\u00e9sped artificial\s+/i, 'C. ');
      } else if (/^Campo de f\u00fatbol de c\u00e9sped artificial$/i.test(v)) {
        v = 'Campo de c\u00e9sped artificial';
      } else if (/^Campo de f\u00fatbol municipal$/i.test(v)) {
        v = 'Campo municipal';
      } else if (/^Campo de f\u00fatbol\s+AMS$/i.test(v)) {
        v = 'Campo AMS';
      } else if (/^Campo de f\u00fatbol\s+en\s+(.+)$/i.test(v)) {
        v = v.replace(/^Campo de f\u00fatbol\s+/i, 'Campo ');
      } else if (/^Campo de f\u00fatbol\s+(.+)$/i.test(v)) {
        v = v.replace(/^Campo de f\u00fatbol\s+/i, 'C. ');
      } else if (/^Estadio\s+(?!Municipal\b|en\s)(.+)$/i.test(v)) {
        v = v.replace(/^Estadio\s+/i, 'E. ');
      }
    } else if (l === 'sq') {
      if (/^Stadiumi i qytetit\s+(.+)$/i.test(v)) {
        v = v.replace(/^Stadiumi i qytetit\s+/i, 'S.Q. ');
      } else if (/^Qendra st\u00ebrvitore\s+(.+)$/i.test(v)) {
        v = v.replace(/^Qendra st\u00ebrvitore\s+/i, 'Q.S. ');
      } else if (/^Fusha e futbollit me bar artificial\s+(.+)$/i.test(v)) {
        v = v.replace(/^Fusha e futbollit me bar artificial\s+/i, 'F. ');
      } else if (/^Fusha e futbollit me bar artificial$/i.test(v)) {
        v = 'Fusha me bar artificial';
      } else if (/^Fusha e futbollit e qytetit$/i.test(v)) {
        v = 'Fusha e qytetit';
      } else if (/^Fusha e futbollit e AMS-s\u00eb$/i.test(v)) {
        v = 'Fusha e AMS-s\u00eb';
      } else if (/^Fusha e futbollit\s+n\u00eb\s+(.+)$/i.test(v)) {
        v = v.replace(/^Fusha e futbollit\s+/i, 'Fusha ');
      } else if (/^Fusha e futbollit\s+(.+)$/i.test(v)) {
        v = v.replace(/^Fusha e futbollit\s+/i, 'F. ');
      } else if (/^Stadiumi\s+(?!i qytetit\b|n\u00eb\s)(?:i\s+)?(.+)$/i.test(v)) {
        v = v.replace(/^Stadiumi\s+(?:i\s+)?/i, 'S. ');
      }
    } else if (l === 'en') {
      if (/^(.+?)\s+City Stadium$/i.test(v)) {
        v = v.replace(/\s+City Stadium$/i, ' City St.');
      } else if (/^(.+?)\s+Training Centre$/i.test(v)) {
        v = v.replace(/\s+Training Centre$/i, ' T.C.');
      } else if (/^Artificial Turf Football Pitch\s+(.+)$/i.test(v)) {
        v = v.replace(/^Artificial Turf Football Pitch\s+/i, '') + ' Pitch';
      } else if (/^Artificial Turf Football Pitch$/i.test(v)) {
        v = 'Artificial Turf Pitch';
      } else if (/^Football Pitch\s+in\s+(.+)$/i.test(v)) {
        v = v.replace(/^Football Pitch\s+/i, 'Pitch ');
      } else if (/^(.+?)\s+Football Pitch$/i.test(v)) {
        v = v.replace(/\s+Football Pitch$/i, ' Pitch');
      } else if (/^(.+?)\s+Stadium$/i.test(v) && v.length > 22) {
        v = v.replace(/\s+Stadium$/i, ' St.');
      }
    }

    return { line1: v.trim(), line2: locationRaw.trim() };
}

function drawNextRoundSnapshot(ctx, W, H, data) {
    var s = W / 4000;
    var theme = data.theme || {};
    var OUTER = theme.outer || '#1bc242';
    var INNER = theme.inner || '#339a25';
    var CARD = theme.card || '#c2ff9d';
    var ACCENT = theme.accent || '#fbe84d';
    var TEXT = theme.text || '#000000';
    var lang = data.lang || 'mk';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    ctx.fillStyle = INNER;
    roundRect(ctx, 254 * s, 319 * s, 3492 * s, 4362 * s, 100 * s);
    ctx.fill();

    snapshotText(ctx, data.title || '', 2000 * s, 560 * s, 3260 * s, 367 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var subtitle = [data.comp, data.round, data.season, data.part].filter(Boolean).join(' | ');
    snapshotText(ctx, subtitle, 2000 * s, 813 * s, 3360 * s, 113.5 * s, '600', ACCENT, 'center', 'middle', -0.02);

    var matches = data.matches || [];
    var n = matches.length;
    var cardH = 543;
    var gap = 145.5;
    var y0 = 1059;

    if (n === 5) {
      cardH = 543; gap = 145.5; y0 = 1059;
    } else if (n === 4) {
      cardH = 543; gap = 212.5; y0 = 1283;
    } else if (n >= 1 && n <= 3) {
      cardH = 543; gap = 215;
      var blockH = n * cardH + (n - 1) * gap;
      y0 = Math.round(2700 - blockH / 2);
    } else if (n === 6) {
      cardH = 490; gap = 102; y0 = 980;
    } else if (n > 6) {
      var availH = 3470;
      gap = 72;
      cardH = (availH - (n - 1) * gap) / n;
      y0 = 975;
    }

    var cf = cardH / 543;
    var cardX = 487 * s;
    var cardW = 3026 * s;
    var cardR = 75 * cf * s;
    var crestSize = 424 * cf * s;
    var crestR = 46 * cf * s;
    var padX = 121 * cf * s;
    var homeCrestX = cardX + padX;
    var awayCrestX = cardX + cardW - padX - crestSize;
    var nameGap = 36 * cf * s;
    var homeNameX = homeCrestX + crestSize + nameGap;
    var awayNameX = awayCrestX - nameGap;
    var supportsTracking = typeof ctx.letterSpacing === 'string';

    var measureTrack = function (str, weight, sizePx, trackEm) {
      snapshotFont(ctx, weight, sizePx);
      if (supportsTracking) ctx.letterSpacing = (trackEm * sizePx).toFixed(2) + 'px';
      var w = ctx.measureText(str).width;
      if (supportsTracking) ctx.letterSpacing = '0px';
      return w;
    };

    var drawClubSide = function (name, xAnchor, cy, maxW, align) {
      var text = String(name || '').trim();
      if (!text) return;
      var baseFs = 108 * cf * s;
      var tokens = text.split(/\s+/);
      var singleW = measureTrack(text, '600', baseFs, -0.02);

      // Prefer 1 line when it fits naturally, or when tightening letter-spacing fits at full baseFs
      var hasShortToken = tokens.length === 2 && (tokens[0].length <= 4 || tokens[1].length <= 4);
      var useSingle = tokens.length === 1 || singleW <= maxW;
      var chosenTrack = -0.02;

      if (!useSingle && hasShortToken && supportsTracking) {
        var tightTrack = -0.02;
        var tightW = singleW;
        while (tightW > maxW && tightTrack > -0.085) {
          tightTrack = Math.max(-0.085, +(tightTrack - 0.005).toFixed(4));
          tightW = measureTrack(text, '600', baseFs, tightTrack);
        }
        if (tightW <= maxW) {
          useSingle = true;
          chosenTrack = tightTrack;
        }
      }

      ctx.fillStyle = TEXT;
      ctx.textAlign = align;
      ctx.textBaseline = 'middle';

      if (useSingle) {
        var fs = baseFs;
        var tr = chosenTrack;
        if (supportsTracking) {
          while (measureTrack(text, '600', fs, tr) > maxW && tr > -0.095) {
            tr = Math.max(-0.095, +(tr - 0.005).toFixed(4));
          }
        }
        // Only reduce font size as an emergency fallback if still overflowing at tightest tracking
        while (measureTrack(text, '600', fs, tr) > maxW && fs > 14) {
          fs -= 1;
        }
        snapshotFont(ctx, '600', fs);
        if (supportsTracking) ctx.letterSpacing = (tr * fs).toFixed(2) + 'px';
        ctx.fillText(text, xAnchor, cy);
        if (supportsTracking) ctx.letterSpacing = '0px';
        return;
      }

      // Split into 2 balanced lines at full baseFs, tightening letter-spacing before ever shrinking font
      var bestSplit = 1;
      var bestMax = Infinity;
      for (var sp = 1; sp < tokens.length; sp++) {
        var l1 = tokens.slice(0, sp).join(' ');
        var l2 = tokens.slice(sp).join(' ');
        var mw = Math.max(measureTrack(l1, '600', baseFs, -0.02), measureTrack(l2, '600', baseFs, -0.02));
        if (mw < bestMax) {
          bestMax = mw;
          bestSplit = sp;
        }
      }
      var lineA = tokens.slice(0, bestSplit).join(' ');
      var lineB = tokens.slice(bestSplit).join(' ');
      var fs2 = baseFs;
      var tr2 = -0.02;
      if (supportsTracking) {
        while (
          Math.max(measureTrack(lineA, '600', fs2, tr2), measureTrack(lineB, '600', fs2, tr2)) > maxW &&
          tr2 > -0.095
        ) {
          tr2 = Math.max(-0.095, +(tr2 - 0.005).toFixed(4));
        }
      }
      while (
        Math.max(measureTrack(lineA, '600', fs2, tr2), measureTrack(lineB, '600', fs2, tr2)) > maxW &&
        fs2 > 14
      ) {
        fs2 -= 1;
      }
      var lineGap = fs2 * 1.15;
      snapshotFont(ctx, '600', fs2);
      if (supportsTracking) ctx.letterSpacing = (tr2 * fs2).toFixed(2) + 'px';
      ctx.fillText(lineA, xAnchor, cy - lineGap / 2);
      ctx.fillText(lineB, xAnchor, cy + lineGap / 2);
      if (supportsTracking) ctx.letterSpacing = '0px';
    };

    var infoMaxW = 840 * s;
    var infoFsBase = 58.7 * cf * s;
    var infoLineH = 71 * cf * s;

    for (var i = 0; i < n; i++) {
      var m = matches[i];
      var cyCard = (y0 + i * (cardH + gap)) * s;
      var ch = cardH * s;
      var midY = cyCard + ch / 2;

      ctx.fillStyle = CARD;
      roundRect(ctx, cardX, cyCard, cardW, ch, cardR);
      ctx.fill();

      // White crest squares
      var crestY = cyCard + (ch - crestSize) / 2;
      var drawCrest = function (xBox, img) {
        ctx.fillStyle = '#ffffff';
        roundRect(ctx, xBox, crestY, crestSize, crestSize, crestR);
        ctx.fill();
        if (img) {
          var box = crestSize * 0.92;
          var ratio = Math.min(box / img.width, box / img.height);
          var dw = img.width * ratio;
          var dh = img.height * ratio;
          ctx.drawImage(img, xBox + (crestSize - dw) / 2, crestY + (crestSize - dh) / 2, dw, dh);
        }
      };
      drawCrest(homeCrestX, m.homeImg);
      drawCrest(awayCrestX, m.awayImg);

      // Build center info stack (date, time, shortened stadium, location)
      var infoLines = [];
      if (m.cancelledLabel) {
        infoLines.push(m.cancelledLabel);
      } else {
        var dateLine = m.dateLine != null ? m.dateLine : formatNextRoundDate(m.date, lang);
        var timeLine = m.timeLine != null ? m.timeLine : formatNextRoundTime(m.time, lang);
        var stadObj = (m.stadiumLine1 != null || m.stadiumLine2 != null)
          ? { line1: m.stadiumLine1 || '', line2: m.stadiumLine2 || '' }
          : formatNextRoundStadium(m.stadium, lang);
        if (dateLine) infoLines.push(dateLine);
        if (timeLine) infoLines.push(timeLine);
        if (stadObj.line1) infoLines.push(stadObj.line1);
        if (stadObj.line2) infoLines.push(stadObj.line2);
      }

      // Measure actual info width so club names get exact safe room without ever touching
      var actualInfoW = 0;
      if (infoLines.length > 0) {
        for (var li = 0; li < infoLines.length; li++) {
          var lw = measureTrack(infoLines[li], '400', infoFsBase, -0.01);
          if (lw > actualInfoW) actualInfoW = lw;
        }
        actualInfoW = Math.min(actualInfoW, infoMaxW);
      } else {
        actualInfoW = 140 * s;
      }

      var halfInfo = Math.max(actualInfoW / 2, 260 * s);
      var gutter = 58 * cf * s;
      var availTeamW = Math.max(440 * s, Math.min(565 * cf * s, (2000 * s - halfInfo - gutter) - homeNameX));

      // Draw home and away club names
      drawClubSide(m.homeName, homeNameX, midY, availTeamW, 'left');
      drawClubSide(m.awayName, awayNameX, midY, availTeamW, 'right');

      // Draw center info lines vertically centered
      if (infoLines.length === 0) {
        snapshotText(ctx, 'vs', 2000 * s, midY, 200 * s, 72 * cf * s, '600', withAlpha(TEXT, 0.45), 'center', 'middle', 0);
      } else {
        var totalInfoH = (infoLines.length - 1) * infoLineH;
        var startY = midY - totalInfoH / 2;
        for (var k = 0; k < infoLines.length; k++) {
          snapshotText(ctx, infoLines[k], 2000 * s, startY + k * infoLineH, infoMaxW, infoFsBase, '400', TEXT, 'center', 'middle', -0.01);
        }
      }
    }

    snapshotText(ctx, data.footer || '@zfudbalmk', 2000 * s, 4574.5 * s, 3000 * s, 84.4 * s, '600', ACCENT, 'center', 'middle', -0.02);
}
// >>> SCORERS_SNAPSHOT_RENDER_END

function loadRankingSnapshotLogo(url) {
    return new Promise((resolve) => {
      if (!url) return resolve(null);
      const fullResUrl = String(url).replace('/Logos/64/', '/Logos/');
      const img = new Image();
      img.crossOrigin = 'anonymous';
      img.onload = () => resolve(img);
      img.onerror = () => resolve(null);
      img.src = fullResUrl;
    });
}

async function deliverSnapshotCanvas(canvas, filename, titleText) {
    const blob = await new Promise((resolve) => canvas.toBlob(resolve, 'image/png'));
    const file = new File([blob], filename, { type: 'image/png' });
    if (navigator.canShare && navigator.canShare({ files: [file] })) {
      try {
        await navigator.share({ files: [file], title: titleText });
        return;
      } catch (err) {
        if (err && err.name === 'AbortError') return;
      }
    }
    const url = URL.createObjectURL(blob);
    const a = document.createElement('a');
    a.href = url; a.download = filename; a.click();
    setTimeout(() => URL.revokeObjectURL(url), 5000);
}

function _setShareBtnLoading(btn, labelText) {
    if (!btn) return;
    btn.disabled = true;
    btn.dataset.originalHtml = btn.innerHTML;
    btn.textContent = '';
    const sp = document.createElement('span');
    sp.className = 'zf-spinner';
    sp.setAttribute('aria-hidden', 'true');
    btn.appendChild(sp);
    if (labelText) {
      btn.appendChild(document.createTextNode(' ' + labelText));
    }
}

async function shareGoalkeepersSnapshot() {
    const dataEl = document.getElementById('goalkeepers-snapshot-data');
    if (!dataEl) return;
    const snap = JSON.parse(dataEl.textContent);
    const shareBtn = document.getElementById('goalkeepers-share-btn');
    if (shareBtn) {
      _setShareBtnLoading(shareBtn, extractCurrentLangText((snap.translations && snap.translations.share_label) || '', currentLang));
    }
    try {
      await ensureRubikFont();
      const W = 1080, H = 1350;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');
      const tr = snap.translations || {};
      const pickLang = (obj, fb) => {
        if (!obj) return fb || '';
        if (typeof obj === 'string') return extractCurrentLangText(obj, currentLang).trim() || (fb || '');
        return obj[currentLang] || obj.mk || obj.en || fb || '';
      };
      const rawRows = (snap.goalkeepers || []).slice(0, 5);
      const logos = await Promise.all(rawRows.map((r) => loadRankingSnapshotLogo(r.logo_path)));
      const titleText = pickLang(tr.title, 'GOALKEEPERS').toUpperCase();
      const compText = (extractCurrentLangText(snap.comp_name_base || '', currentLang) || '').trim()
        || extractCurrentLangText(snap.comp_name || '', currentLang);
      const roundText = extractCurrentLangText(snap.round_label || '', currentLang).trim();
      const seasonLbl = pickLang(tr.season, '').toLowerCase();
      const seasonText = snap.season_display ? (seasonLbl ? seasonLbl + ' ' : '') + snap.season_display : '';
      drawGoalkeepersSnapshot(ctx, W, H, {
        title: titleText,
        comp: compText,
        round: roundText,
        season: seasonText,
        colCs: pickLang(tr.col_cs, 'clean|sheets'),
        colGa: pickLang(tr.col_ga, 'goals /|90 min'),
        colMins: pickLang(tr.col_mins, 'minutes|played'),
        footnote: pickLang(tr.footnote, ''),
        footer: '@zfudbalmk',
        theme: snap.theme || null,
        goalkeepers: rawRows.map((r, idx) => ({
          pos: r.pos,
          name: extractCurrentLangText(r.name || '', currentLang),
          cs: r.cs,
          ga90: r.ga90,
          mins: r.mins,
          logoImg: logos[idx]
        }))
      });
      await deliverSnapshotCanvas(canvas, (snap.comp_id || 'goalkeepers') + '_golmanki_' + currentLang + '.png', titleText);
    } catch (e) {
      console.error('Error generating goalkeepers snapshot:', e);
    } finally {
      if (shareBtn && shareBtn.dataset.originalHtml) {
        shareBtn.innerHTML = shareBtn.dataset.originalHtml;
        shareBtn.disabled = false;
      }
    }
}

async function shareStandingsSnapshot() {
    const dataEl = document.getElementById('standings-snapshot-data');
    if (!dataEl) return;
    const snap = JSON.parse(dataEl.textContent);
    const shareBtn = document.getElementById('standings-share-btn');
    if (shareBtn) {
      _setShareBtnLoading(shareBtn, extractCurrentLangText((snap.translations && snap.translations.share_label) || '', currentLang));
    }
    try {
      await ensureRubikFont();
      const W = 1080, H = 1350;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');
      const tr = snap.translations || {};
      const pickLang = (obj, fb) => {
        if (!obj) return fb || '';
        if (typeof obj === 'string') return extractCurrentLangText(obj, currentLang).trim() || (fb || '');
        return obj[currentLang] || obj.mk || obj.en || fb || '';
      };
      const rawRows = snap.rows || [];
      const logos = await Promise.all(rawRows.map((r) => loadRankingSnapshotLogo(r.logo_path)));
      const titleText = pickLang(tr.title, 'TABLE').toUpperCase();
      const compText = (extractCurrentLangText(snap.comp_name_base || '', currentLang) || '').trim()
        || extractCurrentLangText(snap.comp_name || '', currentLang);
      const roundText = extractCurrentLangText(snap.round_label || '', currentLang).trim();
      const seasonLbl = pickLang(tr.season, '').toLowerCase();
      const seasonText = snap.season_display ? (seasonLbl ? seasonLbl + ' ' : '') + snap.season_display : '';
      const cols = [
        pickLang(tr.col_pts, 'PTS'),
        pickLang(tr.col_p, 'P'),
        pickLang(tr.col_w, 'W'),
        pickLang(tr.col_d, 'D'),
        pickLang(tr.col_l, 'L'),
        pickLang(tr.col_gd, 'GD')
      ];
      drawStandingsSnapshot(ctx, W, H, {
        title: titleText,
        comp: compText,
        round: roundText,
        season: seasonText,
        cols: cols,
        footer: '@zfudbalmk',
        theme: snap.theme || null,
        rows: rawRows.map((r, idx) => ({
          pos: r.pos,
          team: extractCurrentLangText(r.team || '', currentLang),
          deduction: r.deduction || 0,
          pts: r.pts,
          p: r.p,
          w: r.w,
          d: r.d,
          l: r.l,
          gd: r.gd,
          zone: r.zone || '',
          logoImg: logos[idx]
        }))
      });
      await deliverSnapshotCanvas(canvas, (snap.comp_id || 'standings') + '_tabela_' + currentLang + '.png', titleText);
    } catch (e) {
      console.error('Error generating standings snapshot:', e);
    } finally {
      if (shareBtn && shareBtn.dataset.originalHtml) {
        shareBtn.innerHTML = shareBtn.dataset.originalHtml;
        shareBtn.disabled = false;
      }
    }
}

async function shareScorersSnapshot() {
    const dataEl = document.getElementById('scorers-snapshot-data');
    if (!dataEl) return;
    const snap = JSON.parse(dataEl.textContent);
    const shareBtn = document.getElementById('scorers-share-btn');
    if (shareBtn) {
      _setShareBtnLoading(shareBtn, extractCurrentLangText((snap.translations && snap.translations.share_label) || '', currentLang));
    }

    try {
      await ensureRubikFont();
      const W = 1080;
      const H = 1350;
      const canvas = document.createElement('canvas');
      canvas.width = W;
      canvas.height = H;
      const ctx = canvas.getContext('2d');

      const tr = snap.translations || {};
      const pickLang = (obj, fb) => {
        if (!obj) return fb || '';
        if (typeof obj === 'string') return extractCurrentLangText(obj, currentLang).trim() || (fb || '');
        return obj[currentLang] || obj.mk || obj.en || fb || '';
      };

      const loadLogo = loadRankingSnapshotLogo;

      const rawRows = (snap.scorers || []).slice(0, 10);
      const logos = await Promise.all(rawRows.map((r) => loadLogo(r.logo_path)));
      const scorers = rawRows.map((r, idx) => ({
        pos: r.pos,
        name: extractCurrentLangText(r.name || '', currentLang),
        goals: r.goals,
        logoImg: logos[idx]
      }));

      const titleText = pickLang(tr.title, 'TOP SCORERS').toUpperCase();
      const compText = (extractCurrentLangText(snap.comp_name_base || '', currentLang) || '').trim()
        || extractCurrentLangText(snap.comp_name || '', currentLang);
      const roundText = extractCurrentLangText(snap.round_label || '', currentLang).trim();
      const seasonLbl = pickLang(tr.season, '').toLowerCase();
      const seasonText = snap.season_display ? (seasonLbl ? seasonLbl + ' ' : '') + snap.season_display : '';

      drawScorersSnapshot(ctx, W, H, {
        title: titleText,
        comp: compText,
        round: roundText,
        season: seasonText,
        goalSingular: pickLang(tr.goal_singular, 'goal'),
        goalPlural: pickLang(tr.goal_plural, 'goals'),
        footer: '@zfudbalmk',
        theme: snap.theme || null,
        scorers: scorers
      });

      const blob = await new Promise((resolve) => canvas.toBlob(resolve, 'image/png'));
      const filename = (snap.comp_id || 'scorers') + '_strelci_' + currentLang + '.png';
      const file = new File([blob], filename, { type: 'image/png' });
      if (navigator.canShare && navigator.canShare({ files: [file] })) {
        try {
          await navigator.share({ files: [file], title: titleText });
        } catch (err) {
          if (err && err.name !== 'AbortError') {
            const url = URL.createObjectURL(blob);
            const a = document.createElement('a');
            a.href = url; a.download = filename; a.click();
            setTimeout(() => URL.revokeObjectURL(url), 5000);
          }
        }
      } else {
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url; a.download = filename; a.click();
        setTimeout(() => URL.revokeObjectURL(url), 5000);
      }
    } catch (e) {
      console.error('Error generating scorers snapshot:', e);
    } finally {
      if (shareBtn && shareBtn.dataset.originalHtml) {
        shareBtn.innerHTML = shareBtn.dataset.originalHtml;
        shareBtn.disabled = false;
      }
    }
}

async function shareMatchSnapshot() {
    const dataEl = document.getElementById('match-snapshot-data');
    if (!dataEl) return;
    const matchData = JSON.parse(dataEl.textContent);

    const shareBtn = document.getElementById('mp-share-btn');
    if (shareBtn) {
      _setShareBtnLoading(shareBtn, extractCurrentLangText(matchData.translations.share_match || '', currentLang));
    }

    try {
      await ensureRubikFont();

      const W = 1080;
      const H = 1920;
      const canvas = document.createElement('canvas');
      canvas.width = W;
      canvas.height = H;
      const ctx = canvas.getContext('2d');

      const tr = matchData.translations || {};
      const pickLang = (obj) => (obj && (obj[currentLang] || obj.mk || obj.en)) || '';
      const resultTitle = pickLang(tr.result_title);
      const ogLabel = pickLang(tr.own_goal);
      const defaultNoteTitleByLang = { mk: '\u0417\u0430\u0431\u0435\u043b\u0435\u0448\u043a\u0430 \u043d\u0430 \u0441\u0443\u0434\u0438\u0458\u0430\u0442\u0430', sq: 'Sh\u00ebnimi i gjyqtarit', es: 'Notas del \u00e1rbitro', en: "Referee's notes" };
      const noteTitle = pickLang(tr.referee_note_title) || defaultNoteTitleByLang[currentLang] || defaultNoteTitleByLang.mk;
      const rawNote = matchData.referee_note;
      let refereeNote = '';
      if (rawNote && typeof rawNote === 'object') {
        refereeNote = String(rawNote[currentLang] || rawNote.mk || '').trim();
      } else if (rawNote) {
        refereeNote = String(rawNote).trim();
      } else {
        const domNoteEl =
          document.querySelector(`.mp-notes-text .lang-${currentLang}`) ||
          document.querySelector('.mp-notes-text .lang-mk') ||
          document.querySelector('.mp-notes-text');
        refereeNote = String(domNoteEl ? domNoteEl.textContent : '').trim();
      }

      const loadLogo = loadRankingSnapshotLogo;

      const [homeLogo, awayLogo] = await Promise.all([
        loadLogo(matchData.local_logo_path),
        loadLogo(matchData.visitante_logo_path)
      ]);

      const dateLineParts = [];
      if (matchData.date) dateLineParts.push(formatMatchDate(matchData.date));
      if (matchData.time) dateLineParts.push(matchData.time);

      var penShortLbl = pickLang(tr.penalties_short) || 'pen.';
      var penScoreText = (matchData.penHome !== '' && matchData.penHome !== undefined && matchData.penAway !== '' && matchData.penAway !== undefined)
        ? '(' + penShortLbl + ' ' + matchData.penHome + ':' + matchData.penAway + ')'
        : '';
      var mapPenKickers = function (arr) {
        return (arr || []).map(function (k) {
          return {
            name: extractCurrentLangText(k.player || '', currentLang).trim(),
            scored: Boolean(k.scored)
          };
        }).filter(function (k) { return Boolean(k.name); });
      };

      const view = {
        title: resultTitle ? resultTitle.toUpperCase() : '',
        comp: (extractCurrentLangText(matchData.comp_name_base || '', currentLang) || '').trim() || extractCurrentLangText(matchData.comp_name || '', currentLang),
        round: extractCurrentLangText(matchData.round_label || '', currentLang),
        homeName: extractCurrentLangText(matchData.homeTeam || '', currentLang),
        awayName: extractCurrentLangText(matchData.awayTeam || '', currentLang),
        homeScore: matchData.homeScore || '0',
        awayScore: matchData.awayScore || '0',
        penScoreText: penScoreText,
        penTitle: pickLang(tr.penalties_title) || 'Penalties',
        homePenalties: mapPenKickers(matchData.homePenalties),
        awayPenalties: mapPenKickers(matchData.awayPenalties),
        homeScorers: buildScorerGroups(matchData.homeGoals, (h) => extractCurrentLangText(h, currentLang), ogLabel),
        awayScorers: buildScorerGroups(matchData.awayGoals, (h) => extractCurrentLangText(h, currentLang), ogLabel),
        dateLine: dateLineParts.join('  \u00b7  '),
        stadium: cleanSnapshotStadium(extractCurrentLangText(matchData.stadium || '', currentLang)),
        refereeNote: refereeNote,
        refereeNoteTitle: noteTitle,
        theme: matchData.theme || null
      };

      drawMatchSnapshot(ctx, W, H, view, { home: homeLogo, away: awayLogo });

      canvas.toBlob((blob) => {
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url;
        const safeLocal = (matchData.local_slug || '').trim() || 'home';
        const safeVisit = (matchData.visitante_slug || '').trim() || 'away';
        a.download = safeLocal + '_vs_' + safeVisit + '.png';
        document.body.appendChild(a);
        a.click();
        document.body.removeChild(a);
        URL.revokeObjectURL(url);

        if (shareBtn) {
          shareBtn.disabled = false;
          shareBtn.innerHTML = shareBtn.dataset.originalHtml || '';
        }
      }, 'image/png');

    } catch(e) {
      console.error('Match snapshot generation failed:', e);
      if (shareBtn) {
        shareBtn.disabled = false;
        shareBtn.innerHTML = shareBtn.dataset.originalHtml || '';
      }
    }
}


async function shareRoundSnapshot(hubData, roundIndex, shareBtn) {
  if (!shareBtn) shareBtn = document.getElementById('comp-hub-share-btn');
    const roundData = hubData.jornadas_data[roundIndex];
    if (!roundData || !roundData.partidos || roundData.partidos.length === 0) return;

    if (shareBtn) {
      _setShareBtnLoading(shareBtn, extractCurrentLangText(hubData.translations.share_round || '', currentLang));
    }

    try {
      await ensureRubikFont();

      const W = 1080;
      const H = 1350;
      const canvas = document.createElement('canvas');
      canvas.width = W;
      canvas.height = H;
      const ctx = canvas.getContext('2d');

      const tr = hubData.translations || {};
      const resolveTr = (val, fallback) => {
        if (!val) return fallback || '';
        if (typeof val === 'string') return extractCurrentLangText(val, currentLang).trim() || (fallback || '');
        return val[currentLang] || val.mk || val.en || fallback || '';
      };
      const defaultResultsByLang = { mk: '\u0420\u0435\u0437\u0443\u043b\u0442\u0430\u0442\u0438', sq: 'Rezultatet', es: 'Resultados', en: 'Results' };
      const defaultNextByLang = { mk: '\u0421\u043b\u0435\u0434\u043d\u043e \u043a\u043e\u043b\u043e', sq: 'Raundi i ardhsh\u00ebm', es: 'Pr\u00f3xima jornada', en: 'Next round' };
      const defaultOgByLang = { mk: '(\u0410\u0413)', sq: '(AG)', es: '(AG)', en: '(OG)' };
      const ogLabel = resolveTr(tr.own_goal, defaultOgByLang[currentLang] || '(OG)');

      const loadLogo = loadRankingSnapshotLogo;

      const allPartidos = roundData.partidos || [];
      const nonCancelled = allPartidos.filter((p) => !(!!p.es_cancelado && !p.es_resultado_oficial));
      const isUpcomingRound = nonCancelled.length > 0 && nonCancelled.every((p) => (
        !!p.es_programado || !/^\d+\s*[-:]\s*\d+/.test(String(p.resultado || '').trim())
      ));
      const partidos = isUpcomingRound ? allPartidos : allPartidos.slice(0, 10);
      const logos = await Promise.all(partidos.map((p) => Promise.all([
        loadLogo(p.local_logo_path),
        loadLogo(p.visitante_logo_path)
      ])));

      const seasonLabel = extractCurrentLangText(tr.season || '', currentLang).toLowerCase();
      const rawTemp = String(hubData.comp_temporada || '').trim();
      const seasonDisplay = rawTemp.replace(/^(\d{2})\/(\d{2})$/, '20$1-$2');
      const season = rawTemp ? (seasonLabel ? seasonLabel + ' ' : '') + (isUpcomingRound ? seasonDisplay : rawTemp) : '';
      const compText = (extractCurrentLangText(hubData.comp_name_base || '', currentLang) || '').trim()
        || extractCurrentLangText(hubData.comp_name || '', currentLang);
      const roundText = extractCurrentLangText(roundData.jornada_label || roundData.jornada_nombre || '', currentLang).trim();
      const slugBase = (hubData.comp_slug || 'competition') + '_' + String(roundData.jornada_id_raw || 'round');

      if (isUpcomingRound) {
        const nextMatches = partidos.map((p, i) => {
          const isCancelledNoResult = !!p.es_cancelado && !p.es_resultado_oficial;
          return {
            homeName: extractCurrentLangText(p.local_lang || '', currentLang),
            awayName: extractCurrentLangText(p.visitante_lang || '', currentLang),
            date: p.fecha || '',
            time: p.hora || '',
            stadium: extractCurrentLangText(p.lugar_lang || '', currentLang),
            cancelledLabel: isCancelledNoResult ? extractCurrentLangText(tr.match_cancelled || '', currentLang) : '',
            homeImg: logos[i][0],
            awayImg: logos[i][1]
          };
        });
        const nextTitle = resolveTr(tr.next_round_title, defaultNextByLang[currentLang] || 'Next round').toUpperCase();
        const chunks = snapshotChunkMatches(nextMatches, 6);
        for (let ci = 0; ci < chunks.length; ci++) {
          drawNextRoundSnapshot(ctx, W, H, {
            title: nextTitle,
            comp: compText,
            round: roundText,
            season: season,
            lang: currentLang,
            footer: '@zfudbalmk',
            theme: hubData.next_theme || null,
            part: chunks.length > 1 ? (ci + 1) + '/' + chunks.length : '',
            matches: chunks[ci]
          });
          const blob = await new Promise((resolve) => canvas.toBlob(resolve, 'image/png'));
          const url = URL.createObjectURL(blob);
          const a = document.createElement('a');
          a.href = url;
          a.download = slugBase + '_proxima' + (chunks.length > 1 ? '_' + (ci + 1) : '') + '.png';
          document.body.appendChild(a);
          a.click();
          document.body.removeChild(a);
          setTimeout(() => URL.revokeObjectURL(url), 2000);
        }
      } else {
        const matches = partidos.map((p, i) => {
          const toGroup = (list) => (list || []).map((g) => ({ player: g.nombre, minute: g.minuto, is_autogol: g.is_autogol }));
          const isCancelledNoResult = !!p.es_cancelado && !p.es_resultado_oficial;
          const isScheduledMatch = !!p.es_programado;
          const rawResultado = String(p.resultado || '').trim();
          const scoreText = isCancelledNoResult
            ? extractCurrentLangText(tr.match_cancelled || '', currentLang)
            : (isScheduledMatch ? (/\d/.test(rawResultado) ? rawResultado : '-') : rawResultado.replace(/\s*-\s*/g, ':'));
          return {
            homeName: extractCurrentLangText(p.local_lang || '', currentLang),
            awayName: extractCurrentLangText(p.visitante_lang || '', currentLang),
            scoreText: scoreText,
            homeScorers: (isCancelledNoResult || isScheduledMatch) ? [] : buildScorerGroups(toGroup(p.goles_local), (h) => extractCurrentLangText(h, currentLang), ogLabel),
            awayScorers: (isCancelledNoResult || isScheduledMatch) ? [] : buildScorerGroups(toGroup(p.goles_visitante), (h) => extractCurrentLangText(h, currentLang), ogLabel),
            homeImg: logos[i][0],
            awayImg: logos[i][1]
          };
        });

        const titleText = resolveTr(tr.results_title, defaultResultsByLang[currentLang] || 'Results').toUpperCase();
        const chunks = snapshotChunkMatches(matches, 6);

        for (let ci = 0; ci < chunks.length; ci++) {
          drawRoundSnapshot(ctx, W, H, {
            title: titleText,
            comp: compText,
            round: roundText,
            season: season,
            footer: '@zfudbalmk',
            theme: hubData.theme || null,
            part: chunks.length > 1 ? (ci + 1) + '/' + chunks.length : '',
            matches: chunks[ci]
          });
          const blob = await new Promise((resolve) => canvas.toBlob(resolve, 'image/png'));
          const url = URL.createObjectURL(blob);
          const a = document.createElement('a');
          a.href = url;
          a.download = slugBase + (chunks.length > 1 ? '_' + (ci + 1) : '') + '.png';
          document.body.appendChild(a);
          a.click();
          document.body.removeChild(a);
          setTimeout(() => URL.revokeObjectURL(url), 2000);
        }
      }

      if (shareBtn) {
        shareBtn.disabled = false;
        shareBtn.innerHTML = shareBtn.dataset.originalHtml || '';
      }

    } catch(e) {
      console.error('Snapshot generation failed:', e);
      if (shareBtn) {
        shareBtn.disabled = false;
        shareBtn.innerHTML = shareBtn.dataset.originalHtml || '';
      }
    }
  }


// ========================================================================
// 9:16 STORY SNAPSHOTS: PLAYER PROFILE, PLAYER COMPARISON & CLUB H2H
// Editorial white + soft grey palette with Macedonian crimson (#c2281b) accents
// so red full-bleed cards stay exclusive to match/round results.
// ========================================================================

function drawStoryShell(ctx, W, H, title, subtitle, theme) {
    var t = theme || {};
    var OUTER = t.outer || '#e6e9ee';
    var INNER = t.inner || '#ffffff';
    var ACCENT = t.accent || '#c2281b';
    var TEXT = t.text || '#181c22';
    var MUTED = t.muted || '#5b6472';
    var PANEL = t.panel || '#f3f5f7';
    var BORDER = t.border || '#dde2e8';

    ctx.fillStyle = OUTER;
    ctx.fillRect(0, 0, W, H);

    var card = { x: 42, y: 129, w: 996, h: 1663, r: 42 };
    ctx.fillStyle = INNER;
    roundRect(ctx, card.x, card.y, card.w, card.h, card.r);
    ctx.fill();
    ctx.strokeStyle = BORDER;
    ctx.lineWidth = 2;
    ctx.stroke();

    snapshotText(ctx, title || '', W / 2, 220, card.w - 100, 70, '600', ACCENT, 'center', 'middle', -0.02);
    if (subtitle) {
      snapshotText(ctx, subtitle, W / 2, 292, card.w - 120, 32, '600', MUTED, 'center', 'middle', -0.01);
    }

    snapshotText(ctx, '@zfudbalmk', W / 2, 1757, card.w - 200, 28, '600', ACCENT, 'center', 'middle', -0.02);
    return { card: card, OUTER: OUTER, INNER: INNER, ACCENT: ACCENT, TEXT: TEXT, MUTED: MUTED, PANEL: PANEL, BORDER: BORDER };
}

function drawStoryCrestTile(ctx, img, cx, cy, size, radius, borderColor) {
    ctx.fillStyle = '#ffffff';
    roundRect(ctx, cx - size / 2, cy - size / 2, size, size, radius);
    ctx.fill();
    ctx.strokeStyle = borderColor || '#dde2e8';
    ctx.lineWidth = 2;
    ctx.stroke();
    if (img) {
      var box = size - 20;
      var ratio = Math.min(box / img.width, box / img.height);
      var dw = img.width * ratio;
      var dh = img.height * ratio;
      ctx.drawImage(img, cx - dw / 2, cy - dh / 2, dw, dh);
    }
}

function drawStoryPanel(ctx, x, y, w, h, r, fill, border) {
    ctx.fillStyle = fill;
    roundRect(ctx, x, y, w, h, r);
    ctx.fill();
    if (border) {
      ctx.strokeStyle = border;
      ctx.lineWidth = 1.5;
      ctx.stroke();
    }
}

function drawPlayerStorySnapshot(ctx, W, H, data) {
    var shell = drawStoryShell(ctx, W, H, data.playerName || data.title, data.subtitle, data.theme);
    var card = shell.card;
    var ACCENT = shell.ACCENT;
    var TEXT = shell.TEXT;
    var MUTED = shell.MUTED;
    var PANEL = shell.PANEL;
    var BORDER = shell.BORDER;

    // Main club crest tile
    var crestY = 440;
    drawStoryCrestTile(ctx, data.mainLogoImg, W / 2, crestY, 184, 32, BORDER);

    var metaY = 574;
    if (data.clubName) {
      snapshotText(ctx, data.clubName, W / 2, metaY, card.w - 140, 40, '600', TEXT, 'center', 'middle', -0.02);
      metaY += 50;
    }

    if (data.dobLine) {
      snapshotText(ctx, data.dobLine, W / 2, metaY, card.w - 140, 30, '400', MUTED, 'center', 'middle', 0);
      metaY += 42;
    }

    // Subtle divider
    var divY = Math.max(664, metaY + 14);
    ctx.fillStyle = BORDER;
    ctx.fillRect(card.x + 86, divY, card.w - 172, 2);

    // 2x3 KPI grid
    var kpis = data.kpis || [];
    var gridX = card.x + 64;
    var gridW = card.w - 128;
    var cols = 2;
    var gapX = 24;
    var gapY = 24;
    var boxW = (gridW - gapX) / cols;
    var boxH = 196;
    var startY = divY + 42;

    for (var i = 0; i < Math.min(6, kpis.length); i++) {
      var col = i % cols;
      var row = Math.floor(i / cols);
      var bx = gridX + col * (boxW + gapX);
      var by = startY + row * (boxH + gapY);

      drawStoryPanel(ctx, bx, by, boxW, boxH, 26, PANEL, BORDER);

      var valColor = kpis[i].accent ? ACCENT : TEXT;
      snapshotText(ctx, String(kpis[i].value), bx + boxW / 2, by + 82, boxW - 40, 74, '600', valColor, 'center', 'middle', -0.02);
      snapshotText(ctx, String(kpis[i].label || '').toUpperCase(), bx + boxW / 2, by + 148, boxW - 36, 25, '600', MUTED, 'center', 'middle', 0.01);
    }

    // Current season banner (if active)
    var nextY = startY + 3 * (boxH + gapY) + 18;
    if (data.currentSeasonLine) {
      drawStoryPanel(ctx, gridX, nextY, gridW, 84, 22, '#fdf2f2', '#f1c4c2');
      snapshotText(ctx, data.currentSeasonLine, W / 2, nextY + 42, gridW - 48, 30, '600', ACCENT, 'center', 'middle', -0.01);
      nextY += 116;
    }

    // Career crests strip (if 2+ clubs)
    var eraLogos = (data.eraLogos || []).filter(Boolean);
    if (eraLogos.length >= 2) {
      var tileS = 84;
      var tileGap = 20;
      var totalW = eraLogos.length * tileS + (eraLogos.length - 1) * tileGap;
      var sx = (W - totalW) / 2 + tileS / 2;
      var cy = Math.min(1632, Math.max(nextY + 46, 1590));
      for (var ei = 0; ei < eraLogos.length; ei++) {
        drawStoryCrestTile(ctx, eraLogos[ei], sx + ei * (tileS + tileGap), cy, tileS, 18, BORDER);
      }
    }
}

function drawPlayerSeasonStorySnapshot(ctx, W, H, data) {
    var shell = drawStoryShell(ctx, W, H, data.playerName || data.title, data.subtitle, data.theme);
    var card = shell.card;
    var ACCENT = shell.ACCENT;
    var TEXT = shell.TEXT;
    var MUTED = shell.MUTED;
    var PANEL = shell.PANEL;
    var BORDER = shell.BORDER;

    // Season badge pill (e.g. TEMPORADA 26/27)
    var pillY = data.subtitle ? 344 : 306;
    var pillW = 360;
    var pillH = 52;
    drawStoryPanel(ctx, W / 2 - pillW / 2, pillY - pillH / 2, pillW, pillH, 26, '#fdf2f2', '#f1c4c2');
    snapshotText(ctx, String(data.seasonBadge || '').toUpperCase(), W / 2, pillY, pillW - 36, 26, '600', ACCENT, 'center', 'middle', 0.02);

    // Season club crest(s)
    var logos = (data.clubLogos || []).filter(Boolean);
    var crestY = 482;
    if (logos.length <= 1) {
      drawStoryCrestTile(ctx, logos[0] || null, W / 2, crestY, 160, 28, BORDER);
    } else {
      var tileS = logos.length >= 4 ? 108 : 128;
      var tileGap = 20;
      var totW = logos.length * tileS + (logos.length - 1) * tileGap;
      var sx = (W - totW) / 2 + tileS / 2;
      for (var li = 0; li < logos.length; li++) {
        drawStoryCrestTile(ctx, logos[li], sx + li * (tileS + tileGap), crestY, tileS, 24, BORDER);
      }
    }

    var clubY = 598;
    if (data.clubLine) {
      snapshotText(ctx, data.clubLine, W / 2, clubY, card.w - 140, 36, '600', TEXT, 'center', 'middle', -0.02);
    }

    // Subtle divider
    var divY = 640;
    ctx.fillStyle = BORDER;
    ctx.fillRect(card.x + 86, divY, card.w - 172, 2);

    // 2x3 Season KPI grid
    var kpis = data.kpis || [];
    var gridX = card.x + 64;
    var gridW = card.w - 128;
    var cols = 2;
    var gapX = 24;
    var gapY = 20;
    var boxW = (gridW - gapX) / cols;
    var boxH = 172;
    var startY = divY + 32;

    for (var i = 0; i < Math.min(6, kpis.length); i++) {
      var col = i % cols;
      var row = Math.floor(i / cols);
      var bx = gridX + col * (boxW + gapX);
      var by = startY + row * (boxH + gapY);

      drawStoryPanel(ctx, bx, by, boxW, boxH, 24, PANEL, BORDER);

      var valColor = kpis[i].accent ? ACCENT : TEXT;
      snapshotText(ctx, String(kpis[i].value), bx + boxW / 2, by + 72, boxW - 40, 68, '600', valColor, 'center', 'middle', -0.02);
      snapshotText(ctx, String(kpis[i].label || '').toUpperCase(), bx + boxW / 2, by + 130, boxW - 36, 23, '600', MUTED, 'center', 'middle', 0.01);
    }

    // Competition breakdown list for this season (1-4 rows)
    var comps = (data.comps || []).slice(0, 4);
    if (comps.length > 0) {
      var bandTop = startY + 3 * (boxH + gapY) + 26; // ~1254
      var bandBottom = 1696;
      var rowH = 92;
      var rowGap = 16;
      var blockH = comps.length * rowH + (comps.length - 1) * rowGap;
      var ry = bandTop + Math.max(0, Math.floor((bandBottom - bandTop - blockH) / 2));

      for (var ci = 0; ci < comps.length; ci++) {
        var c = comps[ci];
        drawStoryPanel(ctx, gridX, ry, gridW, rowH, 20, PANEL, BORDER);
        var hasRightClub = Boolean(c.clubTag);
        var nameMaxW = hasRightClub ? gridW - 300 : gridW - 56;
        snapshotText(ctx, c.name || '', gridX + 28, ry + 32, nameMaxW, 27, '600', TEXT, 'left', 'middle', -0.01);
        if (hasRightClub) {
          snapshotText(ctx, c.clubTag, gridX + gridW - 28, ry + 32, 240, 22, '600', MUTED, 'right', 'middle', -0.01);
        }
        snapshotText(ctx, c.statsLine || '', gridX + 28, ry + 66, gridW - 56, 24, '400', MUTED, 'left', 'middle', 0);
        ry += rowH + rowGap;
      }
    }
}

function drawPlayerCompareStorySnapshot(ctx, W, H, data) {
    var shell = drawStoryShell(ctx, W, H, data.title, data.subtitle, data.theme);
    var card = shell.card;
    var ACCENT = shell.ACCENT;
    var TEXT = shell.TEXT;
    var MUTED = shell.MUTED;
    var PANEL = shell.PANEL;
    var BORDER = shell.BORDER;

    var leftCx = 286;
    var rightCx = 794;
    var crestY = 442;
    drawStoryCrestTile(ctx, data.logoA, leftCx, crestY, 156, 28, BORDER);
    drawStoryCrestTile(ctx, data.logoB, rightCx, crestY, 156, 28, BORDER);
    snapshotText(ctx, 'VS', W / 2, crestY, 140, 52, '600', ACCENT, 'center', 'middle', -0.02);

    snapshotTextTight(ctx, data.nameA || '', leftCx, 566, 430, 42, '600', TEXT, 'center', 'middle', -0.02, -0.095);
    snapshotTextTight(ctx, data.nameB || '', rightCx, 566, 430, 42, '600', TEXT, 'center', 'middle', -0.02, -0.095);

    if (data.posA) snapshotText(ctx, data.posA, leftCx, 612, 200, 25, '600', ACCENT, 'center', 'middle', 0);
    if (data.posB) snapshotText(ctx, data.posB, rightCx, 612, 200, 25, '600', ACCENT, 'center', 'middle', 0);

    // Subtle divider
    ctx.fillStyle = BORDER;
    ctx.fillRect(card.x + 60, 644, card.w - 120, 2);

    // Stat comparison rows
    var rows = data.rows || [];
    var padX = card.x + 60;
    var rowW = card.w - 120;
    var y = 690;
    var rowStep = rows.length > 6 ? 116 : 130;

    for (var i = 0; i < rows.length; i++) {
      var r = rows[i];
      var aWin = !r.neutral && (r.lowerBetter ? r.numA < r.numB : r.numA > r.numB);
      var bWin = !r.neutral && (r.lowerBetter ? r.numB < r.numA : r.numB > r.numA);

      snapshotText(ctx, String(r.valA), padX, y, 220, 44, '600', aWin ? ACCENT : TEXT, 'left', 'middle', -0.02);
      snapshotText(ctx, String(r.label || '').toUpperCase(), W / 2, y, 420, 25, '600', MUTED, 'center', 'middle', 0.01);
      snapshotText(ctx, String(r.valB), padX + rowW, y, 220, 44, '600', bWin ? ACCENT : TEXT, 'right', 'middle', -0.02);

      var barY = y + 34;
      var barH = 14;
      var halfW = (rowW - 14) / 2;
      var tot = (Number(r.numA) || 0) + (Number(r.numB) || 0);
      var pctA = tot > 0 ? Math.min(1, (Number(r.numA) || 0) / tot) : 0;
      var pctB = tot > 0 ? Math.min(1, (Number(r.numB) || 0) / tot) : 0;

      // Left bar (grows right-to-left from center)
      ctx.fillStyle = '#e5e7eb';
      roundRect(ctx, padX, barY, halfW, barH, 7);
      ctx.fill();
      if (pctA > 0) {
        var fillA = Math.max(14, halfW * pctA);
        ctx.fillStyle = aWin ? ACCENT : '#94a3b8';
        roundRect(ctx, padX + halfW - fillA, barY, fillA, barH, 7);
        ctx.fill();
      }

      // Right bar (grows left-to-right from center)
      var rightBarX = padX + halfW + 14;
      ctx.fillStyle = '#e5e7eb';
      roundRect(ctx, rightBarX, barY, halfW, barH, 7);
      ctx.fill();
      if (pctB > 0) {
        var fillB = Math.max(14, halfW * pctB);
        ctx.fillStyle = bWin ? ACCENT : '#94a3b8';
        roundRect(ctx, rightBarX, barY, fillB, barH, 7);
        ctx.fill();
      }
      y += rowStep;
    }

    // H2H summary block at bottom
    if (data.h2hTitle && (data.h2hPrimary || data.h2hSecondary)) {
      var boxY = Math.max(y + 12, 1492);
      var boxH = data.h2hSecondary ? 174 : 134;
      drawStoryPanel(ctx, padX, boxY, rowW, boxH, 26, PANEL, BORDER);

      snapshotText(ctx, data.h2hTitle.toUpperCase(), W / 2, boxY + 38, rowW - 60, 25, '600', ACCENT, 'center', 'middle', 0.01);
      if (data.h2hPrimary) {
        snapshotText(ctx, data.h2hPrimary, W / 2, boxY + 90, rowW - 60, 38, '600', TEXT, 'center', 'middle', -0.02);
      }
      if (data.h2hSecondary) {
        snapshotText(ctx, data.h2hSecondary, W / 2, boxY + 138, rowW - 60, 28, '400', MUTED, 'center', 'middle', 0);
      }
    }
}

function drawClubH2HStorySnapshot(ctx, W, H, data) {
    var shell = drawStoryShell(ctx, W, H, data.title, data.subtitle, data.theme);
    var card = shell.card;
    var ACCENT = shell.ACCENT;
    var TEXT = shell.TEXT;
    var MUTED = shell.MUTED;
    var PANEL = shell.PANEL;
    var BORDER = shell.BORDER;

    var leftCx = 286;
    var rightCx = 794;
    var crestY = 472;
    drawStoryCrestTile(ctx, data.logoA, leftCx, crestY, 190, 34, BORDER);
    drawStoryCrestTile(ctx, data.logoB, rightCx, crestY, 190, 34, BORDER);
    snapshotText(ctx, String(data.totalPlayed || 0), W / 2, crestY - 12, 180, 66, '600', ACCENT, 'center', 'middle', -0.02);
    snapshotText(ctx, String(data.matchesLabel || '').toUpperCase(), W / 2, crestY + 40, 200, 24, '600', MUTED, 'center', 'middle', 0.01);

    snapshotTextTight(ctx, data.nameA || '', leftCx, 610, 430, 42, '600', TEXT, 'center', 'middle', -0.02, -0.095);
    snapshotTextTight(ctx, data.nameB || '', rightCx, 610, 430, 42, '600', TEXT, 'center', 'middle', -0.02, -0.095);

    // Big W / D / L summary strip
    var padX = card.x + 60;
    var rowW = card.w - 120;
    var wdlY = 676;
    var wdlH = 192;
    drawStoryPanel(ctx, padX, wdlY, rowW, wdlH, 28, PANEL, BORDER);

    var colW = rowW / 3;
    var wdlItems = [
      { val: data.w, lbl: data.lblWins, color: ACCENT },
      { val: data.d, lbl: data.lblDraws, color: TEXT },
      { val: data.l, lbl: data.lblLosses, color: ACCENT }
    ];
    for (var wi = 0; wi < 3; wi++) {
      var cx = padX + colW * wi + colW / 2;
      snapshotText(ctx, String(wdlItems[wi].val), cx, wdlY + 72, colW - 24, 78, '600', wdlItems[wi].color, 'center', 'middle', -0.02);
      snapshotText(ctx, String(wdlItems[wi].lbl || '').toUpperCase(), cx, wdlY + 130, colW - 24, 24, '600', MUTED, 'center', 'middle', 0.01);
    }

    // Tug bar inside WDL card
    var tot = Math.max(1, (data.w || 0) + (data.d || 0) + (data.l || 0));
    var tugX = padX + 34;
    var tugW = rowW - 68;
    var tugY = wdlY + 162;
    var tugH = 12;
    var wW = tugW * ((data.w || 0) / tot);
    var dW = tugW * ((data.d || 0) / tot);
    var lW = tugW - wW - dW;
    ctx.save();
    roundRect(ctx, tugX, tugY, tugW, tugH, 6);
    ctx.clip();
    if (wW > 0) { ctx.fillStyle = '#15803d'; ctx.fillRect(tugX, tugY, wW, tugH); }
    if (dW > 0) { ctx.fillStyle = '#94a3b8'; ctx.fillRect(tugX + wW, tugY, dW, tugH); }
    if (lW > 0) { ctx.fillStyle = ACCENT; ctx.fillRect(tugX + wW + dW, tugY, lW, tugH); }
    ctx.restore();

    // 2x2 KPI metrics
    var kpiY = 898;
    var kGap = 20;
    var kW = (rowW - kGap) / 2;
    var kH = 132;
    var kpis = data.kpis || [];
    for (var ki = 0; ki < Math.min(4, kpis.length); ki++) {
      var kc = ki % 2;
      var kr = Math.floor(ki / 2);
      var kx = padX + kc * (kW + kGap);
      var ky = kpiY + kr * (kH + kGap);
      drawStoryPanel(ctx, kx, ky, kW, kH, 22, PANEL, BORDER);
      snapshotText(ctx, String(kpis[ki].value || '-'), kx + kW / 2, ky + 54, kW - 32, 46, '600', TEXT, 'center', 'middle', -0.02);
      snapshotText(ctx, String(kpis[ki].label || '').toUpperCase(), kx + kW / 2, ky + 98, kW - 32, 22, '600', MUTED, 'center', 'middle', 0.01);
    }

    // Recent meetings (last 5)
    var recent = (data.recentMatches || []).slice(0, 5);
    if (recent.length > 0) {
      var listY = 1218;
      snapshotText(ctx, String(data.recentTitle || '').toUpperCase(), W / 2, listY, rowW, 28, '600', ACCENT, 'center', 'middle', 0.01);
      var ry = listY + 42;
      for (var ri = 0; ri < recent.length; ri++) {
        var rm = recent[ri];
        drawStoryPanel(ctx, padX, ry, rowW, 74, 18, PANEL, BORDER);
        snapshotText(ctx, rm.date || '', padX + 24, ry + 37, 150, 24, '400', MUTED, 'left', 'middle', 0);
        snapshotText(ctx, rm.home || '', W / 2 - 72, ry + 37, 250, 26, '600', TEXT, 'right', 'middle', -0.02);
        snapshotText(ctx, rm.score || '', W / 2, ry + 37, 124, 30, '600', ACCENT, 'center', 'middle', -0.02);
        snapshotText(ctx, rm.away || '', W / 2 + 72, ry + 37, 250, 26, '600', TEXT, 'left', 'middle', -0.02);
        ry += 86;
      }
    }
}

async function sharePlayerStorySnapshot() {
    const dataEl = document.getElementById('player-snapshot-data');
    if (!dataEl) return;
    const snap = JSON.parse(dataEl.textContent);
    const btn = document.getElementById('player-story-btn');
    const lang = _snapLang();
    if (btn) {
      _setShareBtnLoading(btn, '');
    }
    try {
      await ensureRubikFont();
      const W = 1080, H = 1920;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');
      const pick = (obj, fb) => (obj && (obj[lang] || obj.mk || obj.en)) || fb || '';
      const tr = snap.translations || {};

      const mainLogoImg = snap.club_logo_url ? await loadRankingSnapshotLogo(snap.club_logo_url) : null;
      const eraUrls = (snap.era_logo_urls || []).slice(0, 6);
      const eraLogos = eraUrls.length >= 2 ? await Promise.all(eraUrls.map((u) => loadRankingSnapshotLogo(u))) : [];

      const playerName = pick(snap.names, snap.id);
      const clubName = pick(snap.club_names, '');
      const posName = pick(snap.position, '');
      const fmtSp = (n) => {
        const v = Math.round(Number(n) || 0);
        return Math.abs(v) >= 10000 ? String(v).replace(/\B(?=(\d{3})+(?!\d))/g, ' ') : String(v);
      };

      let dobLine = '';
      if (snap.dob_iso && /^\d{4}-\d{2}-\d{2}$/.test(snap.dob_iso)) {
        const [dy, dm, dd] = snap.dob_iso.split('-').map(Number);
        let age = null;
        try {
          const parts = new Intl.DateTimeFormat('en-CA', {
            timeZone: 'Europe/Skopje',
            year: 'numeric',
            month: '2-digit',
            day: '2-digit'
          }).formatToParts(new Date());
          const mp = {};
          parts.forEach((p) => { mp[p.type] = Number(p.value); });
          age = mp.year - dy - ((mp.month < dm || (mp.month === dm && mp.day < dd)) ? 1 : 0);
        } catch (_e) {
          const now = new Date();
          age = now.getFullYear() - dy - ((now.getMonth() + 1 < dm || (now.getMonth() + 1 === dm && now.getDate() < dd)) ? 1 : 0);
        }
        const dmy = `${String(dd).padStart(2, '0')}.${String(dm).padStart(2, '0')}.${dy}`;
        const yLbl = pick(tr.years_old, 'years old').toLowerCase();
        dobLine = (age !== null && age >= 16) ? `${dmy}  ·  ${age} ${yLbl}` : dmy;
      }

      const kpis = snap.use_gk
        ? [
            { value: snap.apps, label: pick(tr.apps, 'Matches'), accent: false },
            { value: snap.starts, label: pick(tr.starts, 'Starts'), accent: false },
            { value: snap.gk_cs, label: pick(tr.clean_sheets, 'Clean sheets'), accent: true },
            { value: snap.gk_ga, label: pick(tr.goals_conceded, 'Conceded'), accent: false },
            { value: fmtSp(snap.minutes), label: pick(tr.minutes, 'Minutes'), accent: false },
            { value: `${snap.yellows} / ${snap.reds}`, label: pick(tr.cards, 'Cards'), accent: false }
          ]
        : [
            { value: snap.apps, label: pick(tr.apps, 'Matches'), accent: false },
            { value: snap.starts, label: pick(tr.starts, 'Starts'), accent: false },
            { value: snap.goals, label: pick(tr.goals, 'Goals'), accent: true },
            { value: fmtSp(snap.minutes), label: pick(tr.minutes, 'Minutes'), accent: false },
            { value: snap.apps > 0 && snap.minutes > 0 ? ((snap.goals / snap.minutes) * 90).toFixed(2) : '0.00', label: pick(tr.goals90, 'Goals / 90'), accent: true },
            { value: `${snap.yellows} / ${snap.reds}`, label: pick(tr.cards, 'Cards'), accent: false }
          ];

      let curLine = '';
      if (snap.cur_season && snap.cur_apps > 0) {
        const appsWord = (snap.cur_apps === 1 ? pick(tr.apps_sg, 'match') : pick(tr.apps_pl, 'matches')).toLowerCase();
        const mainStat = snap.use_gk
          ? `${snap.cur_cs} ${(snap.cur_cs === 1 ? pick(tr.cs_sg, 'clean sheet') : pick(tr.cs_pl, 'clean sheets')).toLowerCase()}`
          : `${snap.cur_goals} ${(snap.cur_goals === 1 ? pick(tr.goals_sg, 'goal') : pick(tr.goals_pl, 'goals')).toLowerCase()}`;
        const minWord = pick(tr.min_unit, 'min').toLowerCase();
        curLine = `${snap.cur_season}:  ${snap.cur_apps} ${appsWord}  ·  ${mainStat}  ·  ${fmtSp(snap.cur_minutes)} ${minWord}`;
      }

      drawPlayerStorySnapshot(ctx, W, H, {
        title: playerName,
        subtitle: posName,
        playerName: playerName,
        clubName: clubName,
        dobLine: dobLine,
        mainLogoImg: mainLogoImg,
        eraLogos: eraLogos,
        kpis: kpis,
        currentSeasonLine: curLine,
        theme: null
      });
      await deliverSnapshotCanvas(canvas, `${snap.id || 'player'}_story_${lang}.png`, playerName);
    } catch (e) {
      console.error('Player story snapshot failed:', e);
    } finally {
      if (btn && btn.dataset.originalHtml) {
        btn.innerHTML = btn.dataset.originalHtml;
        btn.disabled = false;
      }
    }
}

async function sharePlayerSeasonSnapshot(seasonKey, btn) {
    const dataEl = document.getElementById('player-snapshot-data');
    if (!dataEl || !seasonKey) return;
    const snap = JSON.parse(dataEl.textContent);
    const sData = snap.seasons && snap.seasons[seasonKey];
    if (!sData) return;
    const lang = _snapLang();
    if (btn) {
      _setShareBtnLoading(btn, '');
    }
    try {
      await ensureRubikFont();
      const W = 1080, H = 1920;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');
      const pick = (obj, fb) => (obj && (obj[lang] || obj.mk || obj.en)) || fb || '';
      const tr = snap.translations || {};

      const clubs = sData.clubs || [];
      const clubLogos = await Promise.all(
        clubs.map((c) => (c.logo ? loadRankingSnapshotLogo(c.logo) : Promise.resolve(null)))
      );

      const playerName = pick(snap.names, snap.id);
      const posName = pick(snap.position, '');
      const seasonLbl = pick(tr.season, 'Season');
      const seasonBadge = `${seasonLbl} ${sData.season || seasonKey}`;
      const clubLine = clubs.map((c) => pick(c.names, '')).filter(Boolean).join(' / ');
      const fmtSp = (n) => {
        const v = Math.round(Number(n) || 0);
        return Math.abs(v) >= 10000 ? String(v).replace(/\B(?=(\d{3})+(?!\d))/g, ' ') : String(v);
      };

      const kpis = sData.use_gk
        ? [
            { value: sData.apps, label: pick(tr.apps, 'Matches'), accent: false },
            { value: sData.starts, label: pick(tr.starts, 'Starts'), accent: false },
            { value: sData.gk_cs, label: pick(tr.clean_sheets, 'Clean sheets'), accent: true },
            { value: sData.gk_ga, label: pick(tr.goals_conceded, 'Conceded'), accent: false },
            { value: fmtSp(sData.minutes), label: pick(tr.minutes, 'Minutes'), accent: false },
            { value: `${sData.yellows} / ${sData.reds}`, label: pick(tr.cards, 'Cards'), accent: false }
          ]
        : [
            { value: sData.apps, label: pick(tr.apps, 'Matches'), accent: false },
            { value: sData.starts, label: pick(tr.starts, 'Starts'), accent: false },
            { value: sData.goals, label: pick(tr.goals, 'Goals'), accent: true },
            { value: fmtSp(sData.minutes), label: pick(tr.minutes, 'Minutes'), accent: false },
            { value: sData.apps > 0 && sData.minutes > 0 ? ((sData.goals / sData.minutes) * 90).toFixed(2) : '0.00', label: pick(tr.goals90, 'Goals / 90'), accent: true },
            { value: `${sData.yellows} / ${sData.reds}`, label: pick(tr.cards, 'Cards'), accent: false }
          ];

      const multiClub = clubs.length > 1;
      const minWord = pick(tr.min_unit, 'min').toLowerCase();
      const comps = (sData.comps || []).map((c) => {
        const appsW = (c.played === 1 ? pick(tr.apps_sg, 'match') : pick(tr.apps_pl, 'matches')).toLowerCase();
        const midMetric = (sData.use_gk && c.gk_cs !== null && c.gk_cs !== undefined)
          ? `${c.gk_cs} ${(c.gk_cs === 1 ? pick(tr.cs_sg, 'clean sheet') : pick(tr.cs_pl, 'clean sheets')).toLowerCase()}`
          : `${c.goals} ${(c.goals === 1 ? pick(tr.goals_sg, 'goal') : pick(tr.goals_pl, 'goals')).toLowerCase()}`;
        return {
          name: pick(c.names, ''),
          clubTag: multiClub ? pick(c.club, '') : '',
          statsLine: `${c.played} ${appsW}  ·  ${midMetric}  ·  ${fmtSp(c.minutes)} ${minWord}`
        };
      });

      drawPlayerSeasonStorySnapshot(ctx, W, H, {
        title: playerName,
        subtitle: posName,
        playerName: playerName,
        seasonBadge: seasonBadge,
        clubLine: clubLine,
        clubLogos: clubLogos,
        kpis: kpis,
        comps: comps,
        theme: null
      });
      const safeSeason = String(seasonKey).replace(/[^a-zA-Z0-9]+/g, '-');
      await deliverSnapshotCanvas(canvas, `${snap.id || 'player'}_${safeSeason}_${lang}.png`, `${playerName} (${seasonKey})`);
    } catch (e) {
      console.error('Player season snapshot failed:', e);
    } finally {
      if (btn && btn.dataset.originalHtml) {
        btn.innerHTML = btn.dataset.originalHtml;
        btn.disabled = false;
      }
    }
}

async function sharePlayerCompareStorySnapshot(payload) {
    if (!payload) return;
    const lang = _snapLang();
    try {
      await ensureRubikFont();
      const W = 1080, H = 1920;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');
      const [logoA, logoB] = await Promise.all([
        payload.logoUrlA ? loadRankingSnapshotLogo(payload.logoUrlA) : Promise.resolve(null),
        payload.logoUrlB ? loadRankingSnapshotLogo(payload.logoUrlB) : Promise.resolve(null)
      ]);
      drawPlayerCompareStorySnapshot(ctx, W, H, {
        title: (payload.title || 'COMPARISON').toUpperCase(),
        subtitle: payload.subtitle || '',
        nameA: payload.nameA,
        nameB: payload.nameB,
        posA: payload.posA || '',
        posB: payload.posB || '',
        logoA: logoA,
        logoB: logoB,
        rows: payload.rows || [],
        h2hTitle: payload.h2hTitle || '',
        h2hPrimary: payload.h2hPrimary || '',
        h2hSecondary: payload.h2hSecondary || '',
        theme: null
      });
      await deliverSnapshotCanvas(
        canvas,
        `cmp_${payload.idA || 'a'}_vs_${payload.idB || 'b'}_${lang}.png`,
        `${payload.nameA} vs ${payload.nameB}`
      );
    } catch (e) {
      console.error('Compare story snapshot failed:', e);
    }
}

async function shareClubH2HStorySnapshot(payload) {
    if (!payload) return;
    const lang = _snapLang();
    try {
      await ensureRubikFont();
      const W = 1080, H = 1920;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');
      const [logoA, logoB] = await Promise.all([
        payload.logoUrlA ? loadRankingSnapshotLogo(payload.logoUrlA) : Promise.resolve(null),
        payload.logoUrlB ? loadRankingSnapshotLogo(payload.logoUrlB) : Promise.resolve(null)
      ]);
      drawClubH2HStorySnapshot(ctx, W, H, {
        title: (payload.title || 'HEAD TO HEAD').toUpperCase(),
        subtitle: payload.subtitle || '',
        nameA: payload.nameA,
        nameB: payload.nameB,
        logoA: logoA,
        logoB: logoB,
        totalPlayed: payload.totalPlayed,
        matchesLabel: payload.matchesLabel,
        w: payload.w,
        d: payload.d,
        l: payload.l,
        lblWins: payload.lblWins,
        lblDraws: payload.lblDraws,
        lblLosses: payload.lblLosses,
        kpis: payload.kpis || [],
        recentTitle: payload.recentTitle || '',
        recentMatches: payload.recentMatches || [],
        theme: null
      });
      await deliverSnapshotCanvas(
        canvas,
        `h2h_${payload.slugA || 'club'}_vs_${payload.slugB || 'rival'}_${lang}.png`,
        `${payload.nameA} vs ${payload.nameB}`
      );
    } catch (e) {
      console.error('Club H2H story snapshot failed:', e);
    }
}

function drawMatchPreviewStorySnapshot(ctx, W, H, data) {
    var shell = drawStoryShell(ctx, W, H, data.title || 'MATCH PREVIEW', data.subtitle || '', data.theme);
    var card = shell.card;
    var ACCENT = shell.ACCENT;
    var TEXT = shell.TEXT;
    var MUTED = shell.MUTED;
    var PANEL = shell.PANEL;
    var BORDER = shell.BORDER;

    // Date & time pill + stadium
    var metaY = 362;
    if (data.dateLine) {
      var pillW = 540;
      var pillH = 56;
      drawStoryPanel(ctx, W / 2 - pillW / 2, metaY - pillH / 2, pillW, pillH, 28, '#fdf2f2', '#f1c4c2');
      snapshotText(ctx, data.dateLine, W / 2, metaY, pillW - 44, 30, '600', ACCENT, 'center', 'middle', 0);
      metaY += 56;
    }
    if (data.stadium) {
      snapshotText(ctx, data.stadium, W / 2, metaY, card.w - 140, 27, '400', MUTED, 'center', 'middle', 0);
      metaY += 36;
    }

    // Center crests + VS + tight club names
    var crestY = Math.max(540, metaY + 96);
    var homeCx = 296;
    var awayCx = 784;
    drawStoryCrestTile(ctx, data.logoHome, homeCx, crestY, 206, 36, BORDER);
    drawStoryCrestTile(ctx, data.logoAway, awayCx, crestY, 206, 36, BORDER);
    snapshotText(ctx, 'VS', W / 2, crestY, 130, 56, '600', ACCENT, 'center', 'middle', -0.02);

    var nameY = crestY + 148;
    snapshotTextTight(ctx, data.homeName || '', homeCx, nameY, 410, 40, '600', TEXT, 'center', 'middle', -0.02, -0.075);
    snapshotTextTight(ctx, data.awayName || '', awayCx, nameY, 410, 40, '600', TEXT, 'center', 'middle', -0.02, -0.075);

    var divY = nameY + 48;
    ctx.fillStyle = BORDER;
    ctx.fillRect(card.x + 68, divY, card.w - 136, 2);

    // Standings + Last-5 Form (2 side-by-side panels)
    var gridX = card.x + 64;
    var gridW = card.w - 128;
    var colGap = 24;
    var colW = (gridW - colGap) / 2;
    var formY = divY + 34;
    var formH = 228;

    var drawFormPanel = function (bx, teamData) {
      drawStoryPanel(ctx, bx, formY, colW, formH, 24, PANEL, BORDER);
      var rankStr = (teamData.pos !== null && teamData.pos !== undefined)
        ? ('#' + teamData.pos + '  \u00b7  ' + teamData.pts + ' ' + (data.ptsLabel || 'pts'))
        : '\u2014';
      snapshotText(ctx, rankStr, bx + colW / 2, formY + 56, colW - 36, 34, '600', TEXT, 'center', 'middle', -0.01);
      snapshotText(ctx, String(data.formLabel || 'LAST 5').toUpperCase(), bx + colW / 2, formY + 106, colW - 36, 21, '600', MUTED, 'center', 'middle', 0.02);

      var formArr = teamData.form || [];
      if (formArr.length > 0) {
        var chipS = 48;
        var chipG = 12;
        var totW = formArr.length * chipS + (formArr.length - 1) * chipG;
        var sx = bx + (colW - totW) / 2;
        var cy = formY + 162;
        for (var fi = 0; fi < formArr.length; fi++) {
          var fc = formArr[fi];
          var bg = fc === 'W' ? '#15803d' : (fc === 'L' ? '#dc2626' : '#64748b');
          var lbl = fc === 'W' ? (data.formW || 'W') : (fc === 'L' ? (data.formL || 'L') : (data.formD || 'D'));
          ctx.fillStyle = bg;
          roundRect(ctx, sx + fi * (chipS + chipG), cy - chipS / 2, chipS, chipS, 12);
          ctx.fill();
          snapshotText(ctx, lbl, sx + fi * (chipS + chipG) + chipS / 2, cy + 1, chipS - 8, 23, '600', '#ffffff', 'center', 'middle', 0);
        }
      } else {
        snapshotText(ctx, '\u2014', bx + colW / 2, formY + 162, colW - 40, 28, '400', MUTED, 'center', 'middle', 0);
      }
    };
    drawFormPanel(gridX, data.home);
    drawFormPanel(gridX + colW + colGap, data.away);

    // H2H Panel
    var h2hY = formY + formH + 26;
    var h2hH = 278;
    drawStoryPanel(ctx, gridX, h2hY, gridW, h2hH, 24, PANEL, BORDER);
    var h2h = data.h2h || { total: 0, home_wins: 0, draws: 0, away_wins: 0 };
    var h2hTitle = String(data.h2hTitle || 'HEAD TO HEAD').toUpperCase() + (h2h.total > 0 ? ' (' + h2h.total + ')' : '');
    snapshotText(ctx, h2hTitle, W / 2, h2hY + 46, gridW - 60, 24, '600', MUTED, 'center', 'middle', 0.02);

    if (h2h.total > 0) {
      var trioY = h2hY + 124;
      var triCols = [gridX + gridW * 0.2, W / 2, gridX + gridW * 0.8];
      snapshotText(ctx, String(h2h.home_wins), triCols[0], trioY, 220, 68, '600', ACCENT, 'center', 'middle', -0.02);
      snapshotText(ctx, String(h2h.draws), triCols[1], trioY, 220, 68, '600', MUTED, 'center', 'middle', -0.02);
      snapshotText(ctx, String(h2h.away_wins), triCols[2], trioY, 220, 68, '600', TEXT, 'center', 'middle', -0.02);

      snapshotTextTight(ctx, data.homeName || '', triCols[0], trioY + 56, 260, 23, '600', TEXT, 'center', 'middle', -0.01, -0.05);
      snapshotText(ctx, data.h2hDrawsLabel || 'Draws', triCols[1], trioY + 56, 220, 23, '600', MUTED, 'center', 'middle', 0);
      snapshotTextTight(ctx, data.awayName || '', triCols[2], trioY + 56, 260, 23, '600', TEXT, 'center', 'middle', -0.01, -0.05);

      // Horizontal tug bar
      var barX = gridX + 44;
      var barW = gridW - 88;
      var barY = h2hY + 224;
      var barH = 18;
      ctx.save();
      roundRect(ctx, barX, barY, barW, barH, 9);
      ctx.clip();
      var wHome = barW * (h2h.home_wins / h2h.total);
      var wDraw = barW * (h2h.draws / h2h.total);
      var wAway = barW - wHome - wDraw;
      if (wHome > 0) { ctx.fillStyle = ACCENT; ctx.fillRect(barX, barY, wHome, barH); }
      if (wDraw > 0) { ctx.fillStyle = '#94a3b8'; ctx.fillRect(barX + wHome, barY, wDraw, barH); }
      if (wAway > 0) { ctx.fillStyle = '#334155'; ctx.fillRect(barX + wHome + wDraw, barY, wAway, barH); }
      ctx.restore();
    } else {
      snapshotText(ctx, data.h2hFirstLabel || 'First recorded meeting', W / 2, h2hY + 156, gridW - 80, 30, '400', MUTED, 'center', 'middle', 0);
    }

    // Top Scorers preview panel (if at least one team has a top scorer)
    if ((data.home && data.home.topScorer) || (data.away && data.away.topScorer)) {
      var scY = h2hY + h2hH + 26;
      var scH = 192;
      drawStoryPanel(ctx, gridX, scY, gridW, scH, 24, PANEL, BORDER);
      snapshotText(ctx, String(data.scorersTitle || 'TOP SCORERS').toUpperCase(), W / 2, scY + 42, gridW - 60, 22, '600', MUTED, 'center', 'middle', 0.02);

      var drawTopSc = function (cx, sc) {
        if (!sc) {
          snapshotText(ctx, '\u2014', cx, scY + 118, colW - 40, 30, '400', MUTED, 'center', 'middle', 0);
          return;
        }
        snapshotTextTight(ctx, sc.name, cx, scY + 98, colW - 36, 30, '600', TEXT, 'center', 'middle', -0.01, -0.055);
        snapshotText(ctx, sc.goals + ' ' + (data.goalsShort || 'g.'), cx, scY + 144, colW - 40, 28, '600', ACCENT, 'center', 'middle', 0);
      };
      drawTopSc(gridX + colW / 2, data.home && data.home.topScorer);
      ctx.fillStyle = BORDER;
      ctx.fillRect(W / 2 - 1, scY + 72, 2, scH - 96);
      drawTopSc(gridX + colW + colGap + colW / 2, data.away && data.away.topScorer);
    }
}

async function shareMatchPreviewSnapshot() {
    const dataEl = document.getElementById('match-preview-snapshot-data');
    if (!dataEl) return;
    const snap = JSON.parse(dataEl.textContent);
    const btn = document.getElementById('mp-preview-share-btn');
    const lang = _snapLang();
    const tr = snap.translations || {};
    const pick = (obj, fb) => (obj && (obj[lang] || obj.mk || obj.en)) || fb || '';
    if (btn) {
      _setShareBtnLoading(btn, extractCurrentLangText(tr.share_label || '', lang));
    }
    try {
      await ensureRubikFont();
      const W = 1080, H = 1920;
      const canvas = document.createElement('canvas');
      canvas.width = W; canvas.height = H;
      const ctx = canvas.getContext('2d');

      const [logoHome, logoAway] = await Promise.all([
        snap.home && snap.home.logo ? loadRankingSnapshotLogo(snap.home.logo) : Promise.resolve(null),
        snap.away && snap.away.logo ? loadRankingSnapshotLogo(snap.away.logo) : Promise.resolve(null)
      ]);
      const compText = (extractCurrentLangText(snap.comp_name_base || '', lang) || '').trim()
        || extractCurrentLangText(snap.comp_name || '', lang);
      const roundText = extractCurrentLangText(snap.round_label || '', lang).trim();
      const dateParts = [];
      if (snap.date) dateParts.push(formatMatchDate(snap.date));
      if (snap.time) dateParts.push(snap.time);

      const mapTopSc = (sc) => sc ? { name: extractCurrentLangText(sc.name || '', lang).trim(), goals: sc.goals } : null;
      const homeName = extractCurrentLangText((snap.home && snap.home.name) || '', lang).trim();
      const awayName = extractCurrentLangText((snap.away && snap.away.name) || '', lang).trim();

      drawMatchPreviewStorySnapshot(ctx, W, H, {
        title: pick(tr.title, 'MATCH PREVIEW').toUpperCase(),
        subtitle: [compText, roundText].filter(Boolean).join(' | '),
        dateLine: dateParts.join('  \u00b7  '),
        stadium: cleanSnapshotStadium(extractCurrentLangText(snap.stadium || '', lang)),
        homeName: homeName,
        awayName: awayName,
        logoHome: logoHome,
        logoAway: logoAway,
        home: {
          pos: snap.home && snap.home.pos,
          pts: snap.home && snap.home.pts,
          form: (snap.home && snap.home.form) || [],
          topScorer: mapTopSc(snap.home && snap.home.top_scorer)
        },
        away: {
          pos: snap.away && snap.away.pos,
          pts: snap.away && snap.away.pts,
          form: (snap.away && snap.away.form) || [],
          topScorer: mapTopSc(snap.away && snap.away.top_scorer)
        },
        h2h: snap.h2h || { total: 0, home_wins: 0, draws: 0, away_wins: 0 },
        ptsLabel: pick(tr.pts, 'pts'),
        formLabel: pick(tr.form, 'Last 5'),
        formW: pick(tr.form_w, 'W'),
        formD: pick(tr.form_d, 'D'),
        formL: pick(tr.form_l, 'L'),
        h2hTitle: pick(tr.h2h_title, 'Head to Head'),
        h2hDrawsLabel: pick(tr.h2h_draws, 'Draws'),
        h2hFirstLabel: pick(tr.h2h_first, 'First recorded meeting'),
        scorersTitle: pick(tr.scorers, 'Top scorers'),
        goalsShort: pick(tr.goals_short, 'g.'),
        theme: null
      });
      const slugH = (snap.home && snap.home.slug) || 'home';
      const slugA = (snap.away && snap.away.slug) || 'away';
      await deliverSnapshotCanvas(canvas, `preview_${slugH}_vs_${slugA}_${lang}.png`, `${homeName} vs ${awayName}`);
    } catch (e) {
      console.error('Match preview snapshot failed:', e);
    } finally {
      if (btn && btn.dataset.originalHtml) {
        btn.innerHTML = btn.dataset.originalHtml;
        btn.disabled = false;
      }
    }
}

window.zfSnapshots = {
  shareMatchSnapshot,
  shareMatchPreviewSnapshot,
  shareRoundSnapshot,
  shareScorersSnapshot,
  shareGoalkeepersSnapshot,
  shareStandingsSnapshot,
  sharePlayerStorySnapshot,
  sharePlayerSeasonSnapshot,
  sharePlayerCompareStorySnapshot,
  shareClubH2HStorySnapshot,
};
