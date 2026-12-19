function askForPermission() {
    if (Notification.permission !== "granted") {
        Notification.requestPermission();
    }
}

function cleanupBody(body) {
        var div = document.createElement("div");
        div.innerHTML = body;
        return div.innerText || div.textContent || div.text;
}

function notifyMe(n_title, n_icon, n_body) {
    askForPermission();
    var notification = new Notification(n_title, {
      icon: n_icon,
      body: cleanupBody(n_body),
    });

    notification.addEventListener('click', function () {
        window.focus();
        this.close();
    });

    window.setTimeout(function() {notification.close();}, 600000);
}

function pad(num, size) {
    'use strict';
    var s = num+"";
    while (s.length < size) s = "0" + s;
    return s;
}

function formatSeconds(s) {
    'use strict';
    var seconds = s % 60;
    var minutes = (s / 60) >> 0;
    var hours = (minutes / 60) >> 0;
    minutes %= 60;

    return pad(hours, 2) + ':' + pad(minutes, 2) + ':' + pad(seconds, 2);
}

    var countdownState = {};
    var clrState = {};

    function startIntervalUpdate(iconbase, admin) {
        if (!countdownState.interval)
            countdownState.interval = setInterval(function() { intervalUpdateContestTimes(iconbase, admin); }, 1000);
    }

    function updateContestState(e) {
        var now = Date.now();
        if (e.startTime > now) {
            e.state = "before";
            e.flipMs = e.startTime - now;
        } else if (e.endTime > now) {
            e.state = "running";
            e.flipMs = e.endTime - now;
        } else {
            e.state = "finished";
            e.flipMs = null;
        }
    }

    function updateContestTimes(e, iconbase, admin) {
        e.norm = Date.now();
        e.startTime = new Date(e.norm + e.startTimeDelta);
        e.endTime = new Date(e.norm + e.endTimeDelta);

        e.prevState = countdownState.contest ? countdownState.contest.state : null;
        countdownState.contest = e;

        intervalUpdateContestTimes(iconbase, admin);
    }

    function intervalUpdateContestTimes(iconbase, admin) {
        updateContestState(countdownState.contest);
        if (countdownState.contest.prevState != countdownState.contest.state) {
            var notify = null;
            switch (countdownState.contest.state) {
                case "before":
                    $("#contest-timer").show();
                    $("#contest-ended").hide();
                    $("#contest-starting-in").show();
                    $("#contest-ending-in").hide();
                    startIntervalUpdate(iconbase, admin);
                    break;
                case "running":
                    notify = qfMsg('contestStarted', 'Соревнование началось');
                    $("#contest-timer").show();
                    $("#contest-ended").hide();
                    $("#contest-starting-in").hide();
                    $("#contest-ending-in").show();
                    startIntervalUpdate(iconbase, admin);
                    break;
                case "finished":
                    notify = qfMsg('contestFinished', 'Соревнование закончилось');
                    $("#contest-timer").hide();
                    $("#contest-ended").show();
                    $("#contest-starting-in").hide();
                    $("#contest-ending-in").hide();
                    if (countdownState.interval) {
                        clearInterval(countdownState.interval);
                        countdownState.interval = null;
                    }
            }
            if (countdownState.contest.prevState && notify && !countdownState.quiet) {
                notifyMe(countdownState.contest.name, iconbase, notify);
            }
            if (countdownState.contest.prevState == "before" && countdownState.contest.state == "running" && !admin) {
                location.reload();
            }
        }

        if (countdownState.contest.flipMs) {
            $("#contest-timer-counter").text(formatSeconds((countdownState.contest.flipMs /  1000) >> 0));
        }
        countdownState.contest.prevState = countdownState.contest.state;
    }

// The state-changing POSTs below carry no CSRF token: the application's CSRF filter lets a request with
// "X-Requested-With: XMLHttpRequest" through (MyApplicationLoader.csrfConfig), which a cross-site form cannot
// send. jQuery adds it to same-origin requests; it is set explicitly so it never depends on that.
if (typeof $ !== 'undefined' && $.ajaxSetup) {
    $.ajaxSetup({headers: {'X-Requested-With': 'XMLHttpRequest'}});
}

function qfMsg(key, fallback) {
    return (typeof window !== 'undefined' && window.qfMessages && window.qfMessages[key]) || fallback;
}

function qfFmt(key, fallback, arg) {
    return qfMsg(key, fallback).replace('{0}', String(arg));
}

function btn(target, btnid) {
    var b = $('#' + btnid);
    b.html('...');
    return $.post(target).done(function() { b.html('<span class="caret"></span>'); }).fail(function() { b.html('!'); });
}

function btnDelete(target, btnid, rowid) {
    return btn(target, btnid).done(function() {$('#' + rowid).remove(); });
}

function rejudgePost(target, btnid) {
    if (!window.confirm(qfFmt('rejudgeConfirm', 'Перепроверить попытку {0}?', btnid))) {
        return;
    }
    $('#result-' + btnid).html('...');
    return btn(target, 'rejudge-' + btnid);
}


function setConnectedBadge(state) {
    var conn = $('#connected1');
    if (state) {
        conn.removeClass("badge-error");
        conn.text("+");
    } else {
        conn.addClass("badge-error");
        conn.text(qfMsg('noConnection', 'Нет связи'));
    }
}

function listenV2(path, setup, state) {
    var source = new EventSource(path);
    var reconnect = function() {
        source.close();
        window.setTimeout(function() { listenV2(path, setup, state); }, 1000);
    };

    var pingState = {};
    var clearPingState = function() {
        if (pingState && pingState.tm) {
            clearTimeout(pingState.tm);
            pingState.tm = null;
        }
    };

    var resetPingState = function() {
        clearPingState();
        pingState.tm = setTimeout(function() { reconnect(); }, 60000);
    };

    source.onopen = function() {
        if (state) {
            state(true);
        }
        resetPingState();
    };

    source.addEventListener('ping', function(ev) {
        resetPingState();
    });

    source.onerror = function(ev) {
        state(false);
        console.log("Error: " + ev);
        clearPingState();
        if (source.readyState == 2) {
            reconnect();
        }
    };

    var addJsonListener = function(name, handler) {
        source.addEventListener(name, function(ev) {
            var p = JSON.parse(ev.data);
            resetPingState();
            handler(p);
        });
    };

    setup(addJsonListener);

    return source;
}

function isStaleWaiting(curState, nextState) {
    return curState === 'finished' && nextState === 'waiting';
}

function listenOnEvents(path, iconbase, ackMessagePath) {
    var setup = function(add) {
        // Server-rendered rows (not stored): the finished attempt's row.
        add('submitRows', function(obj) {
            obj.rows.forEach(function(row) {
                var old = $('#result-' + row.id).closest('tr');
                if (old.length) {
                    var curState = old.find('#result-' + row.id).attr('data-state');
                    var $tmp = $('<tbody>').html(row.html);
                    var nextState = $tmp.find('#result-' + row.id).attr('data-state');
                    if (isStaleWaiting(curState, nextState)) { return; }
                    old.replaceWith(row.html);
                } else {
                    $('#submits > tbody').prepend(row.html);
                }
            });
        });

        // The popup event (stored until acked). Also keeps the verdict cell right if the rows did not come.
        add('submit', function(obj) {
            // The status page fed by the live monitor (listenOnStatus) takes care of its rows.
            if (window.statusLive) { return; }
            var nextState = (obj.result && obj.result.state) || '';
            var tr = $('#result-' + obj.submitId);
            if (tr.length) {
                if (!isStaleWaiting(tr.attr('data-state'), nextState)) {
                    tr.toggleClass('success', !!obj.result.success);
                    if (nextState) { tr.attr('data-state', nextState); }
                    var href = tr.closest('tr').find('th a').attr('href');
                    if (href) {
                        tr.empty().append($('<a>').attr('href', href).text(obj.result.message));
                    } else {
                        tr.text(obj.result.message);
                    }
                }
            } else {
                var $td = $('<td>').attr('id', 'result-' + obj.submitId);
                if (obj.result && obj.result.success) { $td.addClass('success'); }
                if (nextState) { $td.attr('data-state', nextState); }
                $td.append($('<a>').attr('href', '/submit/' + obj.submitId).text((obj.result && obj.result.message) || ''));
                $('#submits > tbody').prepend($('<tr>').append($('<th scope="row">').text(obj.submitId)).append($td));
            }

            if (ackMessagePath) {
                if (obj.msgid) {
                    setTimeout(function() {
                    var exists = sessionStorage.getItem(obj.msgid);
                    if (!exists) {
                        var icon = iconbase + 'error-icon.gif';
                        if (obj.result.success) {
                            icon = iconbase + 'baloons/baloon-' + obj.problem.toLowerCase() + '.png';
                        }
                        notifyMe(qfFmt('notifyProblem', 'Задача {0}', obj.problem), icon, obj.result.message);
                        sessionStorage.setItem(obj.msgid, "true");
                    }
                    $.post(ackMessagePath, {'msgid': obj.msgid});
                    }, Math.random() * 3000);
                }
            }
        });

        add('clarificationAnswered', function(obj) {
            if (ackMessagePath) {
                if (obj.msgid) {
                    setTimeout(function() {
                        var exists = sessionStorage.getItem(obj.msgid);
                        if (!exists) {
                          notifyMe(qfFmt('notifyQuestionAnswered', 'Получен ответ на ваш вопрос по задаче {0}', obj.problem), iconbase + 'icpc_logo.png', obj.text);
                          sessionStorage.setItem(obj.msgid, "true");
                        }
                        $.post(ackMessagePath, {'msgid': obj.msgid});
                    }, Math.random() * 3000);
                }
            }
        });

        add('clarificationState', function(obj) {
            var clrp = $("#clrPending");
            if (obj.unseen) {
                clrp.show();
            } else {
                clrp.hide();
            }
        });

        add('clarificationPosted', function(obj) {
            setTimeout(function() {
                var exists = sessionStorage.getItem(obj.text);
                if (!exists) {
                    var clrp = $("#clrPending");
                    clrp.text("!");
                    clrp.show();
                    var msg = obj.problem
                        ? qfFmt('notifyClarificationForProblem', 'Новое уточнение по задаче {0}', obj.problem)
                        : qfMsg('notifyClarification', 'Новое уточнение');
                    notifyMe(msg, iconbase + 'icpc_logo.png', obj.text);
                    sessionStorage.setItem(obj.text, "true");
                }
            }, Math.random() * 3000);

        });


        add('contest', function(obj) {
            updateContestTimes(obj, iconbase);
        });
    };

    return listenV2(path, setup, setConnectedBadge);
}

// The admin status page, fed by the live monitor. A row that is on the page is replaced where it stands (the verdict
// arrives, the statistics fill in). A submit that is not on the page is held back, never put in: the table does not
// move under the cursor. A bar above it counts them and a click puts them in.
//   canRejudge: the viewer sees the rejudge buttons; newest: this is the first page; teamFilter: team id, 0 for all.
function listenOnStatus(path, canRejudge, newest, teamFilter) {
    var held = {};
    var down = false;
    var bar = $('#newSubmits');
    var rowOf = function(obj) {
        var tr = $($.parseHTML($.trim(canRejudge ? obj.rw : obj.ro)));
        if (teamFilter) { tr.find('a.team-link').replaceWith(function() { return $(this).text(); }); }
        return tr;
    };
    var shownIds = function() {
        return $('#submits > tbody > tr').map(function() { return parseInt(this.id.replace('result-row-', ''), 10); }).get();
    };
    // On the first page everything above its oldest row belongs to it; whatever is older is on another page.
    var belongsHere = function(id) {
        var ids = shownIds();
        return ids.length === 0 || id > Math.min.apply(null, ids);
    };
    // Puts a row among the shown ones, newest first, where its id says.
    var insertRow = function(id, tr) {
        var after = $('#submits > tbody > tr').filter(function() {
            return parseInt(this.id.replace('result-row-', ''), 10) < id;
        }).first();
        if (after.length) { after.before(tr); } else { $('#submits > tbody').append(tr); }
    };
    var showBar = function() {
        var n = Object.keys(held).length;
        if (down) {
            bar.text(qfMsg('statusReconnected', 'Связь прерывалась, возможны пропущенные попытки. Обновите страницу.'));
        } else if (n) {
            bar.text(qfFmt('statusNewSubmits', 'Новых попыток: {0}. Показать', n));
        } else {
            bar.hide();
            return;
        }
        bar.show();
    };
    bar.on('click', function() {
        if (down) { window.location.reload(); return; }
        Object.keys(held).map(Number).forEach(function(id) { insertRow(id, held[id]); });
        held = {};
        showBar();
    });

    var setup = function(add) {
        add('ready', function() {
            // A drop in between may have lost rows; the first connection is not one.
            if (down) { showBar(); }
        });
        add('statusRow', function(obj) {
            if (teamFilter && obj.team !== teamFilter) { return; }
            var nextRow = rowOf(obj);
            var nextState = nextRow.find('#result-' + obj.id).attr('data-state');
            var on = $('#result-row-' + obj.id);
            if (on.length) {
                if (!isStaleWaiting(on.find('#result-' + obj.id).attr('data-state'), nextState)) {
                    on.replaceWith(nextRow);
                }
            } else if (held[obj.id]) {
                if (!isStaleWaiting(held[obj.id].find('#result-' + obj.id).attr('data-state'), nextState)) {
                    held[obj.id] = nextRow;
                }
            } else if (newest && belongsHere(obj.id)) {
                held[obj.id] = nextRow;
                showBar();
            }
        });
    };

    var opened = false;
    return listenV2(path, setup, function(state) {
        if (state) {
            // Opened again after a drop: events were missed.
            if (opened && down) { showBar(); }
            opened = true;
        } else if (opened) {
            down = true;
        }
    });
}

function listenOnContester(path, table) {
    var labels = {
        teamMonitor: qfMsg('contesterTeamMonitor', 'Монитор участников'),
        teamFeed: qfMsg('contesterTeamFeed', 'Участники'),
        adminMonitor: qfMsg('contesterAdminMonitor', 'Монитор жюри'),
        adminFeed: qfMsg('contesterAdminFeed', 'События жюри'),
        statusRows: qfMsg('contesterStatusRows', 'Статус попыток')
    };
    var names = {};
    $('#contester-names span').each(function() { names[$(this).data('id')] = $(this).text(); });
    var t = $(table);
    var cell = function(tag, text) { return $('<' + tag + '/>').text(text); };
    var setup = function(add) {
        add('counts', function(obj) {
            var head = $('<tr/>').append(cell('th', qfMsg('contesterContest', 'Тур')));
            obj.kinds.forEach(function(k) { head.append(cell('th', labels[k] || k)); });
            var total = obj.kinds.map(function() { return 0; });
            var body = [];
            Object.keys(obj.contests).sort(function(a, b) { return a - b; }).forEach(function(cid) {
                var row = $('<tr/>').append(cell('td', names[cid] ? cid + ' - ' + names[cid] : cid));
                obj.contests[cid].forEach(function(n, i) {
                    total[i] += n;
                    row.append(cell('td', n || '').addClass(n ? '' : 'text-muted'));
                });
                body.push(row);
            });
            var foot = $('<tr/>').append(cell('th', qfMsg('contesterTotal', 'Итого')));
            total.forEach(function(n) { foot.append(cell('th', n)); });
            t.find('thead').empty().append(head);
            t.find('tbody').empty().append(body);
            t.find('tfoot').empty().append(foot);
        });
    };
    return listenV2(path, setup, function(ok) {
        var badge = $('#contester-state');
        badge.toggleClass('badge-error', !ok).text(ok ? '+' : qfMsg('noConnection', 'Нет связи'));
    });
}

function listenOnAdmin(path, iconbase) {
    var setup = function(add) {
        add('clarificationRequestState', function(obj) {
            var clrp = $("#clrPending");
            clrp.text(obj.pending);
            if (obj.pending) {
                clrp.show();
                if (obj.newRequest) {
                    var title = qfMsg('notifyNewQuestion', 'Новый вопрос жюри');
                    notifyMe(title, iconbase + 'icpc_logo.png', title);
                }
            } else {
                clrp.hide();
            }
        });

        add('contest', function(obj) {
            updateContestTimes(obj, iconbase, true);
        });
    };

    return listenV2(path, setup, setConnectedBadge);
}
// Live monitor (points). The markup must match app/views/livetable.scala.html exactly (contract documented
// there, pinned by test/resources/live/livetable.html; check with `node test/js/livetable-check.js`).
function liveEsc(s) {
    return String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')
        .replace(/"/g, '&quot;').replace(/'/g, '&#x27;');
}

// A place is a number, or null (shown empty) for a team that is not rated.
function liveRankText(place) {
    return (place === null || place === undefined) ? '' : String(place);
}

// One problem cell, <td> included. c: {b: best as text (absent: none), n: attempts, f: full, p: in flight}.
function liveCellHtml(c) {
    c = c || {n: 0, f: false, p: 0};
    var hasBest = c.b !== undefined && c.b !== null;
    var finished = (c.n || 0) - (c.p || 0);
    var pts = hasBest ? liveEsc(c.b) : (finished > 0 ? '0' : '');
    var cls = 'text-center points-cell' + (c.f ? ' full-score' : '');
    var h = pts;
    if (c.p > 0) h += (pts ? '<br/>' : '') + '<span class="text-warning">?' + c.p + '</span>';
    return '<td class="' + cls + '">' + h + '</td>';
}

// What colour a cell flashes when it changes, from its new markup: in flight, positive points, or 0/empty.
function liveCellKind(html) {
    if (html.indexOf('text-warning') >= 0) return 'pend';
    var m = html.match(/>([^<]*)/);
    var num = m ? parseFloat(m[1]) : NaN;
    if (!isNaN(num) && num > 0) return 'ok';
    return 'fail';
}

// Which parts of a replaced row flash (see flashstyle.scala.html): the cells whose markup changed, and the whole
// row when it moved or its place changed. oldCells/newCells are the outerHTML of the problem cells, in order.
function liveFlashPlan(oldCells, newCells, moved) {
    return {
        row: !!moved,
        cells: newCells.map(function(h, i) { return h !== oldCells[i] ? liveCellKind(h) : null; })
    };
}

function liveCellsOf(tr) {
    return tr.children('td.points-cell').map(function() { return this.outerHTML; }).get();
}

// Adds the flash classes to a row that replaced an old one, and takes them off when the animation is over.
function liveFlash(tr, oldCells, moved) {
    var tds = tr.children('td.points-cell');
    var plan = liveFlashPlan(oldCells, liveCellsOf(tr), moved);
    var classes = [];
    if (plan.row) { tr.addClass('flash-move'); classes.push('flash-move'); }
    tds.each(function(i) {
        if (plan.cells[i]) { $(this).addClass('flash-' + plan.cells[i]); classes.push('flash-' + plan.cells[i]); }
    });
    if (classes.length) {
        setTimeout(function() {
            tr.removeClass('flash-move');
            tds.removeClass('flash-ok flash-pend flash-fail');
        }, 2600);
    }
}

function liveRowHtml(problems, row, currentTeamId, labels) {
    var cls = row.disqualified ? ' class="danger"' : ((currentTeamId > 0 && row.team === currentTeamId) ? ' class="info"' : '');
    var dq = (labels && labels.dq) || 'ДСК';
    var dqTitle = (labels && labels.dqTitle) || '';
    var rank = row.disqualified
        ? '<span class="label label-danger" title="' + liveEsc(dqTitle) + '">' + liveEsc(dq) + '</span>'
        : liveEsc(liveRankText(row.place));
    var teamHtml = (labels && labels.teamSubmitsUrl)
        ? '<a href="' + liveEsc(labels.teamSubmitsUrl) + '?team=' + encodeURIComponent(row.number) + '">' + liveEsc(row.number) + '. ' + liveEsc(row.name) + '</a>'
        : liveEsc(row.name);
    var h = '<tr data-team="' + row.team + '"' + cls + '><th scope="row">' + rank + '</th>' +
        '<td>' + teamHtml + '<br/><small>' + liveEsc(row.school) + '</small></td>' +
        '<td class="text-center"><strong>' + liveEsc(row.total) + '</strong></td>';
    for (var i = 0; i < problems.length; i++) {
        h += liveCellHtml(row.cells ? row.cells[problems[i].id] : null);
    }
    return h + '</tr>';
}

function livePointsWithUnit(numStr, labels) {
    var s = String(numStr);
    var one = (labels && labels.pointsOne) || 'балл';
    var few = (labels && labels.pointsFew) || 'балла';
    var many = (labels && labels.pointsMany) || 'баллов';
    var hasFraction = s.indexOf('.') >= 0;
    if (labels && labels.lang === 'en') {
        return s + ' ' + (!hasFraction && parseInt(s, 10) === 1 ? one : many);
    }
    if (hasFraction) return s + ' ' + few;
    var n = Math.abs(parseInt(s, 10)) || 0;
    var m100 = n % 100, m10 = n % 10;
    var u = (m100 >= 11 && m100 <= 14) ? many : (m10 === 1 ? one : (m10 >= 2 && m10 <= 4 ? few : many));
    return s + ' ' + u;
}

function liveTableHtml(board, labels, currentTeamId) {
    var h = '<table class="table table-hover table-bordered table-responsive points-board"><thead><tr>' +
        '<th>' + liveEsc(labels.rank) + '</th><th>' + liveEsc(labels.team) + '</th>' +
        '<th style="text-align: center;">' + liveEsc(labels.total) + '</th>';
    for (var i = 0; i < board.problems.length; i++) {
        var p = board.problems[i];
        h += '<th style="text-align: center;" title="' + liveEsc(p.name) + '">' + liveEsc(p.id) +
            '<div style="font-size: 65%;">' + liveEsc(livePointsWithUnit(p.max, labels)) + '</div></th>';
    }
    h += '</tr></thead><tbody>\n';
    for (var j = 0; j < board.rows.length; j++) {
        h += liveRowHtml(board.problems, board.rows[j], currentTeamId, labels) + '\n';
    }
    return h + '</tbody></table>';
}

// Fills containerSelector from the live stream at eventsPath; currentTeamId (> 0) gets the `info` row.
function liveMonitor(eventsPath, containerSelector, currentTeamId) {
    var box = $(containerSelector);
    var labels = {
        rank: box.attr('data-label-rank') || '',
        team: box.attr('data-label-team') || '',
        total: box.attr('data-label-total') || '',
        dq: box.attr('data-label-dq') || 'ДСК',
        dqTitle: box.attr('data-label-dq-title') || '',
        lang: box.attr('data-lang') || '',
        pointsOne: box.attr('data-points-one') || '',
        pointsFew: box.attr('data-points-few') || '',
        pointsMany: box.attr('data-points-many') || '',
        teamSubmitsUrl: box.attr('data-team-submits-url') || ''
    };
    var problems = [];

    var body = function() { return box.find('tbody').first(); };

    var setup = function(add) {
        add('board', function(b) {
            problems = b.problems;
            box.html(liveTableHtml(b, labels, currentTeamId));
        });

        add('row', function(e) {
            var tbody = body();
            if (!tbody.length) return;
            var old = tbody.children('tr[data-team="' + e.team + '"]');
            var had = old.length > 0;
            var oldIndex = old.index();
            var oldRank = old.children('th').first().text();
            var oldCells = liveCellsOf(old);
            old.remove();
            var tr = $(liveRowHtml(problems, e.row, currentTeamId, labels));
            var rows = tbody.children('tr');
            if (e.pos < rows.length) {
                rows.eq(e.pos).before(tr);
            } else {
                tbody.append(tr);
            }
            rows = tbody.children('tr');
            if (had) liveFlash(tr, oldCells, oldIndex !== tr.index() || oldRank !== tr.children('th').first().text());
            for (var i = 0; i < e.ranks.length; i++) {
                if (!rows.eq(e.rankFrom + i).hasClass('danger')) {
                    rows.eq(e.rankFrom + i).children('th').first().text(liveRankText(e.ranks[i]));
                }
            }
        });
    };

    return listenV2(eventsPath, setup, setConnectedBadge);
}

// Wide-internet reachability telemetry (ES5 only; browser globals guarded so Node checks run cleanly).
function qfAppendCacheBust(url) {
    var sep = url.indexOf('?') >= 0 ? '&' : '?';
    return url + sep + '_=' + Date.now() + '_' + Math.floor(Math.random() * 1000000);
}

function qfProbeImage(target, timeoutMs, done) {
    if (typeof Image === 'undefined') {
        done(false);
        return;
    }
    var finished = false;
    var timer = null;
    var img = new Image();
    var finish = function(ok) {
        if (finished) return;
        finished = true;
        if (timer !== null && typeof clearTimeout !== 'undefined') {
            clearTimeout(timer);
            timer = null;
        }
        img.onload = null;
        img.onerror = null;
        if (!ok) {
            try { img.src = ''; } catch (e) {}
        }
        done(!!ok);
    };
    img.referrerPolicy = 'no-referrer';
    img.onload = function() {
        var w = img.naturalWidth || 0;
        var minW = (target && target.minWidth) || 1;
        var ok = w >= minW;
        if (ok && target && target.expectedWidth !== undefined && target.expectedWidth !== null) {
            ok = (w === target.expectedWidth);
        }
        finish(ok);
    };
    img.onerror = function() {
        finish(false);
    };
    if (typeof setTimeout !== 'undefined') {
        timer = setTimeout(function() {
            finish(false);
        }, timeoutMs);
    }
    var url = target.url;
    if (target.cacheBust !== false) {
        url = qfAppendCacheBust(url);
    }
    try {
        img.src = url;
    } catch (e) {
        finish(false);
    }
}

function qfProbeCors(target, timeoutMs, done) {
    if (typeof fetch === 'undefined') {
        done(false);
        return;
    }
    var finished = false;
    var timer = null;
    var controller = null;
    if (typeof AbortController !== 'undefined') {
        try { controller = new AbortController(); } catch (e) { controller = null; }
    }
    var finish = function(ok) {
        if (finished) return;
        finished = true;
        if (timer !== null && typeof clearTimeout !== 'undefined') {
            clearTimeout(timer);
            timer = null;
        }
        done(!!ok);
    };
    if (typeof setTimeout !== 'undefined') {
        timer = setTimeout(function() {
            if (controller) {
                try { controller.abort(); } catch (e) {}
            }
            finish(false);
        }, timeoutMs);
    }
    var url = target.url;
    if (target.cacheBust !== false) {
        url = qfAppendCacheBust(url);
    }
    var opts = {
        method: 'GET',
        mode: 'cors',
        cache: 'no-store',
        credentials: 'omit',
        referrerPolicy: 'no-referrer'
    };
    if (controller) {
        opts.signal = controller.signal;
    }
    try {
        fetch(url, opts).then(function(resp) {
            if (!resp || !resp.ok) {
                finish(false);
                return;
            }
            if (target.expectBody) {
                resp.text().then(function(txt) {
                    finish(typeof txt === 'string' && txt.indexOf(target.expectBody) >= 0);
                }, function() {
                    finish(false);
                });
            } else {
                finish(true);
            }
        }, function() {
            finish(false);
        });
    } catch (e) {
        finish(false);
    }
}

function qfShouldReportNetProbe(trigger, prevState, reachableSorted, nowMs, cfg) {
    if (trigger === 'post_submit') return true;
    if (!prevState || typeof prevState.reportedAt !== 'number') return true;
    var prevArr = prevState.reachable || [];
    var same = prevArr.length === reachableSorted.length;
    if (same) {
        for (var i = 0; i < prevArr.length; i++) {
            if (prevArr[i] !== reachableSorted[i]) {
                same = false;
                break;
            }
        }
    }
    if (!same) return true;
    var staleMs = ((cfg && cfg.submitStaleSec) || 60) * 1000;
    if (trigger === 'submit_page' && (nowMs - prevState.reportedAt >= staleMs)) return true;
    var heartbeatMs = ((cfg && cfg.heartbeatSec) || 900) * 1000;
    if (nowMs - prevState.reportedAt >= heartbeatMs) return true;
    return false;
}

function qfStartNetProbe(cfg) {
    if (!cfg || !cfg.targets || !cfg.targets.length || !cfg.postUrl) return;
    if (typeof window === 'undefined' || typeof document === 'undefined') return;

    var storageKey = 'qf_net_probe_state';
    var readState = function() {
        try {
            if (typeof sessionStorage === 'undefined') return null;
            var raw = sessionStorage.getItem(storageKey);
            return raw ? JSON.parse(raw) : null;
        } catch (e) {
            return null;
        }
    };
    var writeState = function(st) {
        try {
            if (typeof sessionStorage !== 'undefined') {
                sessionStorage.setItem(storageKey, JSON.stringify(st));
            }
        } catch (e) {}
    };

    var postReport = function(payload) {
        var body = JSON.stringify(payload);
        if (typeof fetch !== 'undefined') {
            try {
                fetch(cfg.postUrl, {
                    method: 'POST',
                    keepalive: true,
                    credentials: 'same-origin',
                    headers: {
                        'Content-Type': 'application/json',
                        'X-Requested-With': 'XMLHttpRequest'
                    },
                    body: body
                })['catch'](function() {});
                return;
            } catch (e) {}
        }
        if (typeof $ !== 'undefined' && $.ajax) {
            try {
                $.ajax({
                    url: cfg.postUrl,
                    type: 'POST',
                    contentType: 'application/json',
                    headers: {'X-Requested-With': 'XMLHttpRequest'},
                    data: body
                });
            } catch (e) {}
        }
    };

    var inFlight = false;
    var runProbe = function(trigger, submitId) {
        if (inFlight) return;
        if (trigger === 'periodic' && typeof document.hidden === 'boolean' && document.hidden) return;
        if (trigger === 'periodic' && typeof navigator !== 'undefined' && navigator.onLine === false) return;
        inFlight = true;

        var startedAt = Date.now();
        var timeoutMs = cfg.timeoutMs || 4000;
        var remaining = cfg.targets.length;
        var reachable = [];
        var blocked = [];

        var onOne = function(id, ok) {
            if (ok) reachable.push(id);
            else blocked.push(id);
            remaining--;
            if (remaining === 0) {
                inFlight = false;
                reachable.sort();
                blocked.sort();
                var nowMs = Date.now();
                var durationMs = Math.max(0, nowMs - startedAt);
                var prev = readState();
                if (qfShouldReportNetProbe(trigger, prev, reachable, nowMs, cfg)) {
                    var payload = {
                        reachable: reachable,
                        blocked: blocked,
                        trigger: trigger,
                        durationMs: durationMs
                    };
                    if (submitId !== undefined && submitId !== null) {
                        payload.submitId = submitId;
                    }
                    writeState({reportedAt: nowMs, reachable: reachable});
                    postReport(payload);
                }
            }
        };

        var launch = function(t) {
            var cb = function(ok) { onOne(t.id, ok); };
            try {
                if (t.kind === 'cors') qfProbeCors(t, timeoutMs, cb);
                else qfProbeImage(t, timeoutMs, cb);
            } catch (e) {
                onOne(t.id, false);
            }
        };

        for (var i = 0; i < cfg.targets.length; i++) {
            launch(cfg.targets[i]);
        }
    };

    if (cfg.submitId !== undefined && cfg.submitId !== null) {
        runProbe('post_submit', cfg.submitId);
    } else if (cfg.isSubmitPage) {
        runProbe('submit_page', null);
    } else {
        runProbe('init', null);
    }

    var intervalMs = (cfg.intervalSec || 240) * 1000;
    if (typeof setInterval !== 'undefined') {
        setInterval(function() { runProbe('periodic', null); }, intervalMs);
    }
    if (document.addEventListener) {
        document.addEventListener('visibilitychange', function() {
            if (!document.hidden) runProbe('visible', null);
        });
    }
    if (window.addEventListener) {
        window.addEventListener('online', function() {
            runProbe('online', null);
        });
    }
}
