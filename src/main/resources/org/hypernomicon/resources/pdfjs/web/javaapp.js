/*
 * Copyright 2017-2026 Jason Winning
 *
 * This file is new with Hypernomicon and is not part of PDF.js
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 */

// Glue between Hypernomicon's Java side (window.javaApp, injected by JxBrowser
// before page scripts run) and the stock pdf.js 6 viewer. Unlike the pdf.js
// 2.0.943 era, the viewer files themselves are unpatched: everything the old
// inline patches did is done here via the viewer's public objects and eventBus.
//
// Hit highlighting strategy (validated against pdf.js 6.3.289): Hypernomicon's
// Lucene-derived hit offsets are converted from Hypernomicon's extracted-text
// space to the find controller's raw page-content space, injected into
// PDFFindController's match arrays (sorted ascending; out-of-order entries are
// silently dropped by the highlighter), and rendered by pdf.js's native
// highlight machinery via the 'updatetextlayermatches' event. This gives exact
// sub-span highlights (better than the whole-text-div CSS approach the 2.0.943
// integration used).

'use strict';

// Opening a document on top of one that still has queued page work (render
// queue, text layers, annotation layers) makes every still-pending operation for
// the old document fail; one rapid supersession of a large PDF can log hundreds
// of rejections. They come in two shapes: operations holding the old document's
// destroyed worker transport reject with "Transport destroyed", and viewer
// internals that re-read their nulled document field die on null.getPage. Both
// are the expected byproduct of superseding a document mid-work (the promised
// work is moot), so swallow exactly those two and let every other rejection
// surface.

window.addEventListener('unhandledrejection', function(event) {
  const reason = event.reason,
        message = (reason && reason.message) ? reason.message : String(reason);

  if ((message === 'Transport destroyed') ||
      (message === "Cannot read properties of null (reading 'getPage')"))
    event.preventDefault();
});

let listenersRegistered = false;

// Counts openPdfFile dispatches, so a per-open listener that outlives its open
// (see openPdfFile) can recognize that it has been superseded.
let openSeq = 0;

// Stored hit data for all pages, keyed by 1-based page number:
// { "1": [[s,e],...], "3": [[s,e],...] } with offsets in Hypernomicon's
// extracted-text space (column-aware spacing, dehyphenation, collapsed
// whitespace); see extractor.js for the algorithm that defines that space.
let pendingHits = null;

// Per-page converted matches in find-controller space, built asynchronously by
// applyAllHits: convertedMatches[pageNdx] = { starts: [...], lens: [...] }.
let convertedMatches = null;

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

// Hide viewer chrome Hypernomicon doesn't want (see hypernomicon.css). The
// rules are a same-origin stylesheet rather than injected inline styles, which
// the viewer page's CSP (style-src 'self') forbids.

(function () {
  const link = document.createElement('link');
  link.rel = 'stylesheet';
  link.href = 'hypernomicon.css';
  document.head.appendChild(link);
})();

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

// Status overlay: an opaque in-page panel covering the whole viewer (chrome
// included), through which the Java side displays conversion progress and
// notice states (unable to preview, office installation missing, idle). It
// replaces the JavaFX panel that was swapped over the BrowserView: the view is
// a native hardware surface that ignores JavaFX visibility and z-order
// (observed as a window-scale black rectangle on Linux), so status must render
// inside the page. Styles live in hypernomicon.css.
//
// The Java side is the only writer; these functions hold display state only.
// showStatusOverlay is idempotent: an identical kind and message leave the DOM
// alone, so repeated updates never restart the progress animation.

let statusOverlayDiv = null, statusOverlayShownSpec = null;

function buildStatusOverlay() {
  if (statusOverlayDiv !== null) return;

  statusOverlayDiv = document.createElement('div');
  statusOverlayDiv.id = 'hnStatusOverlay';
  statusOverlayDiv.innerHTML =
    '<div id="hnStatusBox">' +
      '<div id="hnStatusGlyph">&#9432;</div>' +
      '<div id="hnStatusMessage"></div>' +
      '<div id="hnStatusProgress"><div id="hnStatusProgressBar"></div></div>' +
    '</div>';
  statusOverlayDiv.style.display = 'none';
  document.body.appendChild(statusOverlayDiv);

  // While a status shows, the live viewer underneath must not react to the
  // keyboard; pointer-events blocks only the mouse. Capture phase, so the
  // viewer's own window-level handlers never see the event.

  ['keydown', 'keyup', 'keypress'].forEach(function (type) {
    window.addEventListener(type, function (event) {
      if (statusOverlayDiv.style.display !== 'none') {
        event.stopImmediatePropagation();
        event.preventDefault();
      }
    }, true);
  });
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

/**
 * Shows the status overlay. spec = { kind: 'progress'|'notice', message: s }:
 * progress adds an indeterminate animation, notice an info glyph. An empty
 * message shows a bare neutral panel: the idle state of a warmed, empty pane
 * (never the viewer's own chrome with no document).
 */
function showStatusOverlay(spec) {

  // This script runs from <head>, so a call buffered before parsing (or made
  // between parse and DOMContentLoaded) can arrive before body exists;
  // re-buffer and the DOMContentLoaded drain below replays it.

  if (document.body === null) {
    window.__hnPendingStatus = spec;
    return;
  }

  buildStatusOverlay();

  // Font size follows the application preference (see execStatusOverlay);
  // applied before the idempotence check so a preference change takes effect
  // even when the status text itself is unchanged.

  statusOverlayDiv.style.fontSize =
    ((typeof spec.fontSize === 'number') && (spec.fontSize >= 1)) ? spec.fontSize + 'px' : '';

  if ((statusOverlayShownSpec !== null) &&
      (statusOverlayShownSpec.kind === spec.kind) && (statusOverlayShownSpec.message === spec.message))
    return;

  statusOverlayShownSpec = spec;

  const blank = spec.message === '';

  document.getElementById('hnStatusMessage').textContent = spec.message;
  document.getElementById('hnStatusGlyph').style.display = ((blank === false) && (spec.kind === 'notice')) ? '' : 'none';
  document.getElementById('hnStatusProgress').style.display = ((blank === false) && (spec.kind === 'progress')) ? '' : 'none';

  statusOverlayDiv.style.display = '';
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

function hideStatusOverlay() {
  window.__hnPendingStatus = null;  // also cancels a buffered show that never displayed

  if (statusOverlayDiv === null) return;

  statusOverlayShownSpec = null;
  statusOverlayDiv.style.display = 'none';
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

function drainPendingStatus() {
  if (window.__hnPendingStatus) {
    const pendingStatus = window.__hnPendingStatus;
    window.__hnPendingStatus = null;
    showStatusOverlay(pendingStatus);
  }
}

document.addEventListener('DOMContentLoaded', drainPendingStatus);

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

// Init-time viewer options must be set on the 'webviewerloaded' event: it fires
// after the viewer module evaluates (so PDFViewerApplicationOptions exists) but
// before PDFViewerApplication initializes its components and consumes them.
// Setting them per-open is too late for options read at initialization.
//
// annotationEditorMode -1 disables the annotation editor subsystem entirely.
// Hiding the editor toolbar buttons (hypernomicon.css) is not enough: gestures
// like double-clicking an existing highlight annotation also enter editing
// mode, and with the buttons hidden there is no way back out. Edits could
// never be saved anyway (downloads are rejected); annotations belong in the
// PDF, made by real PDF tools, not in the preview pane.
//
// enableScripting false keeps the scripts a PDF carries from running. Nothing
// here needs them. Through the viewer they can show alert, confirm and prompt
// dialogs at any time, the moment the document opens included, and after a
// click in the document they can start printing and change the page, zoom and
// layout (the browser view supplies default handlers for the dialogs and for
// printing). Fillable forms still show their fields and values without them;
// what is lost is script-driven formatting, calculation and validation, in a
// pane that cannot save a filled form anyway.

document.addEventListener('webviewerloaded', function () {
  PDFViewerApplicationOptions.set('annotationEditorMode', -1);
  PDFViewerApplicationOptions.set('enableScripting', false);
  PDFViewerApplicationOptions.set('viewOnLoad', 1);

  // What the option is named for, stopping pdf.js from fetching the rest of a
  // range-loaded document in the background, never comes up here: pdf.js
  // range-loads only http(s) URLs, so a document served over hnres: is read
  // whole before its first page displays, whatever this option says. The
  // viewer also reads the option for two things of its own, and those are
  // what setting it does. Pages are set up lazily as they come into view
  // instead of every page being read at open (documents over 5,000 pages are
  // always set up lazily), so 'pagesloaded', where openPdfFile applies the
  // starting page, fires at once even for a long document. And the sidebar's
  // "current outline item" button stays disabled.

  PDFViewerApplicationOptions.set('disableAutoFetch', true);
});

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

function viewerReady() {
  return (typeof PDFViewerApplication !== 'undefined') && PDFViewerApplication.initialized;
}

function registerListeners() {
  if (listenersRegistered) return;
  listenersRegistered = true;

  const eventBus = PDFViewerApplication.eventBus;

  // The page event names its document. The viewer's url is set when an open is
  // dispatched and cleared by close(), and no page event fires in between, so at
  // event time it identifies the document the page belongs to. Java receives the
  // event after the fact, possibly after a newer document was issued, and uses
  // the URL to attribute the page to the right one.

  eventBus.on('pagechanging',       function (e) { javaApp.pageChange(e.pageNumber, PDFViewerApplication.url || ''); });
  eventBus.on('sidebarviewchanged', function (e) { javaApp.sidebarChange(e.view); });

  // Liveness: the Java side fails an open that goes too long without a sign of
  // life (OpenCoordinator). Every data-progress callback for the loading
  // document goes through the application's progress method (the loading bar),
  // so wrapping it reports each one. The application is a plain object and the
  // viewer calls the method on it, so an own-property replacement keeps `this`.

  const origProgress = PDFViewerApplication.progress;

  PDFViewerApplication.progress = function (percent) {
    javaApp.openProgress();
    return origProgress.call(this, percent);
  };

  // A password prompt is a wait on the user, not a stall: tell Java to stand
  // the watch down until progress resumes (the load continues once a password
  // is entered; cancelling rejects the open, which reports normally).

  const passwordPrompt = PDFViewerApplication.passwordPrompt;

  if (passwordPrompt) {
    const origPromptOpen = passwordPrompt.open;

    passwordPrompt.open = function () {
      javaApp.openWaitingOnUser();
      return origPromptOpen.apply(this, arguments);
    };
  }
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

/**
 * Opens a PDF (served over the hnres: scheme) at the given 1-based page, with
 * the given sidebar view (0 = none; values match pdf.js SidebarView).
 * Retries while the viewer finishes initializing (the Java side never polls),
 * but not forever: a stalled initialization is reported as a failed open.
 * The token identifies this open to the Java side, which issued it; every
 * openDone report echoes it, so a report from an open that was superseded
 * (whose promise can still settle, see below) is recognized and dropped.
 */
function openPdfFile(fileUrl, pageNum, sidebarView, token) {

  if (viewerReady() === false) {
    if (window.__hnRetryCount == null)
      window.__hnRetryCount = 0;

    // Retrying is normal for a moment after the viewer page loads; a long wait
    // means the viewer never finished initializing and is worth a log entry.
    // Give up after ~30 seconds: retrying forever would leave the Java open
    // coordinator waiting on an openDone that never comes, silently wedging
    // every later open behind it, so convert the stall into a failed open and
    // let the normal failure handling take over.

    if (++window.__hnRetryCount >= 600) {
      window.__hnRetryCount = null;
      javaApp.openDone(false, 0, 'The viewer never finished initializing', token, null);
      return;
    }

    if ((window.__hnRetryCount % 100) === 0)
      console.log('openPdfFile still waiting for viewer init after ' + window.__hnRetryCount + ' retries');

    window.setTimeout(openPdfFile, 50, fileUrl, pageNum, sidebarView, token);
    return;
  }

  window.__hnRetryCount = null;

  registerListeners();

  clearAllHits();

  // The sidebar view goes through the viewer's own stock option
  // (sidebarViewOnLoad), applied before open(). (Touching viewer components like
  // pdfSidebar directly during initialization can abort the document load;
  // learned the hard way.) viewOnLoad is set to 1 (INITIAL, ignoring stored
  // per-document view history): Hypernomicon's caller decides the starting page,
  // and neither the previous document's scroll position nor the viewer's own
  // history may override it. The pdf.js 2.0.943 integration got the same effect
  // from showPreviousViewOnLoad=false plus localStorage-disabling patches;
  // viewOnLoad is that option's modern name.
  //
  // The requested page is applied EXPLICITLY once pages are loaded, as a physical
  // page number (Hypernomicon page numbers are physical). The stock alternative,
  // the initialBookmark 'page=' mechanism the viewer uses for #page=N URL hashes,
  // proved unreliable (a fresh open landed on an unrelated page; open() appears
  // to reset the bookmark internally), and setting the page after 'pagesloaded'
  // overrides both the viewer's default and any stored view history.

  // The listener is registered per open and removes itself when it fires. An open
  // superseded before its pages load never fires it (the document closes first),
  // so the listener survives to fire on the NEXT document's pagesloaded, where it
  // would steer that document to this open's page for an instant before the
  // document's own listener corrects it. A superseded open's listener stands down.

  const thisOpen = ++openSeq,
        pagesEventBus = PDFViewerApplication.eventBus;

  function onPagesLoaded() {
    pagesEventBus.off('pagesloaded', onPagesLoaded);

    if ((thisOpen === openSeq) && (pageNum >= 1))
      PDFViewerApplication.pdfViewer.currentPageNumber = pageNum;
  }

  pagesEventBus.on('pagesloaded', onPagesLoaded);

  if (typeof PDFViewerApplicationOptions !== 'undefined') {
    PDFViewerApplicationOptions.set('sidebarViewOnLoad', sidebarView);
    PDFViewerApplicationOptions.set('viewOnLoad', 1);
  }

  // open() resolves, rather than rejects, when a newer open destroys this one's
  // loading task before it finishes (its rejection handler returns normally
  // once the task is no longer the application's), so a superseded open can
  // report success here with no document, or with the newer open's document.
  // The token lets the Java side drop that report; the null guard keeps the
  // report itself from throwing (an unhandled rejection reports nothing at all).

  PDFViewerApplication.open({ url: fileUrl }).then(function () {
    const pdfDocument = PDFViewerApplication.pdfDocument;

    if (pdfDocument == null) {
      javaApp.openDone(true, 0, '', token, null);
      return;
    }

    // The page labels ride the report: the Java side then receives the whole
    // document description in one event under one identity, instead of through
    // a second round trip with its own attribution. Labels come from the
    // catalog and resolve quickly; failing to read them is not a failure of the
    // open. Annotated pages are deliberately NOT collected through the viewer:
    // walking every page dictionary through the worker's single thread competes
    // with page rendering (over a minute on a 10,000-page document, even
    // batched), so the Java side reads them straight from the file instead
    // (PDFAnnotationScanner), which takes seconds regardless of document size.

    pdfDocument.getPageLabels().then(function (pageLabels) {
      javaApp.openDone(true, pdfDocument.numPages, '', token, JSON.stringify({ pageLabels: pageLabels }));
    }, function () {
      javaApp.openDone(true, pdfDocument.numPages, '', token, null);
    });
  }, function (error) {
    javaApp.openDone(false, 0, (error && error.message) ? error.message : String(error), token, null);
  });
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

function closePdfFile() {
  PDFViewerApplication.close().then(function () {
    javaApp.closeDone(true, '');
  }, function (error) {
    javaApp.closeDone(false, (error && error.message) ? error.message : String(error));
  });
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

/**
 * Rebuilds Hypernomicon's extraction-space offset map for one page and returns
 * match positions for the page's hit ranges in the space pdf.js's text
 * highlighter consumes: the plain concatenation of the page's item strings.
 * This reruns the same concatenation algorithm as extractor.js to map
 * extraction-space offsets back to (item, char) coordinates, then converts
 * those to offsets in that concatenation (see the itemStart comment below for
 * why the highlighter's space, not the find controller's, is the target).
 */
function convertPageHits(pdfPage, hitRanges) {
  // disableNormalization matters three ways: (1) the find controller builds its
  // raw page content from unnormalized items, so itemStart must be computed over
  // the same strings; (2) extractor.js extracts from unnormalized items, so the
  // offset-map re-run must too; (3) pdf.js 2.0.943 (which built existing indexes)
  // had no normalization at all. All three getTextContent call sites (here and
  // two in extractor.js) must stay in lockstep.
  return pdfPage.getTextContent({ disableNormalization: true }).then(function (textContent) {
    const items = textContent.items;

    // Cumulative offset of each item's first character in the TEXT HIGHLIGHTER's
    // space: the concatenation of item.str values only. Note this deliberately
    // differs from the find controller's page-content space, which inserts "\n"
    // per hasEOL item (viewer.mjs PDFFindController): the highlighter's
    // textContentItemsStr gets only item.str (the hasEOL newline becomes a <br>
    // element with no string entry), and injected match values are consumed by
    // the highlighter, so its space is the one that must be matched. Counting
    // the hasEOL newlines here displaced highlights by one character per line
    // of preceding text on hasEOL-heavy documents.

    const itemStart = new Array(items.length);
    let pos = 0;

    for (let ndx = 0; ndx < items.length; ndx++) {
      itemStart[ndx] = pos;
      pos += items[ndx].str.length;
    }

    // Rerun the extraction concatenation to map extraction-space offsets to
    // (itemNdx, charNdx); see extractPageText in extractor.js.

    const offsetMap = [];  // offsetMap[extractionPos] = { itemNdx: n, charNdx: c } or null for inserted spaces

    let text = '',
        prevTextNdx = -1;  // last item with a non-empty str; see extractPageText in extractor.js

    for (let ndx = 0; ndx < items.length; ndx++) {
      const item = items[ndx],
            t = item.transform;

      if (prevTextNdx >= 0 && text.length > 0 && item.str.length > 0) {
        const lastChar = text.charAt(text.length - 1);

        if (lastChar !== ' ') {
          const prev = items[prevTextNdx],
                pt = prev.transform;

          const fontSize = Math.abs(t[0]) || Math.abs(t[3]) || 10,
                threshold = fontSize * 0.27;

          if (Math.abs(t[5] - pt[5]) > threshold || (t[4] - (pt[4] + prev.width)) > threshold) {
            if (lastChar === '-' && Math.abs(t[5] - pt[5]) > threshold) {
              text = text.substring(0, text.length - 1);
              offsetMap.length = text.length;
            } else {
              offsetMap.push(null);
              text += ' ';
            }
          }
        }
      }

      if (item.str.length > 0)
        prevTextNdx = ndx;

      for (let c = 0; c < item.str.length; c++) {
        offsetMap.push({ itemNdx: ndx, charNdx: c });
        text += item.str.charAt(c);
      }
    }

    // Collapse whitespace and trim, mirroring the extractor's final replace/trim.
    // The extractor's trim() removes real leading/trailing whitespace characters,
    // not only inserted spaces, so the trim here must strip edge entries that map
    // to whitespace too; keeping them would shift every offset on a page whose
    // item stream begins (or ends) with whitespace.

    const collapsedChars = [];

    let collapsedMap = [],
        inWhitespace = false;

    for (let p = 0; p < text.length; p++) {
      const ch = text.charAt(p);

      if (/\s/.test(ch)) {
        if (inWhitespace === false) {
          collapsedMap.push(offsetMap[p]);
          collapsedChars.push(' ');
          inWhitespace = true;
        }
      } else {
        collapsedMap.push(offsetMap[p]);
        collapsedChars.push(ch);
        inWhitespace = false;
      }
    }

    let trimStart = 0, trimEnd = collapsedMap.length;
    while (trimStart < trimEnd && (collapsedMap[trimStart] == null || collapsedChars[trimStart] === ' ')) trimStart++;
    while (trimEnd > trimStart && (collapsedMap[trimEnd - 1] == null || collapsedChars[trimEnd - 1] === ' ')) trimEnd--;
    collapsedMap = collapsedMap.slice(trimStart, trimEnd);

    // Convert each hit range to a find-space (start, length) pair. A range maps
    // to the span from its first to its last mapped character; inserted spaces
    // (null entries) at the edges are skipped.

    const starts = [], lens = [];

    for (let h = 0; h < hitRanges.length; h++) {
      let s = hitRanges[h][0], e = hitRanges[h][1];

      if (s < 0) s = 0;

      if (e > collapsedMap.length) {
        console.log('convertPageHits: range [' + s + ',' + e + '] exceeds page text length ' +
          collapsedMap.length + ' on page ' + pdfPage.pageNumber + ' (offset drift?)');
        e = collapsedMap.length;
      }

      let first = null, last = null;

      for (let q = s; q < e; q++) {
        const mapping = collapsedMap[q];
        if (mapping != null) {
          if (first == null) first = mapping;
          last = mapping;
        }
      }

      if (first == null) {
        console.log('convertPageHits: DROPPED range [' + hitRanges[h][0] + ',' + hitRanges[h][1] +
          '] on page ' + pdfPage.pageNumber + ' (no mappable characters)');
        continue;
      }

      const startPos = itemStart[first.itemNdx] + first.charNdx,
            endPos   = itemStart[last.itemNdx] + last.charNdx + 1;

      starts.push(startPos);
      lens.push(endPos - startPos);
    }

    return { starts: starts, lens: lens };
  });
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

/**
 * Store all hit data for the current file and inject it into the find
 * controller's match arrays so pdf.js's native highlighter renders it.
 *
 * @param hitsJson JSON object mapping 1-based page numbers to arrays of
 *                 [startOffset, endOffset] pairs (extraction-space offsets).
 *                 Example: {"1":[[10,20],[50,60]],"3":[[5,15]]}
 */
function setAllHits(hitsJson) {
  if (viewerReady() === false || PDFViewerApplication.pdfDocument == null) {
    console.log('setAllHits DROPPED: viewerReady=' + viewerReady() + ' docOpen='
      + ((typeof PDFViewerApplication !== 'undefined') && (PDFViewerApplication.pdfDocument != null)));
    return;
  }

  pendingHits = JSON.parse(hitsJson);

  // Identity of this call's hit set: the guards below compare against
  // pendingHits by identity (not just null), so async work still in flight
  // from a superseded setAllHits call can neither inject nor abort on behalf
  // of this one.

  const hits = pendingHits;

  const pdfDocument = PDFViewerApplication.pdfDocument,
        fc = PDFViewerApplication.findController,
        eventBus = PDFViewerApplication.eventBus,
        pagesCount = pdfDocument.numPages,
        pageNums = Object.keys(hits);

  convertedMatches = new Array(pagesCount);

  // No find is dispatched: the TextHighlighter is enabled unconditionally
  // whenever a page's text layer renders, and it renders whatever the find
  // controller's match arrays hold as long as the controller's highlight gate
  // (_highlightMatches) is on. Injection sets the gate, fills the arrays, and
  // pokes rendered pages; pages rendered later pull the arrays automatically.
  //
  // Injection must not start until the find controller has been given the
  // current document: openDone (and therefore this call) can arrive BEFORE the
  // viewer's internal document setup, whose findController.setDocument does a
  // reset that clears the gate and replaces the match arrays, wiping anything
  // injected too early. If the controller doesn't have this document yet, wait
  // for 'documentloaded'. The gate is also re-asserted in every page callback,
  // since those complete asynchronously.

  function startInjection() {
    if ((pendingHits !== hits) || (PDFViewerApplication.pdfDocument !== pdfDocument)) {
      console.log('javaapp.startInjection: aborted (hits cleared or superseded, or document changed)');
      return;
    }

    // The text-layer render path reads findController.state.highlightAll (via the
    // public state getter), and state is null unless a real find has run; the null
    // read throws inside rendering, which is what silently killed all highlight
    // painting. Shadow the getter with an own property carrying the one flag the
    // render path needs. (Side effect, accepted: a user-initiated Ctrl+F find in
    // the pane will read this shadow and behave as highlight-all.)

    if (fc.state == null) {
      Object.defineProperty(fc, 'state', {
        value: { query: '', type: '', highlightAll: true, caseSensitive: false, entireWord: false, matchDiacritics: false, findPrevious: false },
        writable: true,
        configurable: true
      });
    }

    fc._highlightMatches = true;

    // Replace the match arrays wholesale rather than merging into whatever a
    // previous query left in them: entries persist per page, so a page outside
    // this query's hit set would otherwise keep the previous query's matches
    // and highlight them whenever its text layer renders later (observed as the
    // old search term lighting up on pages scrolled to after a new search). The
    // all-pages poke then repaints every currently-rendered page from the now
    // empty arrays; per-page pokes follow as this query's conversions land.

    fc._pageMatches = [];
    fc._pageMatchesLength = [];

    eventBus.dispatch('updatetextlayermatches', { source: fc, pageIndex: -1 });

    pageNums.forEach(function (pageNumStr) {
      const pageNum = parseInt(pageNumStr, 10),
            hitRanges = hits[pageNumStr];

      if ((hitRanges == null) || (hitRanges.length === 0)) return;

      pdfDocument.getPage(pageNum).then(function (pdfPage) {
        return convertPageHits(pdfPage, hitRanges);
      }).then(function (converted) {
        if (pendingHits !== hits) return;

        // Matches must be sorted ascending; the highlighter silently drops
        // out-of-order entries.

        const order = converted.starts.map(function (_, ndx) { return ndx; })
                                      .sort(function (a, b) { return converted.starts[a] - converted.starts[b]; });

        const pageNdx = pageNum - 1;
        convertedMatches[pageNdx] = {
          starts: order.map(function (ndx) { return converted.starts[ndx]; }),
          lens:   order.map(function (ndx) { return converted.lens[ndx]; })
        };

        fc._highlightMatches = true;
        fc._pageMatches[pageNdx] = convertedMatches[pageNdx].starts;
        fc._pageMatchesLength[pageNdx] = convertedMatches[pageNdx].lens;

        eventBus.dispatch('updatetextlayermatches', { source: fc, pageIndex: pageNdx });
      });
    });
  }

  // The find controller receives the document asynchronously, later than the
  // eventBus 'documentloaded' event: when this body runs in the gap (document
  // loaded, controller assignment still pending), a 'documentloaded' listener
  // would wait forever because the event already fired. No event marks the
  // controller assignment itself, so poll for it; the same supersession checks
  // that guard injection bound the polling (hits cleared or document changed).

  if (fc._pdfDocument === pdfDocument) {
    startInjection();
  } else {
    const pollForFindController = function () {
      if ((pendingHits !== hits) || (PDFViewerApplication.pdfDocument !== pdfDocument))
        return;  // superseded; a newer hit set (if any) polls on its own

      if (fc._pdfDocument === pdfDocument) {
        startInjection();
        return;
      }

      setTimeout(pollForFindController, 50);
    };

    setTimeout(pollForFindController, 50);
  }
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

/**
 * Clear all stored hit data and remove all highlights.
 */
function clearAllHits() {
  pendingHits = null;
  convertedMatches = null;

  if (viewerReady() === false) return;

  // Empty the injected match arrays, not just the highlight state: findbarclose
  // clears the highlight gate and repaints rendered pages, but the arrays
  // persist, and a later injection re-enabling the gate would resurrect their
  // entries on any page the new query doesn't cover.

  const fc = PDFViewerApplication.findController;

  fc._pageMatches = [];
  fc._pageMatchesLength = [];

  PDFViewerApplication.eventBus.dispatch('findbarclose', { source: window });
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

// If the Java side tried to open a file before this script had parsed (see the
// typeof guard in PDFJSWrapper's open dispatch), the arguments were buffered;
// open now. (Function declarations are hoisted, so calling openPdfFile here is
// safe.)

// A status buffered before parse is drained first (its overlay covers the open
// that may be about to start); if body does not exist yet, showStatusOverlay
// re-buffers and the DOMContentLoaded drain replays it.

drainPendingStatus();

// (Bracket access because the property is created by the Java side, never
// assigned in this file, so the editor's JS type inference does not know it.)

if (window['__hnPendingOpen']) {
  const pendingOpen = window['__hnPendingOpen'];
  delete window['__hnPendingOpen'];
  openPdfFile(pendingOpen[0], pendingOpen[1], pendingOpen[2], pendingOpen[3]);
}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

/**
 * Scroll to the nth match on the given 1-based page. A match that spans
 * multiple text divs renders as several spans (highlight begin/middle/end),
 * so match starts are the highlight spans that are neither middle nor end.
 */
function scrollToMatchOnPage(pageNum, ndxOnPage) {
  if (viewerReady() === false) return;

  PDFViewerApplication.pdfViewer.currentPageNumber = pageNum;

  let attempts = 0;

  function tryScroll() {
    const pageDiv = document.querySelector('.page[data-page-number="' + pageNum + '"]'),
          starts = pageDiv ? pageDiv.querySelectorAll('.textLayer .highlight:not(.middle):not(.end)') : [];

    if (starts.length > ndxOnPage) {
      starts[ndxOnPage].scrollIntoView({ behavior: 'smooth', block: 'center' });
      return;
    }

    if (++attempts < 20)
      window.setTimeout(tryScroll, 100);
    else
      console.log('scrollToMatchOnPage: gave up; page ' + pageNum + ' ndx ' + ndxOnPage + ' starts=' + starts.length);
  }

  tryScroll();
}
