# app/view/visualization.R
#
# Visualization coordinator. Hosts a navset of plot tabs: a permanent
# "New plot" tab carrying the creator form, plus one tab per live plot. Each
# plot tab is an app/view/visualization_plot.R instance that owns its own setup
# sidebar and its own engine submodule server, so several plots — including
# several of the same type — run independently, with independent controls,
# selections and Save targets.
#
# What stays here is only what is genuinely shared: the cached per-isolate
# metadata read, the staged import sets, the Save picker's grouped choices, the
# page-level scripts that must be registered exactly once, and the tab registry
# itself (create, close, teardown, and the dashboard's Add Plot / open-saved-plot
# hand-offs).

box::use(
  shiny[
    NS,
    moduleServer,
    isolate,
    observeEvent,
    reactive,
    reactiveVal,
    req,
    conditionalPanel,
    div,
    icon,
    actionButton,
    showNotification,
    tags,
    tagAppendAttributes,
    tagList,
    HTML,
    span,
    showModal,
    modalDialog,
    modalButton,
    removeModal,
    uiOutput,
    renderUI,
    textInput,
    updateTextInput,
    p,
  ],
  bslib[
    navset_card_tab,
    nav_panel,
    nav_insert,
    nav_remove,
    nav_select,
    card_body,
    layout_columns,
    tooltip,
    as_fill_carrier,
  ],
  rlang[`%||%`],
  shinyWidgets[radioGroupButtons],
)
box::use(
  jsonlite[parse_json],
)
box::use(
  app / logic / analysis_data[plot_changes, plot_isolates],
  app / logic / analysis_store,
  app / logic / clusters[append_cluster],
  app / logic / custom_fields[append_custom],
  app /
    logic /
    database_functions[
      AMR_ABSENT,
      append_amr,
      append_amr_matrix,
      append_classical_mlst,
    ],
  app / logic / db_events,
  app / logic / db_guard[db_failed, guard_db, guard_db_read],
  app / logic / db_staging[list_imported_sets],
  app / logic / db_store,
  app / logic / dist_cache[new_dist_cache],
  app / logic / field_profile[field_profiles],
  app / logic / field_types[field_types],
  app / logic / logging[or_log],
  app / view / visualization_plot,
)

# Value of the permanent creator tab. Also the fallback insertion target, so
# the first plot tab lands directly after it.
.NEW_TAB <- "new_plot"

# Plot type the creator form starts on.
.DEFAULT_TYPE <- "MST"

# Most plot tabs open at once (the creator tab not counted). Every tab keeps a
# live engine server and its outputs resident, and the tab strip only scrolls,
# so past this the session gets heavy and the strip hard to navigate.
.MAX_TABS <- 16L

# The name the creator form suggests for a new plot: the plot type and the
# lowest number not already taken, e.g. "Epi 1", then "Epi 2". `taken` holds
# every name in use - the open tabs' and the saved plots' - and is matched
# ignoring case and surrounding space, so "epi 1" typed by hand or saved long
# ago blocks "Epi 1" too. Lowest free rather than one past the highest, so a
# number freed by closing an unsaved tab is offered again and the suggestions
# stay short; a saved plot never frees its number, so a new plot cannot land
# next to a same-named one in an Analysis.
.next_plot_name <- function(plot_type, taken = character(0)) {
  taken <- tolower(trimws(as.character(taken)))
  n <- 1L
  repeat {
    candidate <- sprintf("%s %d", plot_type, n)
    if (!tolower(candidate) %in% taken) {
      return(candidate)
    }
    n <- n + 1L
  }
}

# One plot type's tile, used as a radio button's label. The preview sits in its
# own layer rather than on the button itself: the caption then keeps a solid
# background and stays legible without a scrim washing out the image. Preview
# URLs come from visualization_plot$plot_type_meta and are resolved against the
# app root by the browser, the same way app/main.R's logos are.
.type_tile <- function(m) {
  div(
    class = "viz-type-tile",
    div(
      class = "viz-type-tile-preview",
      style = sprintf("background-image: url('%s');", m$image)
    ),
    div(
      class = "viz-type-tile-caption",
      span(class = "viz-type-tile-icon", icon(m$icon)),
      span(class = "viz-type-tile-name", m$key),
      span(class = "viz-type-tile-tagline", m$tagline)
    )
  )
}

# The creator form. Emitted exactly once, in the permanent first tab — the
# whole point of keeping that tab rather than inserting a fresh copy of the
# form per "Add", which would put duplicate input ids in the page.
#
# Layout is a pinned tile strip over a row of two separate cards. The picker
# keeps one fixed height for every plot type (see .viz-type-picker's
# `flex: 0 0 auto` in main.scss) so the strip never jumps when the selection
# changes; the card row is the flexible half and takes whatever height is left.
# Left card: the picked type's identity, its description, its badges and the
# create form (static markup, so typing a name is never interrupted by a
# re-render). Right card: a segmented toggle switching between what the type can
# display and how to read the result, so only one list is on screen at a time.
.creator_ui <- function(ns) {
  meta <- visualization_plot$plot_type_meta
  div(
    # html-fill-container/-item: the creator sits in a fillable, height="100%"
    # card_body (see the caller below), but a plain div doesn't join bslib's
    # fill system on its own. Tagging it both roles lets it claim the card's
    # full height and hand that height down to .viz-creator-cols.
    class = "viz-creator html-fill-container html-fill-item",
    div(
      class = "viz-type-picker",
      radioGroupButtons(
        ns("plot_type"),
        label = NULL,
        # choiceNames/choiceValues rather than `choices`: the label of each
        # button is a whole tile, while the input's value stays the bare plot
        # type the rest of the module keys on.
        choiceNames = unname(lapply(meta, .type_tile)),
        choiceValues = names(meta),
        selected = .DEFAULT_TYPE,
        justified = TRUE
      )
    ),
    layout_columns(
      class = "viz-creator-cols",
      col_widths = c(5, 7),
      div(
        class = "viz-creator-left",
        uiOutput(ns("type_summary")),
        div(
          class = "viz-creator-form",
          div(class = "viz-type-section-label", "Create plot"),
          div(
            # Plot names are display text, not identifiers: opt out of the
            # global charset filter in app/js/index.js so spaces and
            # punctuation survive typing.
            class = "allow-free-text",
            textInput(
              ns("plot_name"),
              "Plot name",
              value = .next_plot_name(.DEFAULT_TYPE),
              width = "100%"
            )
          ),
          uiOutput(ns("preset_info")),
          uiOutput(ns("initiate_button"), class = "viz-initiate-slot"),
          uiOutput(ns("min_isolates_hint"))
        )
      ),
      div(
        class = "viz-detail-col",
        div(
          class = "viz-detail-toggle",
          radioGroupButtons(
            ns("detail_view"),
            label = NULL,
            choices = c(
              "What it shows" = "shows",
              "How to read it" = "reading"
            ),
            selected = "shows",
            justified = TRUE
          )
        ),
        # `!= 'reading'` rather than `== 'shows'` so the shows list is up before
        # the toggle input reports its initial value, avoiding an empty frame.
        conditionalPanel(
          "input.detail_view != 'reading'",
          ns = ns,
          uiOutput(ns("detail_shows"))
        ),
        conditionalPanel(
          "input.detail_view == 'reading'",
          ns = ns,
          uiOutput(ns("detail_reading"))
        )
      )
    )
  )
}

# Page-level scripts. These register document-wide handlers and must be emitted
# once for the whole module, not once per plot tab — hence the one-shot window
# flags: app/main.R re-emits this UI on every database load, and the tabs
# themselves mount and unmount freely underneath it.
.global_scripts <- function() {
  tagList(
    # The coordinator drives shinyjs itself (the deferred save on tab close),
    # so it must not rely on a plot tab having brought it in.
    shinyjs::useShinyjs(),
    # MutationObserver: as soon as a .viz-nav-wrap mounts in the DOM (every
    # engine's control panel is inserted with its tab, long after page load),
    # copy each icon-only tab's text content to its title attribute so the
    # browser shows a native hover tooltip.
    # HTML() is not optional on any of the inline scripts below. htmltools
    # escapes a script body like ordinary text, so a bare `&&` reaches the
    # browser as `&amp;&amp;` and the whole block dies on a SyntaxError —
    # silently, since a script that fails to parse simply never runs.
    tags$script(
      HTML("(function(){
         if(window.__phylotraceTabLabelerRegistered) return;
         window.__phylotraceTabLabelerRegistered = true;
         function labelTabs(wrap){
           wrap.querySelectorAll('.nav-link').forEach(function(a){
             if(!a.title) a.title=a.textContent.trim();
           });
         }
         var mo=new MutationObserver(function(muts){
           muts.forEach(function(m){
             m.addedNodes.forEach(function(n){
               if(n.nodeType!==1)return;
               if(n.classList&&n.classList.contains('viz-nav-wrap')){labelTabs(n);}
               else if(n.querySelector){var w=n.querySelector('.viz-nav-wrap');if(w)labelTabs(w);}
             });
           });
         });
         mo.observe(document.body,{childList:true,subtree:true});
       })();")
    ),
    # html2canvas rasterises the Leaflet map, for both its thumbnail and its
    # image export. Vendored into app/static/js rather than pulled from a CDN:
    # export has to work on a machine that never reaches the network, and the
    # bundled copy inside visNetwork is 0.5.0-alpha1, which has no `scale`
    # option and so cannot render above screen resolution.
    tags$script(src = "static/js/html2canvas.min.js"),
    # Widget capture, serving both the dashboard's "Save Analysis" thumbnails
    # and the sidebar's image export. The engine sends
    # {selector, mode, inputId, targetPx, scale, format, background}; the
    # resulting data URI (or "" on any failure — tainted canvas, missing
    # library, a widget that has not drawn yet) comes back through
    # Shiny.setInputValue(inputId). Selector and input id are both namespaced
    # by the sending engine, so one handler serves every plot tab.
    #
    # Both raster modes redraw the widget at a multiple of its on-screen size
    # instead of copying the pixels already on screen, so text and strokes are
    # rasterised afresh at the higher resolution rather than scaled up:
    #
    #   "visnetwork" — vis.js derives its canvas backing store from
    #     canvas._determinePixelRatio(). Overriding that and re-running
    #     setSize() makes it redraw the entire network into a larger buffer, so
    #     a 4x export of a 960px widget is a true 3840px render.
    #   "html2canvas" — rasterises a DOM subtree at a multiple. Leaflet's
    #     overlays (markers, labels, legend, choropleth polygons) are DOM/SVG
    #     and are redrawn crisply; the basemap tiles are 256px rasters and can
    #     only be upscaled, which is why the Map also offers interactive HTML.
    #
    # `thumbPx` asks for a second, smaller copy of the same capture: the answer
    # is then {figure, thumb} instead of one data URI. Saving a plot stores both,
    # the figure for reports and the thumbnail for the dashboard card.
    #
    # `targetPx` (preferred) names a physical export width in pixels rather
    # than a bare multiplier: effectiveScale() measures the widget's current
    # on-screen width and divides, so a target survives being asked for from a
    # maximized window or a half-width one and produces the same output either
    # way — a raw `scale` is what the multiplier meant before this existed, and
    # still works as a fallback for anything that sends one directly.
    #
    # `targetHeightPx` ("visnetwork" only) fixes the height as well. The network
    # is drawn as large as both allow and never stretched; what its on-screen
    # shape leaves over is background.
    tags$script(
      HTML("(function(){
         if(window.__phylotraceCaptureRegistered) return;
         window.__phylotraceCaptureRegistered = true;
         function send(id,val){Shiny.setInputValue(id,val,{priority:'event'});}
         // A failed capture sends 'error:<reason>' so R can show and log why.
         function fail(id,why){
           console.error('PhyloTrace capture failed:',why);
           send(id,'error:'+((why&&why.message)||String(why||'unknown error')));
         }
         // toDataURL() answers 'data:,' rather than throwing when the canvas
         // is past what the browser can encode.
         function image(url,cv){
           if(url&&url.indexOf('data:image/')===0) return url;
           throw new Error('the browser could not encode a '+cv.width+' x '+
                           cv.height+' px image; try a smaller width');
         }

         function isClear(bg){
           return !bg || bg==='transparent' ||
                  /rgba\\(\\s*0\\s*,\\s*0\\s*,\\s*0\\s*,\\s*0\\s*\\)/.test(bg);
         }

         // A widget canvas holds only what was drawn on it, so the sidebar's
         // background colour has to be laid down underneath here. JPEG has no
         // alpha channel and would otherwise come back black.
         //
         // PNG is lossless. JPEG is encoded at quality 1: Chromium (and so
         // Electron) then also drops chroma subsampling (4:4:4), which keeps
         // thin coloured edges and small labels clean. At 0.98 it subsampled
         // 4:2:0 and smeared colour around hairlines.
         function encode(src,format,bg,quality){
           var type=(format==='jpeg')?'image/jpeg':'image/png';
           if(isClear(bg)&&type==='image/png') return src.toDataURL(type);
           var out=document.createElement('canvas');
           out.width=src.width; out.height=src.height;
           var ctx=out.getContext('2d');
           ctx.fillStyle=isClear(bg)?'#ffffff':bg;
           ctx.fillRect(0,0,out.width,out.height);
           ctx.drawImage(src,0,0);
           var url=out.toDataURL(type,type==='image/jpeg'?(quality||1):undefined);
           out.width=out.height=0;
           return url;
         }

         // The capture as it is sent: one image, or with msg.thumbPx also a copy
         // at most that wide.
         function result(cv,msg){
           var url=image(encode(cv,msg.format,msg.background,msg.quality),cv);
           if(!msg.thumbPx) return url;
           var k=Math.min(1,msg.thumbPx/cv.width);
           var small=document.createElement('canvas');
           small.width=Math.max(1,Math.round(cv.width*k));
           small.height=Math.max(1,Math.round(cv.height*k));
           var ctx=small.getContext('2d');
           ctx.imageSmoothingQuality='high';
           ctx.drawImage(cv,0,0,small.width,small.height);
           return {figure:url,
                   thumb:image(encode(small,msg.format,msg.background,
                                      msg.quality),small)};
         }

         function visNet(root){
           var host=root.classList.contains('visNetwork')?root
                    :root.querySelector('.visNetwork');
           var init=host&&host.htmlwidget_data_init_result;
           return (init&&init.network)?init.network:null;
         }

         // The multiplier to redraw at, worked out from the widget's actual
         // current on-screen width rather than trusted blind — a `scale`
         // meant something different on a maximized window than on a small
         // one, and `targetPx` is what fixes that. Clamped well past the
         // 1-6x range this app tests at, as a guard against a corrupted or
         // absurd request rather than an expected ceiling.
         function effectiveScale(currentPx, msg){
           var s = msg.targetPx ? (msg.targetPx / currentPx) : (msg.scale || 1);
           if (!isFinite(s) || s <= 0) s = 1;
           return Math.min(Math.max(s, 0.25), 10);
         }

         // `src` centred on a w x h canvas, at its own pixel size.
         function padded(src,w,h){
           if(src.width===w&&src.height===h) return src;
           var out=document.createElement('canvas');
           out.width=w; out.height=h;
           out.getContext('2d').drawImage(src,Math.round((w-src.width)/2),
                                          Math.round((h-src.height)/2));
           return out;
         }

         function grabVis(root,msg){
           var net=visNet(root);
           if(!net||!net.canvas) return null;
           var cv=net.canvas, orig=cv._determinePixelRatio, url=null;
           // Falls back to the widget's own clientData default (see
           // visualization_mst.R's canvas_px()) if the canvas has not laid
           // out yet — a hidden tab, most likely.
           var el=(cv.frame&&cv.frame.canvas)||{};
           var current=el.clientWidth||960;
           // Both sides given bound the buffer themselves, so effectiveScale()'s
           // clamp is not needed, and would leave a narrow page part empty.
           var page=msg.targetPx&&msg.targetHeightPx&&el.clientHeight;
           var scale=page?Math.min(msg.targetPx/current,
                                   msg.targetHeightPx/el.clientHeight)
                         :effectiveScale(current,msg);
           try{
             cv._determinePixelRatio=function(){return scale;};
             cv.setSize(); net.redraw();
             url=result(page?padded(el,msg.targetPx,msg.targetHeightPx):el,msg);
           } finally {
             // Always put the widget back at screen resolution, or the tab is
             // left holding a buffer several times larger than it needs.
             cv._determinePixelRatio=orig;
             cv.setSize(); net.redraw();
           }
           return url;
         }

         // html2canvas 1.4 mis-resolves Leaflet's stacked CSS transforms (a
         // translate3d per pane, plus a scale() on the tile container at the
         // fractional zoom levels zoomSnap allows), so tiles and overlays came
         // out shifted against each other and against the map's real view.
         // Each drawn element's on-screen box is measured here, on the live
         // DOM; flatLeafletClone() then drops every transform in html2canvas's
         // clone and pins those elements to the measured boxes instead.
         var LEAF_ITEMS='.leaflet-tile,.leaflet-marker-icon,.leaflet-marker-shadow,'+
           '.leaflet-tooltip,.leaflet-popup,.leaflet-image-layer,'+
           '.leaflet-pane>svg,.leaflet-pane>canvas';
         var LEAF_BOXES='.leaflet-map-pane,.leaflet-pane,.leaflet-tile-container,'+
           '.leaflet-layer';
         function measureLeaflet(root){
           var boxes={};
           root.querySelectorAll(LEAF_ITEMS).forEach(function(el,i){
             var map=el.closest('.leaflet-container');
             if(!map) return;
             var r=el.getBoundingClientRect(), c=map.getBoundingClientRect();
             el.setAttribute('data-pt-flat',i);
             boxes[i]={left:r.left-c.left-map.clientLeft,
                       top:r.top-c.top-map.clientTop,
                       width:r.width,height:r.height,
                       tile:el.classList.contains('leaflet-tile')};
           });
           return boxes;
         }
         function flatLeafletClone(doc,boxes){
           doc.querySelectorAll(LEAF_BOXES).forEach(function(el){
             el.style.transform='none';
           });
           doc.querySelectorAll('[data-pt-flat]').forEach(function(el){
             var b=boxes[el.getAttribute('data-pt-flat')];
             if(!b) return;
             el.style.transform='none';
             el.style.margin='0';
             el.style.left=b.left+'px';
             el.style.top=b.top+'px';
             // Only tiles are resized (their container's scale() is gone);
             // a half-pixel overlap hides seams between neighbouring tiles.
             // Other items keep their own box, borders and all.
             if(b.tile){
               el.style.width=(b.width+0.5)+'px';
               el.style.height=(b.height+0.5)+'px';
             }
           });
         }
         function unmarkLeaflet(root){
           root.querySelectorAll('[data-pt-flat]').forEach(function(el){
             el.removeAttribute('data-pt-flat');
           });
         }

         Shiny.addCustomMessageHandler('phylotrace_capture', function(msg){
           msg.format=msg.format||'png';
           var id=msg.inputId;
           try{
             var root=document.querySelector(msg.selector);
             if(!root){fail(id,'the plot is not on the page');return;}
             if(msg.mode==='visnetwork'){
               var u=grabVis(root,msg);
               if(u) send(id,u); else fail(id,'the network has not been drawn yet');
             } else if(msg.mode==='html2canvas'){
               if(typeof html2canvas!=='function'){fail(id,'html2canvas did not load');return;}
               // html2canvas holds the main thread for its DOM clone, so a wait
               // cursor still pending behind the hold's 250 ms delay would only
               // paint once the capture is over. Show it now and let one frame
               // paint before starting.
               var docEl=document.documentElement;
               if(docEl.classList.contains('pt-busy-hold')){
                 docEl.classList.add('pt-busy-hold-visible');
               }
               requestAnimationFrame(function(){setTimeout(function(){
               try{
               var current=root.clientWidth||
                 (root.getBoundingClientRect&&root.getBoundingClientRect().width)||960;
               var scale=effectiveScale(current,msg);
               var boxes=measureLeaflet(root);
               html2canvas(root,{useCORS:true,logging:false,scale:scale,
                                 backgroundColor:isClear(msg.background)
                                   ?'#ffffff':msg.background,
                                 onclone:function(doc){flatLeafletClone(doc,boxes);}})
                 .then(function(canvas){
                   unmarkLeaflet(root);
                   try{send(id,result(canvas,msg));}
                   catch(e){fail(id,e);}
                 }).catch(function(e){unmarkLeaflet(root);fail(id,e);});
               }catch(e){fail(id,e);}
               },0);});
             } else {fail(id,'unknown capture mode '+msg.mode);}
           }catch(e){fail(id,e);}
         });
       })();")
    )
  )
}

#' @export
ui <- function(id) {
  ns <- NS(id)

  tagList(
    .global_scripts(),
    as_fill_carrier(
      navset_card_tab(
        id = ns("plot_set"),
        height = "100%",
        wrapper = function(...) card_body(..., padding = 0, fillable = TRUE),
        nav_panel(
          title = div(
            icon("plus"),
            span("New", style = "margin-left: 0.5rem;")
          ),
          value = .NEW_TAB,
          .creator_ui(ns)
        )
      )
    )
  )
}

#' @export
server <- function(
  id,
  db_path = shiny::reactive(NULL),
  # Dashboard integration: `launch_ctx` fires when "Add Plot" was clicked for an
  # Analysis (carries its id); `open_ctx` fires when a saved plot was clicked to
  # reopen it (carries its plot id). `db_rev`'s `analyses` revision is what both
  # this module and the dashboard bump/observe to stay in sync.
  launch_ctx = shiny::reactive(NULL),
  open_ctx = shiny::reactive(NULL),
  db_rev = db_events$new_bus(),
  # Wired to whatever db_path/db_rev this call actually received - see
  # database.R's server() for why the default can't just be
  # `db_store$new_store()`.
  store = db_store$new_store(db_path = db_path, db_rev = db_rev),
  # Distance matrices, shared by every Tree and MST tab and the Clusters panel.
  # Plain memory, not a reactive: engines ask it on Generate and it checks the
  # revision bus itself. See app/logic/dist_cache.R.
  dist_cache = new_dist_cache(db_rev)
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---------------------------------------------------- shared reads -----
    # Per-isolate metadata, computed once here and shared with every tab, so
    # the database is read at most once per invalidation no matter how many
    # plots are open. Local isolates only — a staged peer isolate has no place
    # on a map it was never geocoded for.
    viz_metadata <- reactive({
      # `custom_fields` and `amr` because append_custom()/append_amr() below
      # read those tables directly, not through the store. `isolates` and
      # `metadata` need no explicit dependency here: reading store$metadata()
      # reactively (below) already carries that dependency transitively - the
      # store invalidates on those two domains, and anything that reads it
      # reactively invalidates right along with it.
      db_events$depend(db_rev, "custom_fields", "amr", "clusters")
      req(db_path())
      # Surface the classical-MLST columns (ST + per-locus alleles), the
      # AMR-screening columns and the user-defined custom variables as ordinary
      # metadata so every engine can label, colour and map by them. Display
      # only — no appender writes anything back to the database. Each records
      # what it added in its own attribute ("mlst_cols" / "amr_cols" /
      # "custom_cols"), which grouped_field_choices() turns into the optgroups
      # the engines' field pickers show; engines that pass no explicit sets get
      # the same grouping from the columns' name prefixes.
      #
      # AMR comes in at both levels abritamr reports at — one column per drug
      # class, holding the genes an isolate carries in it, and one per gene,
      # holding the call on that gene. Which of the two a question is about is
      # the user's to decide ("is anything in this lineage carrying a
      # carbapenemase?" against "is it blaOXA-2 specifically?"), and offering
      # only the class level answered the first and made the second
      # unaskable. `amr_field_map()` keeps the two apart downstream.
      #
      # `AMR_ABSENT` because a plot legend is where the difference between "the
      # screen found nothing" and "there was no screen" becomes visible: both
      # arrive as NA and only the first is an answer.
      #
      # The stored cgMLST clusters come last, under "cluster_cols". They carry
      # the same distinction for their own reason: an isolate in no cluster and
      # one the completeness gate left out are different answers, so
      # `append_cluster()` writes both in words rather than leaving a blank.
      meta <- store$metadata()
      guard_db_read(
        "Loading isolate metadata",
        append_cluster(
          append_custom(
            append_amr_matrix(
              append_amr(
                append_classical_mlst(meta, db_path()),
                db_path(),
                absent = AMR_ABSENT
              ),
              db_path(),
              absent = AMR_ABSENT
            ),
            db_path()
          ),
          db_path()
        )
      )
    })

    # What each of those columns *is* — its declared type, its distinct-value
    # count, its coverage and which group it belongs to — as one frame every
    # engine reads instead of working half of it out again.
    #
    # Computed here for the same reason viz_metadata is: field_types() reads the
    # custom-variable table, so doing this per engine would multiply one small
    # query by the number of open plots on every invalidation. The counts come
    # off the full metadata table, not a tab's isolate selection, so a variable
    # describes itself the same way in every tab.
    viz_field_profiles <- reactive({
      meta <- viz_metadata()
      field_profiles(
        meta,
        types = guard_db_read(
          "Loading custom variables",
          field_types(db_path(), names(meta))
        ),
        mlst_cols = attr(meta, "mlst_cols"),
        amr_cols = attr(meta, "amr_cols"),
        custom_cols = attr(meta, "custom_cols")
      )
    })

    staged_sets <- reactive({
      db_events$depend(db_rev, "staged")
      req(db_path())
      guard_db_read(
        "Loading staged typing results",
        list_imported_sets(db_path())
      )
    })

    # Local isolate count, and never an abort: viz_metadata() req()s a database,
    # so a missing or empty one has to read as zero for the creator-form gate.
    viz_isolate_n <- reactive({
      tryCatch(nrow(viz_metadata()), error = or_log("Counting isolates", 0L)) %||% 0L
    })

    # Smallest database the currently picked plot type can be drawn from.
    min_isolates_for <- function(pt) {
      visualization_plot$plot_type_meta[[pt %||% "MST"]]$min_isolates %||% 1L
    }

    # Grouped Save-target choices: one optgroup per Analysis, each led by a
    # "New plot" entry (value "analysis:<id>") and its saved plots (value
    # "plot:<id>"). No Analysis, no choices. One read here feeds every tab's
    # picker.
    # Every Analysis with its saved plots, one list_plots() frame per
    # Analysis. Read once per `analyses` revision for both its readers: the
    # Save picker below and the creator form's name suggestion.
    saved_plots <- reactive({
      db_events$depend(db_rev, "analyses")
      path <- db_path()
      req(path)
      df_a <- guard_db_read(
        "Loading saved Analyses",
        analysis_store$list_analyses(path)
      )
      list(
        analyses = df_a,
        plots = lapply(df_a$id, function(aid) {
          guard_db_read(
            "Loading saved plots",
            analysis_store$list_plots(path, aid)
          )
        })
      )
    })

    picker_choices <- reactive({
      saved <- saved_plots()
      df_a <- saved$analyses
      # Nothing can be saved into a finalized Analysis.
      open <- if (is.null(df_a$finalized)) {
        seq_len(nrow(df_a))
      } else {
        which(is.na(df_a$finalized))
      }
      if (!length(open)) {
        return(list())
      }
      groups <- lapply(open, function(i) {
        ch <- c("+ New plot" = paste0("analysis:", df_a$id[i]))
        pl <- saved$plots[[i]]
        if (nrow(pl)) {
          ch <- c(ch, stats::setNames(paste0("plot:", pl$id), pl$name))
        }
        ch
      })
      stats::setNames(groups, df_a$name[open])
    })

    # ------------------------------------------------------- tab registry --
    # Ids are minted monotonically and never reused, not even after a close or
    # a session reset: a closed tab's module server stays resident (Shiny has
    # no way to unregister a namespace), so recycling an id would collide with
    # its leftover inputs and outputs.
    tab_seq <- reactiveVal(0L)
    # Named list, insertion-ordered: tid -> list(alive, handle, plot_type).
    tabs <- reactiveVal(list())
    # Applied to the next tab created from the creator form; set by the
    # dashboard's "Add Plot".
    pending_preset <- reactiveVal(NULL)
    # Tab awaiting the outcome of an unsaved-close confirmation.
    closing_tab <- reactiveVal(NULL)

    # TRUE once .MAX_TABS plot tabs are open; gates every way of opening one.
    at_capacity <- reactive(length(tabs()) >= .MAX_TABS)

    # Tells the user why no tab was opened and how to make room.
    notify_tab_limit <- function() {
      showNotification(
        sprintf(
          "Maximum of %d open plots reached. Close a plot tab first.",
          .MAX_TABS
        ),
        type = "warning",
        duration = 8
      )
    }

    # A small type glyph, prepended to the tab label so the plot type is
    # readable at a glance in the nav strip. Keyed by the fixed plot-type value
    # (see visualization_plot$plot_types); an unknown type simply gets no icon.
    .type_icon <- function(plot_type) {
      nm <- switch(
        plot_type,
        MST = "circle-nodes",
        Tree = "sitemap",
        Map = "earth-europe",
        Epi = "chart-column",
        AMR = "shield-virus",
        NULL
      )
      if (is.null(nm)) NULL else span(class = "viz-tab-type-icon", icon(nm))
    }

    # Tab label: a plot-type glyph, the plot's name, and a close affordance. The
    # "x" sits inside the nav link, so its click has to be stopped from also
    # selecting the tab.
    .tab_title <- function(tid, name, plot_type) {
      span(
        class = "viz-tab-label",
        .type_icon(plot_type),
        span(class = "viz-tab-name", name),
        tags$span(
          class = "viz-tab-close",
          title = "Close plot",
          # priority 'event' matters: closing tab_3, opening a new one and
          # closing it again would otherwise send an identical value and not
          # re-fire.
          onclick = sprintf(
            paste0(
              "event.stopPropagation();event.preventDefault();",
              "Shiny.setInputValue('%s','%s',{priority:'event'});"
            ),
            ns("close_tab"),
            tid
          ),
          icon("xmark")
        )
      )
    }

    # Opens a plot tab and starts its server; returns its id, or NULL when the
    # tab limit is reached. The limit is enforced here, not only at the callers,
    # so no entry point (creator form, dashboard reopen) can exceed it.
    create_tab <- function(plot_type, name, preset = NULL) {
      if (isolate(at_capacity())) {
        notify_tab_limit()
        return(invisible(NULL))
      }
      n <- isolate(tab_seq()) + 1L
      tab_seq(n)
      tid <- sprintf("tab_%d", n)

      reg <- isolate(tabs())
      # Insert after the last still-open tab so tabs stay in creation order.
      target <- if (length(reg)) utils::tail(names(reg), 1L) else .NEW_TAB

      nav_insert(
        id = "plot_set",
        nav = nav_panel(
          title = .tab_title(tid, name, plot_type),
          value = tid,
          # nav_insert bypasses the navset's `wrapper`, so the inserted pane
          # never gets the fillable card_body the creator tab does — mirror it
          # here (padding 0 for the tab's full-bleed layout) so the plot fills
          # the card. The pane itself is stretched via CSS (see main.scss).
          card_body(
            visualization_plot$ui(ns(tid), plot_type = plot_type),
            padding = 0,
            fillable = TRUE
          )
        ),
        target = target,
        position = "after",
        select = TRUE
      )

      alive <- reactiveVal(TRUE)
      handle <- visualization_plot$server(
        id = tid,
        plot_type = plot_type,
        name = name,
        db_path = db_path,
        viz_metadata = viz_metadata,
        data_state = store$state,
        viz_field_profiles = viz_field_profiles,
        staged_sets = staged_sets,
        picker_choices = picker_choices,
        db_rev = db_rev,
        dist_cache = dist_cache,
        is_active = reactive(identical(input$plot_set, tid)),
        alive = alive,
        preset = preset
      )

      reg[[tid]] <- list(alive = alive, handle = handle, plot_type = plot_type)
      tabs(reg)
      tid
    }

    # Tear a tab down as completely as Shiny allows.
    close_tab <- function(tid) {
      reg <- isolate(tabs())
      entry <- reg[[tid]]
      if (is.null(entry)) {
        return(invisible(NULL))
      }

      # Order matters. Flipping `alive` first invalidates every reactive the
      # tab feeds its engine, which both stops the engine's own observers
      # (they abort on req()) and drops their cached values; `destroy()` then
      # takes down the observers this codebase does own.
      entry$alive(FALSE)
      try(entry$handle$destroy(), silent = TRUE)

      reg[[tid]] <- NULL
      tabs(reg)

      was_active <- identical(isolate(input$plot_set), tid)
      nav_remove(id = "plot_set", target = tid)
      # Removing the selected pane leaves the navset showing nothing — but
      # only then: closing a background tab must not pull the user off the
      # plot they are looking at.
      if (was_active) {
        nav_select(
          "plot_set",
          selected = if (length(reg)) {
            utils::tail(names(reg), 1L)
          } else {
            .NEW_TAB
          }
        )
      }

      # Without this R keeps the freed pages and the reclaim is invisible.
      gc()
      invisible(NULL)
    }

    find_tab_by_plot <- function(pid) {
      reg <- isolate(tabs())
      for (tid in names(reg)) {
        cur <- reg[[tid]]$handle$plot_id()
        if (!is.null(cur) && identical(as.integer(cur), as.integer(pid))) {
          return(tid)
        }
      }
      NULL
    }

    # ---------------------------------------------------- creator form -----
    # Names already in use: every open tab's (a plot reopened from the
    # dashboard keeps its saved name) and every saved plot's, open or not.
    # Without a database there are no saved plots, rather than no answer.
    taken_plot_names <- reactive({
      open <- vapply(tabs(), function(e) e$handle$name(), character(1))
      saved <- tryCatch(
        unlist(lapply(saved_plots()$plots, `[[`, "name"), use.names = FALSE),
        error = or_log("Listing saved plots", character(0))
      )
      c(unname(open), saved)
    })

    # The name the form offers for the picked type right now.
    suggested_name <- reactive({
      .next_plot_name(input$plot_type %||% .DEFAULT_TYPE, taken_plot_names())
    })

    # Every name this form has filled in itself, starting with the one the UI
    # is built with. A field holding one of them (or nothing) still holds the
    # app's suggestion rather than the user's choice, so it follows the
    # suggestion when the type or the taken names change; a typed name is
    # never overwritten. A set rather than the last value: a field update is
    # a browser round trip, and two suggestions in quick succession (a type
    # switch while a reopened plot is opening) would otherwise read the first
    # one back as typed by hand.
    issued_names <- .next_plot_name(.DEFAULT_TYPE)

    # Whether the name field holds `value` as the app's suggestion.
    holds_suggestion <- function(value) {
      value <- trimws(value %||% "")
      !nzchar(value) || value %in% issued_names
    }

    # Puts a suggested name in the field and remembers it as one.
    offer_name <- function(name) {
      issued_names <<- union(issued_names, name)
      updateTextInput(session, "plot_name", value = name)
    }

    # Keeps an untouched name field in step with the picked type and with the
    # names other tabs and saved plots have taken meanwhile.
    observeEvent(suggested_name(), {
      if (holds_suggestion(input$plot_name)) {
        offer_name(suggested_name())
      }
    })

    # Left column of the detail panel: the picked type's identity, its prose
    # description and its capability badges. The create form beneath it in the
    # same column is static markup (see .creator_ui), so this re-render never
    # interrupts typing a plot name. Copy comes from the engine registry
    # (visualization_plot$plot_type_meta).
    output$type_summary <- renderUI({
      m <- visualization_plot$plot_type_meta[[input$plot_type %||% "MST"]]
      req(m)
      tagList(
        div(
          class = "viz-type-info-head",
          span(class = "viz-type-info-icon", icon(m$icon)),
          span(class = "viz-type-info-title", m$title)
        ),
        p(class = "viz-type-info-about", m$about),
        div(
          class = "viz-type-badges",
          lapply(m$badges, function(b) {
            span(class = "viz-type-badge", icon(b[[1]]), span(b[[2]]))
          })
        )
      )
    })

    # Right column, "What it shows": the capabilities list for the picked type.
    # The sibling "How to read it" view is the glossary below; the toggle in
    # .creator_ui swaps between them client-side so neither re-renders on the
    # switch, only on a plot-type change.
    output$detail_shows <- renderUI({
      m <- visualization_plot$plot_type_meta[[input$plot_type %||% "MST"]]
      req(m)
      tags$ul(
        class = "viz-type-tech",
        lapply(m$shows, function(t) tags$li(t))
      )
    })

    # Right column, "How to read it": the term -> definition glossary for the
    # picked type (allelic distance, cluster thresholds, the AMR gene-call
    # tiers, and so on), from the engine registry.
    output$detail_reading <- renderUI({
      m <- visualization_plot$plot_type_meta[[input$plot_type %||% "MST"]]
      req(m)
      tags$dl(
        class = "viz-type-reading",
        lapply(names(m$reading), function(k) {
          tagList(tags$dt(k), tags$dd(m$reading[[k]]))
        })
      )
    })

    # What the next created tab will be bound to, when the dashboard sent the
    # user here from an Analysis.
    output$preset_info <- renderUI({
      p <- pending_preset()
      if (is.null(p) || is.null(p$analysis_name)) {
        return(NULL)
      }
      div(
        class = "small text-info mb-2",
        icon("link"),
        sprintf(" Will be saved into '%s'", p$analysis_name)
      )
    })

    # "Initiate plot", greyed out while the loaded database is too small for the
    # picked type or the tab limit is reached. At the limit a tooltip says why;
    # it wraps the button because a disabled button takes no pointer events.
    output$initiate_button <- renderUI({
      full <- at_capacity()
      btn <- actionButton(
        ns("initiate"),
        "Initiate plot",
        icon = icon("plus"),
        class = "btn-primary btn-lg w-100"
      )
      if (full || viz_isolate_n() < min_isolates_for(input$plot_type)) {
        btn <- tagAppendAttributes(btn, disabled = NA)
      }
      if (!full) {
        return(btn)
      }
      tooltip(
        div(btn),
        sprintf(
          "Limit reached: %d plots are open. Close a plot tab to create another.",
          .MAX_TABS
        ),
        placement = "top"
      )
    })

    output$min_isolates_hint <- renderUI({
      if (at_capacity()) {
        return(div(
          class = "small text-warning mt-2",
          icon("triangle-exclamation"),
          sprintf(
            " %d plots are open, the maximum. Close a plot tab to create another.",
            .MAX_TABS
          )
        ))
      }
      need <- min_isolates_for(input$plot_type)
      have <- viz_isolate_n()
      if (have >= need) {
        return(NULL)
      }
      div(
        class = "small text-warning mt-2",
        icon("triangle-exclamation"),
        sprintf(
          " Needs at least %d isolate%s in the database (found %d).",
          need, if (need == 1L) "" else "s", have
        )
      )
    })

    observeEvent(input$initiate, {
      pt <- input$plot_type
      req(pt)

      # Block plot creation on a database that cannot support the chosen view:
      # MST and Tree need at least three isolates, the other views at least one.
      # The "Initiate plot" button is already disabled in this state; this is the
      # guard for anything that reaches the handler regardless.
      need <- min_isolates_for(pt)
      have <- viz_isolate_n()
      if (have < need) {
        showNotification(
          sprintf(
            "A %s plot needs at least %d isolate%s in the database (found %d).",
            pt, need, if (need == 1L) "" else "s", have
          ),
          type = "warning",
          duration = 6
        )
        return()
      }

      # A field still holding a suggestion is given the current one, not the
      # one on screen, which can be a beat behind: a saved plot reopened from
      # the dashboard may have taken that name since it was offered.
      name <- trimws(input$plot_name %||% "")
      if (holds_suggestion(name)) {
        name <- suggested_name()
      }

      tid <- create_tab(pt, name, preset = isolate(pending_preset()))
      # Refused at the tab limit, the Analysis preset stays for the next try.
      if (is.null(tid)) {
        return()
      }
      pending_preset(NULL)

      # Ready the form for the next plot, typed name or not. Read past the new
      # tab, which taken_plot_names() only sees once recomputed here.
      offer_name(.next_plot_name(pt, taken_plot_names()))
    })

    # ------------------------------------------------------- closing -------
    observeEvent(input$close_tab, {
      tid <- input$close_tab
      entry <- isolate(tabs())[[tid]]
      req(entry)

      if (!isTRUE(entry$handle$dirty())) {
        return(close_tab(tid))
      }

      closing_tab(tid)
      showModal(div(
        class = "unsaved-plot-modal",
        modalDialog(
          title = "Unsaved plot",
          sprintf(
            "'%s' has not been saved and will be lost.",
            entry$handle$name()
          ),
          footer = tagList(
            modalButton("Cancel"),
            actionButton(
              ns("close_discard"),
              "Close anyway",
              class = "btn-danger"
            ),
            actionButton(
              ns("close_save"),
              "Save and close",
              class = "btn-primary"
            )
          ),
          easyClose = TRUE
        )
      ))
    })

    observeEvent(input$close_discard, {
      removeModal()
      tid <- isolate(closing_tab())
      closing_tab(NULL)
      req(tid)
      close_tab(tid)
    })

    observeEvent(input$close_save, {
      removeModal()
      tid <- isolate(closing_tab())
      closing_tab(NULL)
      req(tid)
      entry <- isolate(tabs())[[tid]]
      req(entry)
      # Close only once the save has actually completed: the MST and Map
      # thumbnails are rasterised in the browser, so removing the tab's DOM
      # first would store an empty preview.
      #
      # Deferred past the modal we just dismissed: saving over an existing plot
      # raises its own confirmation, and showing a modal while the previous one
      # is still animating out strands the backdrop.
      #
      # On its own tab: a hidden MST or map has no size and cannot be captured.
      shown <- isolate(input$plot_set)
      nav_select("plot_set", selected = tid)
      shinyjs::delay(300, {
        entry$handle$save_now(function(ok) {
          if (isTRUE(ok)) {
            # A browser capture answers in the session of the closed tab.
            shiny::withReactiveDomain(session, {
              close_tab(tid)
              if (!identical(shown, tid)) {
                nav_select("plot_set", selected = shown)
              }
            })
          }
        })
      })
    })

    # --------------------------------------------- dashboard hand-offs -----
    # "Add Plot" for an Analysis: land on the creator form with the Analysis
    # pre-bound, so the user picks a type and a name and the resulting tab is
    # already targeted at it.
    observeEvent(
      launch_ctx(),
      {
        ctx <- launch_ctx()
        req(ctx)
        row <- guard_db(
          "Opening the Analysis",
          analysis_store$get_analysis(db_path(), ctx$analysis_id)
        )
        if (db_failed(row)) {
          return()
        }
        pending_preset(list(
          save_target = paste0("analysis:", ctx$analysis_id),
          analysis_name = if (is.null(row)) NULL else row$name,
          # A restricting Analysis owns the isolate set, so the new plot starts
          # against it rather than against everything.
          selection = if (is.null(row)) {
            NULL
          } else {
            analysis_store$parse_selection(row$isolate_selection)
          }
        ))
        nav_select("plot_set", selected = .NEW_TAB)
        # The preset is kept, so the plot can be created once a tab is closed;
        # the creator form itself shows the limit and keeps Initiate disabled.
        if (isolate(at_capacity())) {
          notify_tab_limit()
        }
      },
      ignoreInit = TRUE
    )

    # Reopen a saved plot: select the tab if that plot is already on screen,
    # otherwise create one restored from its snapshot.
    observeEvent(
      open_ctx(),
      {
        ctx <- open_ctx()
        req(ctx)
        row <- guard_db(
          "Opening the saved plot",
          analysis_store$get_plot(db_path(), ctx$plot_id)
        )
        if (db_failed(row) || is.null(row)) {
          return()
        }

        existing <- find_tab_by_plot(ctx$plot_id)
        if (!is.null(existing)) {
          nav_select("plot_set", selected = existing)
          return()
        }
        # Checked before the snapshot is read so a refused reopen does not also
        # raise the selection-changed warning below.
        if (isolate(at_capacity())) {
          notify_tab_limit()
          return()
        }

        snap <- tryCatch(
          parse_json(row$inputs_json, simplifyVector = TRUE),
          error = or_log("Reading a saved plot")
        )
        if (
          !is.list(snap) ||
            !isTRUE((snap$plot_type %||% "MST") %in% visualization_plot$plot_types)
        ) {
          showNotification("This saved plot cannot be read.", type = "error")
          return()
        }

        # A static Analysis selection overrides the plot's own snapshot, so
        # every plot in the Analysis stays on the same isolate set.
        arow <- guard_db(
          "Opening the saved plot",
          analysis_store$get_analysis(db_path(), row$analysis_id)
        )
        if (db_failed(arow)) {
          return()
        }
        astatic <- if (is.null(arow)) {
          NULL
        } else {
          analysis_store$parse_selection(arow$isolate_selection)
        }
        pool <- store$isolates()
        shown <- intersect(plot_isolates(row), pool)
        changes <- plot_changes(
          row,
          if (is.null(astatic)) pool else intersect(astatic, pool),
          store$state,
          !is.null(astatic)
        )
        req_open <- list(
          row = row,
          snap = snap,
          selection = astatic %||% snap$selection,
          shown = shown,
          changes = changes
        )

        # "All isolates" means others than it did when the plot was saved. Which
        # of the two the user wants to see is not ours to guess.
        if (
          is.null(req_open$selection) &&
            length(shown) &&
            !setequal(shown, pool)
        ) {
          pending_open(req_open)
          showModal(div(class = "data-changed-modal", modalDialog(
            title = "Data changed",
            tags$p("Since this plot was saved:"),
            tags$ul(lapply(changes, tags$li)),
            footer = tagList(
              modalButton("Cancel"),
              actionButton(
                ns("open_current"),
                sprintf("Use all %d isolates", length(pool))
              ),
              actionButton(
                ns("open_saved"),
                sprintf("Use the %d saved isolates", length(shown)),
                class = "btn-primary"
              )
            ),
            easyClose = TRUE
          )))
          return()
        }

        if (length(changes)) {
          showNotification(
            tagList(
              tags$strong("Data changed since this plot was saved."),
              tags$ul(lapply(changes, tags$li)),
              "It is drawn from the current data and may look different."
            ),
            type = "warning",
            duration = 12
          )
        }
        open_saved_plot(req_open, req_open$selection)
      },
      ignoreInit = TRUE
    )

    # A saved plot waiting for the answer to the question above.
    pending_open <- reactiveVal(NULL)

    observeEvent(input$open_saved, {
      removeModal()
      p <- pending_open()
      req(p)
      open_saved_plot(p, p$shown)
    })

    observeEvent(input$open_current, {
      removeModal()
      p <- pending_open()
      req(p)
      open_saved_plot(p, NULL)
    })

    open_saved_plot <- function(p, selection) {
      # list(NULL) keeps the element, so "all isolates" stays spelled out.
      p$snap["selection"] <- list(selection)
      create_tab(
        p$snap$plot_type %||% "MST",
        p$row$name,
        preset = list(
          save_target = paste0("plot:", p$row$id),
          plot_id = p$row$id,
          snapshot = p$snap
        )
      )
    }

    # Plot tabs holding a plot not saved to an Analysis; main.R names them
    # when asking before the database is closed.
    unsaved_plots <- reactive({
      sum(vapply(tabs(), function(e) isTRUE(e$handle$dirty()), logical(1)))
    })

    list(unsaved_plots = unsaved_plots)
  })
}
