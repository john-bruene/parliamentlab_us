// Phone behaviour that CSS cannot do. Desktop is left alone: everything checks onPhone().
(function() {
  var query = window.matchMedia('(max-width: 767px)');
  function onPhone() { return query.matches; }

  // Tells server.R whether to draw the phone charts. The hidden field carries the
  // answer with the very first message, so nothing is drawn twice.
  document.getElementById('phone').value = onPhone() ? 'yes' : '';
  query.addListener(function() {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('phone', onPhone() ? 'yes' : '');
  });

  // A new step starts at its top
  $(document).on('shown.bs.tab', '.navbar-nav a', function() { if (onPhone()) window.scrollTo(0, 0); });

  // Results appear below the settings on a phone, so go there after a run
  $(document).on('click', '#mergeDatasets, #runMCA, #runUMAP, #runKMeans, #runPAM, #runHDBSCAN, #runMetrics, #runRobustness', function() {
    if (!onPhone()) return;
    var target = { runMCA: '.mca_plot_row', runUMAP: '.umap_plot_row', runKMeans: '#clusterPlot',
                   runPAM: '#clusterPlot', runHDBSCAN: '#clusterPlot' }[this.id];
    var el = target ? document.querySelector(target) : $(this).closest('.row').children('.col-sm-8')[0];
    if (!el) return;
    function show() { window.scrollTo({ top: el.getBoundingClientRect().top + window.pageYOffset - 70, behavior: 'smooth' }); }
    show();
    // The page may be too short until the result is there, so look again then
    $(document).one('shiny:idle', function() {
      setTimeout(function() { if (el.getBoundingClientRect().top > 150) show(); }, 400);
    });
  });

  // Choosing from a short list should not bring up the keyboard
  $(document).on('shiny:connected', function() {
    if (onPhone()) $('#congress, #state').next('.selectize-control').find('input').attr('readonly', true);
  });

  // Safari cuts the connection when the app sits in the background for a while.
  // Some hosts show their own message, in which case this one stays away.
  $(document).on('shiny:disconnected', function() {
    setTimeout(function() {
      if (!onPhone() || document.getElementById('ss-connect-dialog') || document.getElementById('phone-reconnect')) return;
      $('<div id="phone-reconnect" role="alertdialog"><div>The connection was paused while you were away.</div>' +
        '<button class="btn btn-primary">Start again</button></div>').appendTo('body')
        .find('button').on('click', function() { location.reload(); }).trigger('focus');
    }, 1500);
  });
})();
