// www/i18n.js
// Handles dynamic RTL direction switching, input placeholders, search helpers, and sidebar navigation

$(document).on('shiny:connected', function() {
  Shiny.addCustomMessageHandler('set_direction', function(dir) {
    if (dir === 'rtl') {
      $('html').attr('dir', 'rtl');
      $('body').attr('dir', 'rtl');
      $('.modal').attr('dir', 'rtl');
    } else {
      $('html').attr('dir', 'ltr');
      $('body').attr('dir', 'ltr');
      $('.modal').attr('dir', 'ltr');
    }
  });

  Shiny.addCustomMessageHandler('update_search_placeholder', function(placeholderText) {
    $('#global_search').attr('placeholder', placeholderText);
  });

  Shiny.addCustomMessageHandler('clear_search_input', function(msg) {
    var $el = $('#global_search');
    $el.val('');
    if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      Shiny.setInputValue('global_search', '', {priority: 'event'});
    }
    $el.trigger('input').trigger('change');
  });

  Shiny.addCustomMessageHandler('sync_sidebar_active', function(tabVal) {
    $('.sidebar-nav-btn').removeClass('active');
    $('.sidebar-nav-btn[data-tab="' + tabVal + '"]').addClass('active');
    // Close mobile sidebar after selection
    $('.app-sidebar').removeClass('sidebar-open');
    $('.sidebar-backdrop').removeClass('show');
    // Trigger resize so Leaflet / Plotly inside newly shown tab renders at full width
    setTimeout(function() {
      window.dispatchEvent(new Event('resize'));
    }, 160);
  });

  // Ensure #global_search always syncs cleanly on input, paste, or Enter
  $(document).on('input change keyup', '#global_search', function() {
    if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      Shiny.setInputValue('global_search', $(this).val());
    }
  });

  // Sidebar tab navigation clicks
  $(document).on('click', '.sidebar-nav-btn', function() {
    var tabVal = $(this).attr('data-tab');
    if (!tabVal) return;
    $('.sidebar-nav-btn').removeClass('active');
    $(this).addClass('active');
    if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
      Shiny.setInputValue('sidebar_nav_click', tabVal, {priority: 'event'});
    }
  });

  // Mobile sidebar toggle
  $(document).on('click', '#btn_mobile_sidebar, .sidebar-backdrop', function() {
    $('.app-sidebar').toggleClass('sidebar-open');
    $('.sidebar-backdrop').toggleClass('show');
  });
});
