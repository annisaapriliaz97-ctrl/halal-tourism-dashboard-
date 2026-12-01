// www/i18n.js
// Handles dynamic RTL direction switching for Arabic and Urdu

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
});
