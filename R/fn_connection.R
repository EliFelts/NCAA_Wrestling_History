### Lost-connection banner.
###
### A Shiny page only works while its live connection to the R session is up.
### When that connection drops -- the app restarts on a deploy, the laptop
### sleeps, the browser unloads a background tab -- plain Shiny can't resume
### the session: the page just greys out, and DT's server-side tables then
### fail their next sort/page request with a cryptic "DataTables warning ...
### Ajax error" alert. A reload is the only fix, so say so plainly:
###   * on shiny:disconnected, show a banner with a Reload button;
###   * send DataTables errors to the same banner (or the console, while
###     still connected) instead of a blocking alert().
###
### connection_watch_head() -> tags$head(...) for page_navbar(header = ...).

library(htmltools)

connection_watch_head <- function() {
  tags$head(
    tags$style(HTML("
      #conn-lost {
        display: none; position: fixed; left: 50%; top: 4.25rem;
        transform: translateX(-50%); z-index: 2000;
        background: #15171C; color: #F7F5F0; border-radius: 6px;
        padding: .6rem .75rem .6rem 1rem; box-shadow: 0 6px 24px rgba(0,0,0,.25);
        font-size: .95rem; align-items: center; gap: .75rem; max-width: 92vw;
      }
      #conn-lost.show { display: flex; }
      #conn-lost button {
        background: #1F5FBF; color: #fff; border: 0; border-radius: 4px;
        padding: .3rem .8rem; font-weight: 600; cursor: pointer; white-space: nowrap;
      }
    ")),
    tags$script(HTML("
      (function () {
        var disconnected = false;

        function showLost() {
          var el = document.getElementById('conn-lost');
          if (!el) {
            el = document.createElement('div');
            el.id = 'conn-lost';
            el.setAttribute('role', 'alert');
            el.innerHTML =
              '<span>Lost connection to the server (the site may have been ' +
              'updated). Reload to keep going.</span>' +
              '<button type=\"button\">Reload</button>';
            el.querySelector('button').addEventListener('click', function () {
              window.location.reload();
            });
            document.body.appendChild(el);
          }
          el.classList.add('show');
        }

        $(document).on('shiny:disconnected', function () {
          disconnected = true;
          showLost();
        });

        // Replace DataTables' alert() for errors. A failed server request
        // (tech note 7) means the session behind the table is gone.
        $(document).on('preInit.dt', function () {
          var ext = $.fn.dataTable && $.fn.dataTable.ext;
          if (!ext || (ext.errMode && ext.errMode.w620)) return;
          var handler = function (settings, techNote, message) {
            if (disconnected || techNote === 7) {
              showLost();
            } else {
              console.error(message);
            }
          };
          handler.w620 = true;
          ext.errMode = handler;
        });
      })();
    "))
  )
}
