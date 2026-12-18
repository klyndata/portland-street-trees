# Links between Jake Klyn's portfolio apps. Same file in every app; edit URLs here only.
# Set PORTFOLIO_LOCAL=1 to point at local copies while previewing on this Mac.
portfolio_urls <- if (identical(Sys.getenv("PORTFOLIO_LOCAL"), "1")) {
  list(portfolio  = "http://127.0.0.1:7463/",
       revenue    = "http://127.0.0.1:7461/",
       enrollment = "http://127.0.0.1:7462/",
       species    = "https://jakeklyn.shinyapps.io/species-explorer/",
       trees      = "http://127.0.0.1:7466/",
       film       = "https://jakeklyn-film.softshoulder-site.workers.dev/")
} else {
  list(portfolio  = "https://jakeklyn.com/",
       revenue    = "https://jakeklyn.shinyapps.io/revenue-forecast/",
       enrollment = "https://jakeklyn.shinyapps.io/enrollment-report/",
       species    = "https://jakeklyn.shinyapps.io/species-explorer/",
       trees      = "https://jakeklyn.shinyapps.io/portland-street-trees/",
       film       = "https://film.jakeklyn.com/")
}

portfolio_titles <- c(revenue = "Revenue forecast", enrollment = "Enrollment report", species = "Species Explorer")

# A quiet line for an app's footer, linking the portfolio home and the other apps.
more_work <- function(self) {
  others <- setdiff(names(portfolio_titles), self)
  shiny::div(class = "more-work",
    "More work by Jake Klyn: ",
    shiny::tags$a(href = portfolio_urls$portfolio, "Portfolio"),
    lapply(others, function(k) shiny::tagList(" · ", shiny::tags$a(href = portfolio_urls[[k]], portfolio_titles[[k]]))))
}

# Activity alerts to Jake's phone (visit-alerts Cloudflare Worker). Sends: a visit (once per 30 minutes per
# browser per app), a résumé PDF click, and an "engaged" note once someone has spent 2+ minutes across the apps
# (with the apps they viewed). Open any app once with ?notrack on the end to stop alerts for your own browser.
visit_beacon <- function(app) {
  shiny::tags$script(shiny::HTML(gsub("__APP__", app, visit_js, fixed = TRUE)))
}

visit_js <- '(function(){try{
var APP="__APP__",E="https://visit-alerts.softshoulder-site.workers.dev/visit",s=localStorage,now=Date.now();
if(/[?&]notrack/.test(location.search))s.setItem("visit-ignore","1");
if(s.getItem("visit-ignore")){if(now-(+s.getItem("visit-owner")||0)>36e5){s.setItem("visit-owner",now);navigator.sendBeacon(E,JSON.stringify({app:APP,event:"owner"}));}return;}
var send=function(o){o.app=APP;navigator.sendBeacon(E,JSON.stringify(o));};
var t=null;try{t=JSON.parse(s.getItem("visit-trail"));}catch(e){}
var vc=null;try{vc=JSON.parse(s.getItem("visit-count"));}catch(e){}if(!vc)vc={n:0,first:now};
if(!t||now-t.last>18e5){t={last:now,secs:0,views:[],sent:""};vc.n++;s.setItem("visit-count",JSON.stringify(vc));}
if(t.views.indexOf(APP)<0)t.views.push(APP);
t.last=now;s.setItem("visit-trail",JSON.stringify(t));
var k="visit:"+APP;
if(now-(+s.getItem(k)||0)>18e5){s.setItem(k,now);send({ref:document.referrer,page:location.pathname,visits:vc.n,first:vc.first});}
document.addEventListener("click",function(e){var a=e.target.closest&&e.target.closest("a[href$=\'.pdf\']");if(a)send({event:"resume"});},true);
var since=document.visibilityState==="visible"?Date.now():0;
var flush=function(){var n=Date.now();if(since){t.secs+=(n-since)/1000;since=0;}t.last=n;
var st=t.secs>=120?"e":"";if(st&&st!==t.sent){t.sent=st;send({event:"engaged",secs:Math.round(t.secs),views:t.views});}
s.setItem("visit-trail",JSON.stringify(t));};
document.addEventListener("visibilitychange",function(){if(document.visibilityState==="hidden")flush();else{since=Date.now();try{var f=JSON.parse(s.getItem("visit-trail"));if(f)t=f;}catch(e){}}});
window.addEventListener("pagehide",flush);
}catch(e){}})();'
