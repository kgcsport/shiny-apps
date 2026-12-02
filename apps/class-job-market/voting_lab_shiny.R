# Shiny integration for voting_lab.R.
voting_scope_roster_query <- function(con, course, sections) {
  sections <- trimws(as.character(sections)); sections <- sections[nzchar(sections)]
  sql <- "SELECT DISTINCT u.user_id,u.display_name,u.course,u.section FROM users u LEFT JOIN user_environments ue ON LOWER(ue.user_id)=LOWER(u.user_id) WHERE COALESCE(u.active,1)=1 AND COALESCE(u.is_admin,0)=0 AND COALESCE(u.is_demo,0)=0 AND (LOWER(COALESCE(ue.course,''))=LOWER(?) OR (ue.user_id IS NULL AND LOWER(COALESCE(u.course,''))=LOWER(?)))"
  params <- list(course,course)
  if (length(sections)) {
    sql <- paste0(sql," AND LOWER(COALESCE(ue.section,u.section,'')) IN (",paste(rep("?",length(sections)),collapse=","),")")
    params <- c(params,as.list(tolower(sections)))
  }
  DBI::dbGetQuery(con,paste0(sql," ORDER BY u.display_name,u.user_id"),params=params)
}

voting_dashboard_ui <- function(con, game_id) {
  rounds <- DBI::dbGetQuery(con,"SELECT * FROM voting_rounds WHERE game_id=? AND status='revealed' ORDER BY round_id",params=list(game_id))
  if (!nrow(rounds)) return(shiny::div(class="alert alert-secondary","Reveal at least one round to build the comparison dashboard."))
  options <- DBI::dbGetQuery(con,"SELECT option_id,label FROM voting_options WHERE game_id=? ORDER BY display_order",params=list(game_id)); opt <- setNames(options$label,options$option_id)
  info <- c(pairwise="Relative preference",sequential_agenda="Relative preference and agenda dependence",plurality="First choice",irv="Complete ordering",approval="Acceptability threshold",negative="Strong opposition")
  rows <- lapply(seq_len(nrow(rounds)),function(i){b<-voting_round_result(con,rounds$round_id[i]);w<-paste(opt[as.character(b$result$winner)],collapse=" / ");if(isTRUE(b$result$tie))w<-paste("Tie:",w);shiny::tags$tr(shiny::tags$td(rounds$title[i]),shiny::tags$td(voting_method_label(rounds$method[i])),shiny::tags$td(w),shiny::tags$td(info[[rounds$method[i]]]))})
  shiny::div(class="voting-projector",shiny::tags$h3("Voting Lab · Results comparison"),shiny::tags$table(class="table table-striped",shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Voting rule"),shiny::tags$th("Method"),shiny::tags$th("Winner"),shiny::tags$th("Information elicited"))),shiny::tags$tbody(rows)),shiny::tags$blockquote(shiny::tags$strong("The voters and their assigned preferences did not change. The institution changed the collective outcome.")))
}

voting_strategic_ui <- function(con, round_id) {
  round <- DBI::dbGetQuery(con,"SELECT source_round_id,game_id FROM voting_rounds WHERE round_id=?",params=list(round_id))
  cmp <- voting_strategic_comparison(con,round_id)
  source <- voting_round_result(con,round$source_round_id[1])
  replay <- voting_round_result(con,round_id)
  opt <- setNames(replay$options$label,replay$options$option_id)
  group_labels <- voting_get_role_labels(con,round$game_id[1])
  winner <- function(bundle) {
    result <- bundle$result
    paste0(if(isTRUE(result$tie)) "Tie: " else "",paste(opt[as.character(result$winner)],collapse=" / "))
  }
  distributions <- function(id,label) {
    d <- DBI::dbGetQuery(con,"SELECT ballot_json,COUNT(*) ballots FROM voting_ballots WHERE round_id=? GROUP BY ballot_json ORDER BY ballots DESC",params=list(id))
    if(!nrow(d)) return(NULL)
    lapply(seq_len(nrow(d)),function(i) shiny::tags$tr(shiny::tags$td(label),shiny::tags$td(d$ballot_json[i]),shiny::tags$td(d$ballots[i])))
  }
  by_type <- if(nrow(cmp$by_type)) paste(vapply(seq_len(nrow(cmp$by_type)),function(j) {
    z <- cmp$by_type$changed[j,]
    type <- cmp$by_type$voter_type[j]
    sprintf("%s (Type %s) %d/%d",group_labels[[type]],type,z["changed"],z["total"])
  },character(1)),collapse=" · ") else "No matched ballots"
  shiny::div(class="voting-strategic",
    shiny::tags$p(sprintf("Changed ballots: %d of %d (%.1f%%)",cmp$changed,cmp$total,cmp$percent)),
    shiny::tags$p("Winner: sincere ",winner(source)," · strategic ",winner(replay)),
    shiny::tags$p("Changes by group: ",by_type),
    shiny::tags$strong("Aggregate ballot distributions"),
    shiny::tags$table(class="table table-sm",shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Round"),shiny::tags$th("Anonymous ballot"),shiny::tags$th("Count"))),shiny::tags$tbody(distributions(round$source_round_id[1],"Sincere"),distributions(round_id,"Strategic"))))
}

voting_lab_css <- function() shiny::tags$style(shiny::HTML(".voting-notice{background:#eef6ff;border:1px solid #9fc5ee;border-radius:7px;padding:.75rem;margin-bottom:1rem}.voting-role{background:#fff8e1;border-left:4px solid #951829;padding:.75rem 1rem;margin:.75rem 0}.voting-admin{border-top:1px solid #ddd;padding-top:1rem}.voting-round{border:1px solid #ddd;border-radius:8px;padding:.75rem;margin:.6rem 0}.voting-result-card{border:2px solid #951829;border-radius:10px;padding:1rem;margin:.8rem 0}.voting-winner{font-size:1.2rem;color:#176b3a}.voting-tie{font-size:1.2rem;color:#9a5b00}.voting-projector{font-size:1.1rem;padding:1rem;border:3px solid #951829;border-radius:12px}.voting-projector blockquote{font-size:1.35rem;border-left:5px solid #951829;padding:.8rem}.voting-cycle{font-size:1.5rem;font-weight:700;text-align:center;padding:1rem;background:#fff3cd}.voting-actions{display:flex;gap:.4rem;flex-wrap:wrap}.voting-strategic{background:#f5edff;border:1px solid #c8a8ef;border-radius:7px;padding:.7rem}"))

voting_lab_server <- function(input, output, session, rv, get_con, db_query, db_exec,current_scope_key,scoped_course,scoped_sections,db_poll=shiny::reactivePoll) {
  voting_lab_init(get_con()); version <- shiny::reactiveVal(0L); bump <- function() version(version()+1L)
  poll_value <- function() TRUE
  game_state <- db_poll(1000L,session,function(){
    x<-db_query("SELECT game_id,status,updated_at FROM voting_games WHERE scope_key=? AND status<>'archived' ORDER BY game_id DESC LIMIT 1",list(current_scope_key()))
    if(nrow(x))paste(x$game_id[1],x$status[1],x$updated_at[1],sep="|") else "none"
  },poll_value)
  round_state <- db_poll(1000L,session,function(){
    x<-db_query("SELECT r.round_id,r.status,r.updated_at FROM voting_rounds r JOIN voting_games g ON g.game_id=r.game_id WHERE g.scope_key=? AND g.status<>'archived' ORDER BY r.round_id",list(current_scope_key()))
    if(nrow(x))paste(x$round_id,x$status,x$updated_at,collapse="|") else "none"
  },poll_value)
  ballot_state <- db_poll(1000L,session,function(){
    if(!isTRUE(rv$is_admin)||isTRUE(rv$impersonating))return(-1L)
    x<-db_query("SELECT COUNT(*) n FROM voting_ballots b JOIN voting_rounds r ON r.round_id=b.round_id JOIN voting_games g ON g.game_id=r.game_id WHERE g.scope_key=? AND g.status<>'archived' AND r.status='open'",list(current_scope_key()))
    as.integer(x$n[1]%||%0L)
  },poll_value)
  instructor <- function() isTRUE(rv$is_admin) && !isTRUE(rv$impersonating)
  game <- function(){version();x<-db_query("SELECT * FROM voting_games WHERE scope_key=? AND status<>'archived' ORDER BY game_id DESC LIMIT 1",list(current_scope_key()));if(nrow(x))x[1,,drop=FALSE] else data.frame()}
  options <- function(id) db_query("SELECT * FROM voting_options WHERE game_id=? ORDER BY display_order",list(id))
  role_labels <- function(id) voting_get_role_labels(get_con(),id)
  roster <- function() voting_scope_roster_query(get_con(),scoped_course(),scoped_sections())
  rounds <- function(id) db_query("SELECT r.*,COUNT(b.student_id) submitted FROM voting_rounds r LEFT JOIN voting_ballots b ON b.round_id=r.round_id WHERE r.game_id=? GROUP BY r.round_id ORDER BY r.round_id DESC",list(id))
  act <- function(expr,msg=NULL) tryCatch({z<-force(expr);bump();if(!is.null(msg))shiny::showNotification(msg,type="message");z},error=function(e){shiny::showNotification(conditionMessage(e),type="error");NULL})

  output$voting_round_fields <- shiny::renderUI({g<-game();if(!nrow(g))return(NULL);o<-options(g$game_id[1]);pairs<-c(paste(o$option_id[c(1,2)],collapse="|"),paste(o$option_id[c(2,3)],collapse="|"),paste(o$option_id[c(3,1)],collapse="|"));labels<-c(paste(o$label[c(1,2)],collapse=" vs "),paste(o$label[c(2,3)],collapse=" vs "),paste(o$label[c(3,1)],collapse=" vs "));if((input$voting_new_method%||%"pairwise")=="pairwise")shiny::selectInput("voting_pair","Pairwise contest",setNames(pairs,labels)) else if(input$voting_new_method=="sequential_agenda")shiny::tagList(shiny::selectInput("voting_agenda_pair","First contest",setNames(pairs,labels)),shiny::tags$p("The remaining proposal faces the first winner."))})

  output$voting_student_panel <- shiny::renderUI({
    req(rv$authed);game_state();round_state();version();g<-game();if(!nrow(g))return(shiny::div(class="no-game","No voting game is currently open."));role<-db_query("SELECT * FROM voting_roles WHERE game_id=? AND LOWER(student_id)=LOWER(?)",list(g$game_id[1],rv$user_id));if(!nrow(role))return(shiny::tagList(shiny::div(class="voting-notice",VOTING_LAB_NOTICE),shiny::div(class="no-game","No voting game is currently open.")))
    o<-options(g$game_id[1]);labs<-setNames(o$label,o$option_id);pref<-as.integer(unlist(jsonlite::fromJSON(role$preference_json[1],simplifyVector=FALSE)));type<-role$voter_type[1];group<-role_labels(g$game_id[1])[[type]];rr<-rounds(g$game_id[1]);open<-rr[rr$status=="open",,drop=FALSE];base<-shiny::tagList(shiny::div(class="voting-notice",VOTING_LAB_NOTICE),shiny::div(class="voting-role",shiny::tags$strong(paste0("Your voter group: ",group," (Type ",type,")")),shiny::tags$br(),"Assigned preference: ",paste(labs[as.character(pref)],collapse=" > ")))
    if(!nrow(open))return(shiny::tagList(base,shiny::div(class="no-game","No voting game is currently open."),voting_dashboard_ui(get_con(),g$game_id[1])))
    r<-open[1,];agenda<-jsonlite::fromJSON(r$agenda_json[1],simplifyVector=FALSE);old<-db_query("SELECT ballot_json FROM voting_ballots WHERE round_id=? AND LOWER(student_id)=LOWER(?)",list(r$round_id[1],rv$user_id));prev<-if(nrow(old))jsonlite::fromJSON(old$ballot_json[1],simplifyVector=FALSE) else list();choices<-setNames(o$option_id,o$label)
    ballot<-switch(r$method[1],pairwise={p<-as.integer(unlist(agenda$pair));shiny::radioButtons("voting_choice","Choose one:",setNames(p,labs[as.character(p)]),selected=as.character(prev$choice%||%character(0)))},plurality=shiny::radioButtons("voting_choice","Choose one:",choices,selected=as.character(prev$choice%||%character(0))),approval=shiny::checkboxGroupInput("voting_approved","Approve one or more:",choices,selected=as.character(unlist(prev$approved%||%integer(0)))),negative=shiny::radioButtons("voting_against","Vote against one:",choices,selected=as.character(prev$against%||%character(0))),{rank<-unlist(prev$ranking%||%integer(0));shiny::tagList(shiny::selectInput("voting_rank_1","First choice",c("Choose"="",choices),selected=rank[1]%||%""),shiny::selectInput("voting_rank_2","Second choice",c("Choose"="",choices),selected=rank[2]%||%""),shiny::selectInput("voting_rank_3","Third choice",c("Choose"="",choices),selected=rank[3]%||%""))})
    shiny::tagList(base,shiny::tags$h4(r$title[1]),if(r$strategic[1]==1L)shiny::div(class="voting-strategic","You may now vote strategically. Your objective is to obtain the best possible outcome for your assigned voter group."),ballot,shiny::actionButton("voting_submit_ballot",if(nrow(old))"Revise ballot" else "Submit ballot",class="btn btn-primary"),if(nrow(old))shiny::div(class="alert alert-success","Ballot saved. You may revise it until the round closes."))
  })

  shiny::observeEvent(input$voting_submit_ballot,{req(rv$authed,!rv$is_admin||rv$impersonating);g<-game();rr<-rounds(g$game_id[1]);r<-rr[rr$status=="open",,drop=FALSE];req(nrow(r));b<-switch(r$method[1],pairwise=list(choice=input$voting_choice),plurality=list(choice=input$voting_choice),approval=list(approved=input$voting_approved),negative=list(against=input$voting_against),list(ranking=c(input$voting_rank_1,input$voting_rank_2,input$voting_rank_3)));act(voting_submit_ballot(get_con(),r$round_id[1],rv$user_id,b),"Ballot saved. You may revise it until the round closes.")})

  output$voting_instructor_panel <- shiny::renderUI({
    req(rv$authed);game_state();round_state();version();if(!instructor())return(NULL);g<-game();students<-roster();if(!nrow(g))return(shiny::div(class="voting-admin",shiny::tags$h4("Instructor setup"),shiny::textInput("voting_game_title","Game title","Voting Lab"),shiny::actionButton("voting_create_game","Create seeded game",class="btn btn-primary")))
    o<-options(g$game_id[1]);rr<-rounds(g$game_id[1]);shares<-voting_default_role_shares();labels<-role_labels(g$game_id[1]);prefs<-voting_role_preferences(o$option_id);pref_text<-vapply(prefs,function(p)paste(o$label[match(p,o$option_id)],collapse=" > "),character(1));draft<-NULL
    if(g$status[1]=="draft"){
      group_column<-function(type)shiny::column(4,shiny::textInput(paste0("voting_label_",type),paste("Group",type,"name"),unname(labels[[type]])),shiny::tags$p(class="text-muted",paste("Preference:",pref_text[[type]])),shiny::numericInput(paste0("voting_share_",type),"Share (%)",unname(shares[[type]]),min=0,max=100,step=1))
      draft<-shiny::tagList(shiny::tags$h5("1. Proposals"),shiny::fluidRow(shiny::column(4,shiny::textInput("voting_option_1","Proposal 1",o$label[1])),shiny::column(4,shiny::textInput("voting_option_2","Proposal 2",o$label[2])),shiny::column(4,shiny::textInput("voting_option_3","Proposal 3",o$label[3]))),shiny::actionButton("voting_save_options","Save names",class="btn btn-outline-primary"),shiny::tags$h5("2. Name and publish voter groups"),shiny::tags$p(sprintf("%d eligible students. Set percentage shares totaling 100%%; assignments are rounded to the roster size.",nrow(students))),shiny::fluidRow(lapply(c("A","B","C"),group_column)),shiny::uiOutput("voting_share_feedback"),shiny::actionButton("voting_publish_roles","Publish group assignments",class="btn btn-success"))
    }
    group_summary<-if(g$status[1]!="draft")shiny::div(class="voting-role",shiny::tags$strong("Voter groups"),shiny::tags$ul(lapply(c("A","B","C"),function(type)shiny::tags$li(sprintf("%s (Type %s): %s",labels[[type]],type,pref_text[[type]])))))
    setup<-if(g$status[1]!="draft")shiny::tagList(shiny::tags$h5("Open a voting round"),shiny::textInput("voting_round_title","Round title","Class vote"),shiny::selectInput("voting_new_method","Voting method",c("Pairwise comparison"="pairwise","Sequential agenda"="sequential_agenda","Plurality"="plurality","Ranked-choice voting"="irv","Approval voting"="approval","Negative voting"="negative")),shiny::uiOutput("voting_round_fields"),shiny::checkboxInput("voting_strategic","Strategic replay",FALSE),if(isTRUE(input$voting_strategic)){src<-rr[rr$status=="revealed"&rr$method==(input$voting_new_method%||%"pairwise"),,drop=FALSE];shiny::selectInput("voting_source_round","Sincere source round",setNames(src$round_id,src$title))},shiny::actionButton("voting_open_round","Open round",class="btn btn-success"))
    cards<-if(nrow(rr))lapply(seq_len(nrow(rr)),function(i){r<-rr[i,];buttons<-switch(r$status,open=shiny::tags$button(class="btn btn-warning btn-sm",onclick=sprintf("Shiny.setInputValue('voting_round_action',{round_id:%d,action:'close',nonce:Math.random()},{priority:'event'});",r$round_id),"Close round"),closed=shiny::tagList(shiny::tags$button(class="btn btn-outline-primary btn-sm",onclick=sprintf("Shiny.setInputValue('voting_round_action',{round_id:%d,action:'reopen',nonce:Math.random()},{priority:'event'});",r$round_id),"Reopen"),shiny::tags$button(class="btn btn-danger btn-sm",onclick=sprintf("Shiny.setInputValue('voting_round_action',{round_id:%d,action:'reveal',nonce:Math.random()},{priority:'event'});",r$round_id),"Reveal aggregate results")),NULL);extra<-if(r$status[1]=="revealed"&&r$strategic[1]==1L)voting_strategic_ui(get_con(),r$round_id[1]) else NULL;shiny::div(class="voting-round",shiny::tags$strong(r$title)," · ",voting_method_label(r$method)," · ",toupper(r$status),if(r$status!="open")shiny::tags$p(sprintf("%d of %d ballots submitted",r$submitted,nrow(students))),shiny::div(class="voting-actions",buttons),if(r$status=="revealed")voting_result_ui(voting_round_result(get_con(),r$round_id)),extra)})
    cycle_ui<-NULL;pw<-rr[rr$status=="revealed"&rr$method=="pairwise",,drop=FALSE];if(nrow(pw)){parts<-lapply(pw$round_id,function(id){b<-voting_round_result(get_con(),id);list(result=b$result,agenda=jsonlite::fromJSON(b$round$agenda_json,simplifyVector=FALSE))});cy<-voting_cycle(parts,o$option_id);if(cy$found)cycle_ui<-shiny::div(class="voting-cycle",paste(o$label[match(cy$path,o$option_id)],collapse=" → "))}
    shiny::div(class="voting-admin",shiny::tags$h4(paste("Instructor ·",g$title[1])),shiny::tags$p("State: ",shiny::tags$strong(g$status[1])),draft,group_summary,if(g$status[1]!="draft")shiny::uiOutput("voting_live_submission_counts"),setup,shiny::tags$hr(),cycle_ui,cards,shiny::tags$hr(),voting_dashboard_ui(get_con(),g$game_id[1]),shiny::tags$button(class="btn btn-outline-danger",onclick="if(confirm('Archive this game? Ballots remain recoverable.'))Shiny.setInputValue('voting_archive_game',Math.random(),{priority:'event'});","Archive / reset game"))
  })

  output$embedded_voting_lab<-shiny::renderUI({req(rv$authed);shiny::tagList(voting_lab_css(),shiny::uiOutput("voting_student_panel"),shiny::uiOutput("voting_instructor_panel"))})
  output$voting_live_submission_counts<-shiny::renderUI({
    req(rv$authed,instructor());game_state();round_state();ballot_state();version()
    g<-game();if(!nrow(g))return(NULL);rr<-rounds(g$game_id[1]);open<-rr[rr$status=="open",,drop=FALSE]
    if(!nrow(open))return(NULL)
    shiny::div(class="alert alert-info",sprintf("Live submissions: %d of %d",open$submitted[1],nrow(roster())))
  })
  output$voting_share_feedback<-shiny::renderUI({
    req(rv$authed,instructor());g<-game();req(nrow(g),g$status[1]=="draft")
    shares<-c(A=input$voting_share_A,B=input$voting_share_B,C=input$voting_share_C)
    counts<-tryCatch(voting_shares_to_counts(shares,nrow(roster())),error=identity)
    if(inherits(counts,"error"))return(shiny::div(class="alert alert-danger",conditionMessage(counts)))
    note<-sprintf("Projected players: A %d · B %d · C %d",counts[["A"]],counts[["B"]],counts[["C"]])
    if(voting_majority_warning(counts))shiny::div(class="alert alert-warning",note,". One group has at least half the voters, which may eliminate the intended Condorcet cycle.") else shiny::div(class="text-muted",note)
  })
  shiny::observeEvent(input$voting_create_game,{req(instructor());act(voting_create_game(get_con(),current_scope_key(),scoped_course(),scoped_sections(),trimws(input$voting_game_title%||%"Voting Lab"),rv$user_id),"Seeded Voting Lab created.")})
  shiny::observeEvent(input$voting_save_options,{req(instructor());g<-game();act(voting_save_options(get_con(),g$game_id[1],c(input$voting_option_1,input$voting_option_2,input$voting_option_3)),"Proposal names saved.")})
  shiny::observeEvent(input$voting_publish_roles,{req(instructor());g<-game();s<-roster();shares<-c(A=input$voting_share_A,B=input$voting_share_B,C=input$voting_share_C);act(voting_assign_roles(get_con(),g$game_id[1],s$user_id,voting_shares_to_counts(shares,nrow(s)),role_labels=c(A=input$voting_label_A,B=input$voting_label_B,C=input$voting_label_C)),"Voter group assignments published.")})
  shiny::observeEvent(input$voting_open_round,{req(instructor());g<-game();o<-options(g$game_id[1]);m<-input$voting_new_method;a<-list();if(m=="pairwise")a$pair<-as.integer(strsplit(input$voting_pair,"|",fixed=TRUE)[[1]]);if(m=="sequential_agenda"){a$first_pair<-as.integer(strsplit(input$voting_agenda_pair,"|",fixed=TRUE)[[1]]);a$remaining<-setdiff(o$option_id,a$first_pair)[1]};act(voting_open_round(get_con(),g$game_id[1],m,trimws(input$voting_round_title%||%voting_method_label(m)),a,isTRUE(input$voting_strategic),as.integer(input$voting_source_round%||%NA)),"Voting round opened.")})
  shiny::observeEvent(input$voting_round_action,{req(instructor());x<-input$voting_round_action;id<-as.integer(x$round_id);act(switch(x$action,close=voting_close_round(get_con(),id),reopen=voting_reopen_round(get_con(),id),reveal=voting_reveal_round(get_con(),id),stop("Unknown action.")),paste("Round",x$action,"complete."))})
  shiny::observeEvent(input$voting_archive_game,{req(instructor());g<-game();act({n<-db_exec("UPDATE voting_games SET status='archived',archived_at=CURRENT_TIMESTAMP,updated_at=CURRENT_TIMESTAMP WHERE game_id=? AND scope_key=?",list(g$game_id[1],current_scope_key()));if(n!=1L)stop("Could not archive game.");TRUE},"Voting game archived; you can create a fresh game.")})
  invisible(TRUE)
}
