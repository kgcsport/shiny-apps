suppressPackageStartupMessages({library(DBI);library(RSQLite);library(jsonlite)})
`%||%` <- function(a,b) if(is.null(a)||!length(a)||(length(a)==1L&&is.na(a))) b else a
app_dir <- if (dir.exists("apps/class-job-market")) "apps/class-job-market" else "class-job-market"
source(file.path(app_dir, "voting_lab.R"))
source(file.path(app_dir, "voting_lab_shiny.R"))
expect_error <- function(expr, pattern=NULL){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,"error"));if(!is.null(pattern))stopifnot(grepl(pattern,conditionMessage(e),ignore.case=TRUE));invisible(e)}
path<-tempfile(fileext=".sqlite");con<-dbConnect(SQLite(),path);on.exit({dbDisconnect(con);unlink(path)},add=TRUE)
voting_lab_init(con);voting_lab_init(con)
stopifnot(identical(unname(voting_balanced_counts(10)),c(4L,3L,3L)))
stopifnot(identical(unname(voting_default_role_shares()),c(34,33,33)))
stopifnot(identical(unname(voting_shares_to_counts(c(A=34,B=33,C=33),12)),c(4L,4L,4L)))
stopifnot(identical(unname(voting_shares_to_counts(c(A=34,B=33,C=33),13)),c(5L,4L,4L)))
stopifnot(identical(unname(voting_shares_to_counts(c(A=50,B=25,C=25),15)),c(7L,4L,4L)))
expect_error(voting_shares_to_counts(c(A=40,B=30,C=20),12),"100%")
stopifnot(voting_majority_warning(c(A=5,B=3,C=2)))
expect_error(voting_validate_counts(c(A=2,B=2,C=2),7),"add")
# Representative no-stakes tables are snapshots, not dependencies.
for(sql in c("CREATE TABLE token_ledger(id INTEGER PRIMARY KEY,amount REAL)","CREATE TABLE participation_events(id INTEGER PRIMARY KEY,note TEXT)","CREATE TABLE job_assignments(id INTEGER PRIMARY KEY,status TEXT)","CREATE TABLE student_grades(id INTEGER PRIMARY KEY,score REAL)","CREATE TABLE completion_records(id INTEGER PRIMARY KEY,status TEXT)"))dbExecute(con,sql)
dbExecute(con,"INSERT INTO token_ledger VALUES(1,9)");dbExecute(con,"INSERT INTO participation_events VALUES(1,'kept')");dbExecute(con,"INSERT INTO job_assignments VALUES(1,'assigned')");dbExecute(con,"INSERT INTO student_grades VALUES(1,88)");dbExecute(con,"INSERT INTO completion_records VALUES(1,'open')")
snap<-lapply(c("token_ledger","participation_events","job_assignments","student_grades","completion_records"),function(t)dbGetQuery(con,paste("SELECT * FROM",t)));names(snap)<-c("token_ledger","participation_events","job_assignments","student_grades","completion_records")
ids<-sprintf("student-%02d",1:9);gid<-voting_create_game(con,"econ::s01","ECON", "S01","Voting Lab","teacher")
stopifnot(identical(dbGetQuery(con,"SELECT label FROM voting_options ORDER BY display_order")$label,c("Transit","Housing","Highway")))
stopifnot(identical(unname(voting_get_role_labels(con,gid)),c("Type A","Type B","Type C")))
expect_error(voting_validate_role_labels(c(A="NIMBY",B="NIMBY",C="YUPPIE")),"different")
voting_save_options(con,gid,c("Transit","Housing","Highway"));voting_assign_roles(con,gid,ids,c(A=3,B=3,C=3),seed=4,role_labels=c(A="NIMBY",B="YUPPIE",C="Urbanist"))
stopifnot(identical(unname(voting_get_role_labels(con,gid)),c("NIMBY","YUPPIE","Urbanist")))
roles<-dbGetQuery(con,"SELECT * FROM voting_roles ORDER BY student_id");stopifnot(nrow(roles)==9L,!anyDuplicated(roles$student_id),identical(as.integer(table(factor(roles$voter_type, levels=c("A","B","C")))),c(3L,3L,3L)))
opts<-dbGetQuery(con,"SELECT option_id,label FROM voting_options WHERE game_id=? ORDER BY display_order",params=list(gid));T<-opts$option_id[1];H<-opts$option_id[2];W<-opts$option_id[3]
prefs<-setNames(lapply(roles$preference_json,function(x)as.integer(fromJSON(x))),roles$student_id)
expected_prefs<-voting_role_preferences(opts$option_id);for(i in seq_len(nrow(roles)))stopifnot(identical(prefs[[roles$student_id[i]]],expected_prefs[[roles$voter_type[i]]]))
open_submit_reveal<-function(method,title,agenda,ballots){rid<-voting_open_round(con,gid,method,title,agenda);for(uid in names(ballots))voting_submit_ballot(con,rid,uid,ballots[[uid]]);rid}
pair_ballots<-function(pair) setNames(lapply(ids,function(uid){p<-prefs[[uid]];list(choice=pair[which.min(match(pair,p))])}),ids)
pair_results<-list()
for(pair in list(c(T,H),c(H,W),c(W,T))){rid<-open_submit_reveal("pairwise",paste(pair,collapse=" vs "),list(pair=pair),pair_ballots(pair));voting_submit_ballot(con,rid,ids[1],pair_ballots(pair)[[ids[1]]]);stopifnot(dbGetQuery(con,"SELECT COUNT(*) n FROM voting_ballots WHERE round_id=?",params=list(rid))$n==9L);voting_close_round(con,rid);expect_error(voting_submit_ballot(con,rid,ids[1],list(choice=pair[1])),"closed");expect_error(voting_round_result(con,rid),"not been released");voting_reveal_round(con,rid);b<-voting_round_result(con,rid);pair_results[[length(pair_results)+1L]]<-list(result=b$result,agenda=list(pair=pair))}
cy<-voting_cycle(pair_results,opts$option_id);stopifnot(cy$found,length(cy$path)==4L)
rank_ballots<-setNames(lapply(ids,function(uid)list(ranking=prefs[[uid]])),ids)
r1<-open_submit_reveal("sequential_agenda","Agenda 1",list(first_pair=c(T,H),remaining=W),rank_ballots);voting_close_round(con,r1);voting_reveal_round(con,r1);a1<-voting_round_result(con,r1)$result
r2<-open_submit_reveal("sequential_agenda","Agenda 2",list(first_pair=c(H,W),remaining=T),rank_ballots);voting_close_round(con,r2);voting_reveal_round(con,r2);a2<-voting_round_result(con,r2)$result
stopifnot(!a1$tie,!a2$tie,a1$winner!=a2$winner)
plurality<-setNames(lapply(ids,function(uid)list(choice=prefs[[uid]][1])),ids);rp<-open_submit_reveal("plurality","Plurality",list(),plurality);voting_close_round(con,rp);voting_reveal_round(con,rp);stopifnot(voting_round_result(con,rp)$result$tie)
irv<-voting_tabulate_irv(list(list(ranking=c(T,H,W)),list(ranking=c(T,W,H)),list(ranking=c(H,T,W)),list(ranking=c(W,T,H)),list(ranking=c(W,T,H))),c(T,H,W));stopifnot(!irv$tie,irv$winner==T,irv$eliminated==H)
approval<-voting_tabulate_approval(list(list(approved=c(T,H)),list(approved=T),list(approved=c(H,W))),c(T,H,W));stopifnot(approval$tie,setequal(approval$winner,c(T,H)))
negative<-voting_tabulate_negative(list(list(against=W),list(against=W),list(against=H)),c(T,H,W));stopifnot(!negative$tie,negative$winner==T)
# Strategic replay: change one ballot and compare only aggregates/by type.
source_round<-open_submit_reveal("approval","Sincere approval",list(),setNames(lapply(ids,function(uid)list(approved=prefs[[uid]][1])),ids));voting_close_round(con,source_round);voting_reveal_round(con,source_round)
strategic<-voting_open_round(con,gid,"approval","Strategic approval",list(),TRUE,source_round);for(uid in ids)voting_submit_ballot(con,strategic,uid,list(approved=if(uid==ids[1])c(T,H) else prefs[[uid]][1]));voting_close_round(con,strategic);voting_reveal_round(con,strategic);cmp<-voting_strategic_comparison(con,strategic);stopifnot(cmp$changed==1L,cmp$total==9L,nrow(cmp$by_type)==3L)
strategic_html<-paste(as.character(voting_strategic_ui(con,strategic)),collapse="");stopifnot(grepl("NIMBY",strategic_html,fixed=TRUE),grepl("YUPPIE",strategic_html,fixed=TRUE))
# Scope roster and separate-game isolation.
dbExecute(con,"CREATE TABLE users(user_id TEXT PRIMARY KEY,display_name TEXT,course TEXT,section TEXT,active INTEGER,is_admin INTEGER,is_demo INTEGER)");dbExecute(con,"CREATE TABLE user_environments(user_id TEXT,course TEXT,section TEXT)");for(i in 1:3)dbExecute(con,"INSERT INTO users VALUES(?,?,?,?,1,0,0)",params=list(paste0("u",i),paste("U",i),"ECON",if(i<3)"S01" else "S02"));dbExecute(con,"INSERT INTO user_environments SELECT user_id,course,section FROM users")
stopifnot(nrow(voting_scope_roster_query(con,"ECON","S01"))==2L,nrow(voting_scope_roster_query(con,"ECON","S02"))==1L)
other<-voting_create_game(con,"econ::s02","ECON","S02","Other","teacher");stopifnot(dbGetQuery(con,"SELECT COUNT(*) n FROM voting_games WHERE scope_key='econ::s01'")$n==1L,other!=gid)
voting_assign_roles(con,other,ids,c(A=4,B=3,C=2),seed=2);adjusted<-dbGetQuery(con,"SELECT voter_type,COUNT(*) n FROM voting_roles WHERE game_id=? GROUP BY voter_type ORDER BY voter_type",params=list(other));stopifnot(identical(adjusted$n,c(4L,3L,2L)))
# Instructor setup renders without the old named-vector error and publishes shares.
ui_game<-voting_create_game(con,"econ::ui","ECON","S01","UI launch","teacher")
ui_rv<-shiny::reactiveValues(authed=TRUE,is_admin=TRUE,impersonating=FALSE,user_id="teacher")
ui_poll_ticks<-lapply(1:3,function(i)shiny::reactiveVal(0L));ui_poll_index<-0L
ui_poll<-function(intervalMillis,session,checkFunc,valueFunc){ui_poll_index<<-ui_poll_index+1L;i<-ui_poll_index;shiny::reactive({ui_poll_ticks[[i]]();checkFunc();valueFunc()})}
ui_server<-function(input,output,session)voting_lab_server(input,output,session,rv=ui_rv,get_con=function()con,db_query=function(sql,params=list())dbGetQuery(con,sql,params=params),db_exec=function(sql,params=list())dbExecute(con,sql,params=params),current_scope_key=function()"econ::ui",scoped_course=function()"ECON",scoped_sections=function()"S01",db_poll=ui_poll)
shiny::testServer(ui_server,{
  session$flushReact()
  setup_html<-paste(as.character(output$voting_instructor_panel),collapse="")
  stopifnot(grepl("Share (%)",setup_html,fixed=TRUE),!grepl('id="voting_count_A"',setup_html,fixed=TRUE))
  session$setInputs(voting_label_A="NIMBY",voting_label_B="YUPPIE",voting_label_C="Urbanist",voting_share_A=50,voting_share_B=25,voting_share_C=25)
  session$setInputs(voting_publish_roles=1L);session$flushReact()
  ui_round<-voting_open_round(con,ui_game,"plurality","Simultaneous round",list())
  ui_poll_ticks[[2]](1L);session$flushReact()
  panel_before_ballot<-paste(as.character(output$voting_instructor_panel),collapse="")
  stopifnot(grepl("Simultaneous round",panel_before_ballot,fixed=TRUE))
  ui_option<-dbGetQuery(con,"SELECT option_id FROM voting_options WHERE game_id=? ORDER BY display_order LIMIT 1",params=list(ui_game))$option_id[1]
  voting_submit_ballot(con,ui_round,"u1",list(choice=ui_option))
  ui_poll_ticks[[3]](1L);session$flushReact()
  live_html<-paste(as.character(output$voting_live_submission_counts),collapse="")
  panel_after_ballot<-paste(as.character(output$voting_instructor_panel),collapse="")
  stopifnot(grepl("Live submissions: 1 of 2",live_html,fixed=TRUE),identical(panel_before_ballot,panel_after_ballot))
  voting_close_round(con,ui_round);ui_poll_ticks[[2]](2L);session$flushReact()
  closed_html<-paste(as.character(output$voting_instructor_panel),collapse="")
  stopifnot(grepl("CLOSED",closed_html,fixed=TRUE),grepl("1 of 2 ballots submitted",closed_html,fixed=TRUE))
})
ui_roles<-dbGetQuery(con,"SELECT voter_type,COUNT(*) n FROM voting_roles WHERE game_id=? GROUP BY voter_type ORDER BY voter_type",params=list(ui_game))
stopifnot(identical(ui_roles$n,c(1L,1L)),identical(voting_get_role_labels(con,ui_game),c(A="NIMBY",B="YUPPIE",C="Urbanist")))
for(t in names(snap))stopifnot(identical(dbGetQuery(con,paste("SELECT * FROM",t)),snap[[t]]))
cat("Voting Lab critical regression: PASS\n")
