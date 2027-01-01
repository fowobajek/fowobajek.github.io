# %% [markdown]
# # Beyond the 40 — How much room did he have?
# **NFL Big Data Bowl 2027 · Open Track exploration**
#
# A rookie covered 6.71 yards in the time his Combine go took to advance six. Yet he finished 0.83 yard short of the same downfield mark in the NFL. The first figure aligns his two 10 Hz paths. A coach can check the angle of the route before making a judgment about speed.
#
# **Scouting test.** Using 2023–24 to predict 2025, adding 10 Hz Combine route pace to sprint times barely changed receiver-level error. The training average did better than either model.
#
# **Exploratory film study.** Start each receiver’s own Combine clock three yards downfield. On 466 matched NFL go routes, progress during that window differed by 0.47 yard between tight and off starts. A broader route model that accounts for cushion switched the first clip in 41 of 145 receiver-weeks. The later analyses followed a look at the 2025 results. The first figure compares the same rookie in both settings. The last two show the group benchmark and a separate weekly decision on two other plays.
#
# **Reproduction.** This notebook calculates all estimates directly from the official files. It assumes the December 2026 release. The attached player-play file contains 314,197 rows. The data description lists 316,338. Only the observations in the files enter the calculations.
#
# Data from Michael Lopez, Ally Blake, Tom Bliss, Addison Howard and Paul Mooney, [NFL Big Data Bowl 2027](https://www.kaggle.com/competitions/nfl-big-data-bowl-2027/data), Kaggle, 2026. Data are subject to the [competition rules](https://www.kaggle.com/competitions/nfl-big-data-bowl-2027/rules) and [CC BY-NC 4.0](https://creativecommons.org/licenses/by-nc/4.0/). Derived measures and figures are computed here. No player, game or play identifiers are exported.
# %%
suppressPackageStartupMessages(library(data.table))
suppressPackageStartupMessages(library(ggplot2))
setDTthreads(min(4L, getDTthreads()))
options(width=110, scipen=7, repr.plot.width=10, repr.plot.height=5.9)
set.seed(20270106)
kaggle <- dir.exists("/kaggle/input")
root <- if(kaggle) "/kaggle/input" else Sys.getenv("NFL_DATA", "data")
out <- if(kaggle) "/kaggle/working" else "results"
dir.create(out, showWarnings=FALSE,recursive=TRUE)
paths <- list.files(root, recursive=TRUE, full.names=TRUE)
read_file <- function(name, cols=NULL) {
  path <- paths
  path <- path[basename(path)==paste0(name, ".csv")]
  if (length(path)!=1L) stop("Expected one official file for ",name," under ",root)
  fread(path, select=cols, na.strings=c("","NA","NULL","null","NaN"), showProgress=FALSE)
}
export <- function(tab, name) {
  stopifnot(!any(names(tab) %in% c("nfl_id","game_id","play_id","event_id","play_description","x_path","y_path")))
  fwrite(tab, file.path(out,paste0(name,".csv")))
  invisible(tab)
}
keys <- c("game_id","play_id","nfl_id")
roster <- read_file("players", c("nfl_id","draft_year"))
tests <- read_file("combine_results",c("nfl_id","draft_year","combine_position","ten_yd_split",
                                       "forty","combine_weight","combine_height"))
games <- read_file("games",c("game_id","season","season_type","week"))
plays <- read_file("player_play", c(keys,"play_nullified_by_penalty","lined_up_position",
     "in_motion_at_ball_snap","route_ran","play_direction","team_coverage_man_zone","cushion",
     "separation_at_pass_forward","yardline_side","yardline_number","possession_team","pass_result","target"))
combine <- read_file("combine_tracking",c("event_id","entity_type","drill_name","nfl_id","time","x","y","s","draft_year"))
stopifnot(!anyDuplicated(roster$nfl_id),!anyDuplicated(tests$nfl_id),!anyDuplicated(games$game_id),
          !anyDuplicated(plays,by=keys),all(plays$nfl_id %in% roster$nfl_id),
          all(plays$game_id %in% games$game_id),all(combine$nfl_id[combine$entity_type=="PLAYER"] %in% roster$nfl_id),
          nrow(merge(roster,tests,by=c("nfl_id","draft_year")))==nrow(roster),nrow(tests)==nrow(roster))
receivers <- tests[combine_position=="WR"]
audit <- data.table(measure=c("Prospects","Combine tracking rows (all entities)","Player drill events",
      "Player-play rows","Players with any play","Regular-season games","Preseason games","Postseason games","Combine WR"),
  n=c(nrow(roster),nrow(combine),uniqueN(combine[entity_type=="PLAYER",event_id]),nrow(plays),
      uniqueN(plays$nfl_id),games[season_type=="REG",.N],games[season_type=="PRE",.N],
      games[season_type=="POST",.N],nrow(receivers)))
print(audit)
# Counts in the narrative and chart captions refer to the Dec 31 release.
if (nrow(plays)!=314197L || nrow(receivers)!=107L || nrow(combine)!=463189L)
  stop("The attached release changed. Recheck the cohort and narrative before publishing.")
export(audit,"input_audit")
# %% [markdown]
# ## Measure the first six yards of each route after a three-yard lead-in
#
# Use five drills with a vertical start. Estimate the first crossing of each marker by linear interpolation at 10 Hz. The lead-in reduces sensitivity to how early the tracking feed starts. Measure forward progress along the field, so sideways movement does not inflate speed. Use the same rule for every player. Average repeated attempts within each drill before averaging drills.
# %%
drills <- c("GO_ROUTE_RIGHT","DAGGER_ROUTE_LEFT","SLOT_SAIL_ROUTE_RIGHT",
            "COMEBACK_ROUTE_RIGHT","POST_CORNER_ROUTE_RIGHT")
ct <- combine[entity_type=="PLAYER" & nfl_id %in% receivers$nfl_id & drill_name %chin% drills]
stopifnot(inherits(ct$time,"POSIXt"), !anyDuplicated(ct,by=c("nfl_id","event_id","time")),
          !anyNA(ct$x), !anyNA(ct$time), !anyNA(ct$event_id))
setorder(ct,nfl_id,event_id,time)
# Subtracting large Unix timestamps can inject sub-microsecond noise.
# Check every timestamp before replacing it with its exact 10 Hz offset.
rep_seconds <- function(stamp) {
  raw <- as.numeric(stamp)-as.numeric(stamp[1])
  grid_time <- (seq_along(stamp)-1L)/10
  stopifnot(all(abs(raw-grid_time)<1e-5))
  grid_time
}
crossing <- function(d,sec,mark) {
  i <- match(TRUE, d>=mark)
  if (is.na(i) || i<=1L) return(NA_real_)
  sec[i-1L]+(mark-d[i-1L])*(sec[i]-sec[i-1L])/(d[i]-d[i-1L])
}
reps <- ct[,{
  sec <- rep_seconds(time)
  d <- x-x[1]
  t3 <- crossing(d,sec,3)
  t9 <- crossing(d,sec,9)
  .(t3=t3,t9=t9,pace=6/(t9-t3),max_gap=max(diff(sec)),peak=max(d))
}, by=.(nfl_id,draft_year,event_id,drill_name)]
stopifnot(all(reps$peak>0),all(reps$max_gap<0.101))
reps[,ok:=is.finite(pace) & pace>0 & pace<13]
by_drill <- reps[ok==TRUE,.(pace=mean(pace),attempts=.N),by=.(nfl_id,draft_year,drill_name)]
n_drills <- by_drill[,.(drills_seen=.N,raw_pace=mean(pace)),by=nfl_id]
drill_audit <- reps[,.(attempts=.N,usable=sum(ok),receivers=uniqueN(nfl_id[ok]),
                        mean_yd_s=mean(pace[ok]),median_yd_s=median(pace[ok])),by=drill_name]
print(drill_audit)
export(drill_audit,"drill_audit")
# %% [markdown]
# ## Reconstruct actual route progress
#
# Keep first-year regular-season plays that count. Compare non-motion GO, POST and CORNER routes run from the slot or out wide. Require a forward pass at or after 2 seconds so the quarterback still has the ball during our measurement. Include untargeted routes. Match by game, play and receiver. Orient the field toward the opponent's end zone.
# %%
counts <- function(d,stage) d[,.(stage=stage,receivers=uniqueN(nfl_id),routes=.N),by=draft_year]
p0 <- merge(merge(plays,receivers[,.(nfl_id,draft_year)],by="nfl_id"),games,by="game_id")
p1 <- p0[season_type=="REG" & draft_year==season & play_nullified_by_penalty=="N"]
p2 <- p1[route_ran %chin% c("GO","POST","CORNER") & lined_up_position %chin% c("WR","SLOT_WR") &
         in_motion_at_ball_snap==FALSE]
stopifnot(all(p2$play_direction %chin% c("left","right")))
get_season <- function(yr) {
  f <- read_file(paste0("game_tracking_",yr), c(keys,"time","x","y","event"))
  stopifnot(inherits(f$time,"POSIXt"))
  w <- f[p2[season==yr,..keys],on=keys,nomatch=NULL]
  cat(yr,":",nrow(f),"frames,",uniqueN(w,by=keys),"candidate receiver-plays with tracking\n")
  stopifnot(!anyDuplicated(w,by=c(keys,"time")))
  setorderv(w,c(keys,"time"))
  w[,{
    sec <- as.numeric(time)-as.numeric(time[match("ball_snap",event)])
    tick <- round(sec*10)
    take <- match(0:20,tick)
    good <- !anyNA(take) && all(abs(sec[take]*10-(0:20))<0.01) &&
            all(is.finite(x[take])) && sum(event=="ball_snap",na.rm=TRUE)==1L
    idx <- match(0:30,tick)
    ok3 <- good && !anyNA(idx) && all(abs(sec[idx]*10-(0:30))<0.01) && all(is.finite(x[idx]))
    .(full=good,release=tick[match("pass_forward",event)]/10,
      throws=sum(event=="pass_forward",na.rm=TRUE),x0=x[take[1]],x10=x[take[11]],x20=x[take[21]],
      x_path=list(if(ok3) x[idx] else numeric()),
      y_path=list(if(ok3) y[idx] else numeric()),
      x30=if(!is.na(match(30,tick)) && all(0:30 %in% tick)) x[match(30,tick)] else NA_real_)
  },by=keys]
}
tracking <- rbindlist(lapply(2023:2025,get_season))
stopifnot(!anyDuplicated(tracking,by=keys))
p3 <- merge(p2,tracking,by=keys,all.x=TRUE)
p4 <- p3[full==TRUE & throws==1 & release>=2]
p5 <- p4[is.finite(cushion) & team_coverage_man_zone %chin% c("MAN_COVERAGE","ZONE_COVERAGE")]
p5[, sign_forward:=ifelse(play_direction=="left",-1,1)]
p5[, `:=`(gain=sign_forward*(x20-x10),first_second=sign_forward*(x10-x0),
          sep=separation_at_pass_forward, slot=as.integer(lined_up_position=="SLOT_WR"),
          man=as.integer(team_coverage_man_zone=="MAN_COVERAGE"),
          red=as.integer(yardline_side!=possession_team & yardline_number<=20))]
stopifnot(!anyNA(p5$red),all(is.finite(p5$gain)),all(p5$draft_year==p5$season))
pool <- merge(merge(receivers,n_drills,by="nfl_id",all.x=TRUE),
              p5[,.(routes=.N),by=nfl_id],by="nfl_id",all.x=TRUE)
eligible <- function(min_routes=10L) pool[drills_seen>=3 & routes>=min_routes &
       is.finite(forty) & is.finite(ten_yd_split) & is.finite(combine_height) & is.finite(combine_weight)]
primary <- eligible()
basecounts <- receivers[,.(stage="1  Combine WR",receivers=.N,routes=NA_integer_),by=draft_year]
flow <- rbindlist(list(basecounts,counts(p1,"2  Rookie REG, non-nullified"),
       counts(p2,"3  Static vertical routes"),counts(p4,"4  Tracked through throw window"),
       counts(p5,"5  Known cushion and coverage"),counts(p5[nfl_id %in% pool[routes>=10,nfl_id]],"6  Ten or more routes"),
       counts(p5[nfl_id %in% primary$nfl_id],"7  Timed and at least three drills")))
setorder(flow,stage,draft_year)
print(flow)
export(flow,"cohort_flow")
# %% [markdown]
# ## Keep each receiver in a single draft class
#
# The primary test trains on 2023 and 2024 and scores 2025 once per receiver. Cushion is the pre-snap distance to the primary coverage defender. Separation uses the nearest defender at the throw. We estimate the contribution of route context from *within-receiver* differences in training only. This avoids treating a receiver's own usual role as an individual athletic effect when learning context. Apply the same adjustment to the test observations and center at the training route mix. NFL measures define the outcome only. The prediction uses Combine information alone.
# %%
make_comparison <- function(held_out=2025L, min_routes=10L, outcome="gain", size=FALSE, go_only=FALSE,
                            all_drills=FALSE, raw=FALSE, custom=NULL, robust=FALSE) {
  pool_now <- eligible(min_routes)
  if (all_drills) pool_now <- pool_now[drills_seen==length(drills)]
  events <- if(is.null(custom)) copy(p5) else copy(custom)
  events <- events[nfl_id %in% pool_now$nfl_id & is.finite(get(outcome))]
  events <- events[nfl_id %in% events[, .N, by=nfl_id][N>=min_routes,nfl_id]]
  dr <- by_drill[nfl_id %in% unique(events$nfl_id)]
  if (go_only) dr <- dr[drill_name=="GO_ROUTE_RIGHT"]
  norms <- dr[draft_year!=held_out,.(norm=mean(pace)),by=drill_name]
  feat <- merge(dr,norms,by="drill_name")[,.(tempo=if (robust) median(pace-norm) else mean(pace-norm)),by=nfl_id]
  events <- events[nfl_id %in% feat$nfl_id]
  is_train <- events$draft_year!=held_out
  stopifnot(!length(intersect(events$nfl_id[is_train],events$nfl_id[!is_train])))
  X <- model.matrix(~route_ran+slot+man+cushion+I(pmax(0,cushion-3))+
                     I(pmax(0,cushion-7))+red,events)[,-1,drop=FALSE]
  if (outcome=="sep") X <- cbind(X,release=events$release,delay=pmax(0,events$release-3))
  obs <- events[[outcome]]
  if (!raw) {
    within_id <- function(v) v-ave(v,events$nfl_id,FUN=mean)
    beta <- lm.fit(apply(X,2,within_id)[is_train,,drop=FALSE],within_id(obs)[is_train])$coefficients
    stopifnot(all(is.finite(beta)))
    contribution <- drop(X%*%beta)
    obs <- obs-contribution+mean(contribution[is_train])
  }
  events[,adj:=obs]
  player <- merge(merge(pool_now,feat,by="nfl_id"),
                  events[,.(actual=mean(adj),plays_used=.N),by=nfl_id],by="nfl_id")
  train <- player[draft_year!=held_out]
  test <- player[draft_year==held_out]
  f <- if(size) actual~forty+ten_yd_split+combine_height+combine_weight else actual~forty+ten_yd_split
  b <- lm(f,train)
  m <- lm(update(f,.~.+tempo),train)
  stopifnot(!anyDuplicated(player$nfl_id),nrow(train)>10,nrow(test)>3,
            !anyNA(coef(b)),!anyNA(coef(m)))
  test[, `:=`(standard=as.numeric(predict(b,test)),added=as.numeric(predict(m,test)),
             reference=mean(train$actual))]
  test[,delta:=abs(actual-standard)-abs(actual-added)]
  list(test=test,train=train,slope=unname(coef(m)["tempo"]),sd_pace=sd(train$tempo),
       base=b,model=m,context=events)
}
score <- function(x, label, B=5000L) {
  a <- x$test
  stopifnot(all(is.finite(a$delta)))
  boots <- colMeans(matrix(sample(a$delta,nrow(a)*B,replace=TRUE),nrow=nrow(a)))
  data.table(analysis=label,held_out=unique(a$draft_year),n_train=nrow(x$train),
    n_test=nrow(a),test_routes=sum(a$plays_used),mean_only=mean(abs(a$actual-a$reference)),
    baseline=mean(abs(a$actual-a$standard)),with_pace=mean(abs(a$actual-a$added)),
    reduction=mean(a$delta),lo=unname(quantile(boots,.025)),hi=unname(quantile(boots,.975)),
    improved=sum(a$delta>0),rmse_base=sqrt(mean((a$actual-a$standard)^2)),
    rmse_pace=sqrt(mean((a$actual-a$added)^2)),
    rho_base=cor(a$actual,a$standard,method="spearman"),rho_pace=cor(a$actual,a$added,method="spearman"),
    slope_per_sd=x$slope*x$sd_pace)
}
# %% [markdown]
# ## Does the extra information travel to a new class?
#
# The primary score is the reduction in mean absolute error in yards per receiver. Positive values favor adding pace. For each comparison, resample whole test receivers 5,000 times, preserving the pairing of the two models' errors. Intervals describe test-player variability conditional on the fitted models. Each test class is small. The 2023 and 2024 folds use later classes for training and are stability checks only. An earlier forward-only test is reported separately.
# %%
main_fit <- make_comparison()
primary_result <- score(main_fit,"2025 forward test")
other <- lapply(2023:2024, function(yr) make_comparison(held_out=yr))
checks <- rbindlist(list(primary_result,
    score(other[[1]], "2023 held out"),
    score(other[[2]], "2024 held out"),
    score(make_comparison(min_routes=5L),"Minimum 5 routes"),
    score(make_comparison(min_routes=20L),"Minimum 20 routes"),
    score(make_comparison(size=TRUE),"Add size to both"),
    score(make_comparison(go_only=TRUE),"Go drill only"),
    score(make_comparison(all_drills=TRUE),"All five drills required"),
    score(make_comparison(raw=TRUE),"No context adjustment"),
    score(make_comparison(outcome="sep"),"Separation at throw")))
print(checks[,.(analysis,n_train,n_test,test_routes,mean_only,baseline,with_pace,reduction,lo,hi,improved)],digits=4)
export(checks,"performance")
# %% [markdown]
# The 2025 receiver-average error was 0.2590 yard with the two sprint times and 0.2587 with the extra route measure. Predicting the training average gave a smaller error of 0.2348 yard. There is little basis for a scouting tie-breaker in these data. The drill measure also raised the error for separation at the throw from 0.250 to 0.258 yard.
#
# ## Data-quality checks and uncertainty
#
# These follow-ups were added after seeing the primary comparison. A few rows have a forward-pass event but the play label says sack or scramble. Keep the primary rule visible and repeat the comparison on throws confirmed by the play result. Also check a median across drills and report how strongly each drill tracks the others.
# %%
confirmed <- p5[pass_result %chin% c("C","I","IN")]
clean_fit <- make_comparison(custom=confirmed)
extra_checks <- rbindlist(list(score(clean_fit,"Confirmed throws"),
           score(make_comparison(robust=TRUE),"Median drill pace")))
print(extra_checks[,.(analysis,n_train,n_test,test_routes,baseline,with_pace,reduction,lo,hi)], digits=4)
export(extra_checks,"additional_checks")
label_check <- main_fit$context[,.(routes=.N,missing_sep=sum(is.na(sep))),by=pass_result]
export(label_check,"label_check")
print(label_check)
wide <- dcast(by_drill[nfl_id %in% primary$nfl_id],nfl_id~drill_name,value.var="pace")
pairs <- rbindlist(lapply(combn(drills,2,simplify=FALSE),function(k) {
  d <- wide[complete.cases(wide[,..k])]
  data.table(drill1=k[1],drill2=k[2],receivers=nrow(d),r=cor(d[[k[1]]],d[[k[2]]]))
}))
print(pairs,digits=3)
export(pairs,"between_drill_correlations")
# %% [markdown]
# Resample receivers within draft year. For each draw, refit the context adjustment, Combine drill centers, both regressions and predictions. The precomputed cross-products below make this equivalent to refitting on all the selected receivers' routes, including repetitions. This checks how much uncertainty is missed if we condition on just one training sample.
# %%
full_bootstrap <- function(fit, B=2000L) {
  people <- rbindlist(list(fit$train,fit$test),use.names=TRUE,fill=TRUE)
  d <- fit$context
  ix <- match(d$nfl_id,people$nfl_id)
  rows <- split(seq_len(nrow(d)),factor(ix,levels=seq_len(nrow(people))))
  Z <- model.matrix(~route_ran+slot+man+cushion+I(pmax(0,cushion-3))+
                     I(pmax(0,cushion-7))+red,d)[,-1,drop=FALSE]
  Z <- cbind(Z,gain=d$gain)
  avg <- t(vapply(rows,function(i) colMeans(Z[i,,drop=FALSE]),numeric(ncol(Z))))
  n <- ncol(Z)
  css <- vapply(rows,function(i)
    as.vector(crossprod(sweep(Z[i,,drop=FALSE],2,colMeans(Z[i,,drop=FALSE]),"-"))),numeric(n*n))
  D <- as.matrix(wide[match(people$nfl_id,nfl_id),..drills])
  stopifnot(all(rowSums(is.finite(D))>=3))
  baseline <- cbind(1,people$forty,people$ten_yd_split)
  splits <- split(seq_len(nrow(people)),people$draft_year)
  compute <- function(groups) {
    tr <- c(groups[["2023"]],groups[["2024"]])
    te <- groups[["2025"]]
    pooled <- matrix(rowSums(css[,tr,drop=FALSE]),n,n)
    b <- solve(pooled[-n,-n],pooled[-n,n])
    # The common training-context reference cancels in errors with an intercept.
    y <- drop(avg[,n]-avg[,-n]%*%b)
    pace <- rowMeans(sweep(D,2,colMeans(D[tr,,drop=FALSE],na.rm=TRUE),"-"),na.rm=TRUE)
    err <- function(X) {
      f <- lm.fit(X[tr,,drop=FALSE],y[tr])
      if (f$rank < ncol(X)) return(NA_real_)
      mean(abs(y[te]-drop(X[te,,drop=FALSE]%*%f$coefficients)))
    }
    err(baseline)-err(cbind(baseline,pace))
  }
  point <- compute(splits)
  stopifnot(abs(point-mean(fit$test$delta))<1e-8)
  draws <- replicate(B, compute(lapply(splits,function(i) sample(i,length(i),replace=TRUE))))
  stopifnot(sum(is.finite(draws))==B)
  data.table(B=B,reduction=point,lo=unname(quantile(draws,.025)),hi=unname(quantile(draws,.975)))
}
set.seed(20270107)
refitted <- full_bootstrap(main_fit)
print(refitted)
export(refitted,"refit_bootstrap")
# %% [markdown]
# Refitting gave a 95% interval of −0.026 to +0.023 yard for the error reduction. With only 15 test receivers, the finding is about the limits of this particular metric in this cohort.
#
# ## Same receiver, same route, different cushion
#
# Compare plays with a defender starting at most 3 yards away against plays with more than 6 yards of cushion. These are distance bands. They do not identify contact or a specific coverage technique. Only compare cells with at least two observations on each side. Average route-specific differences within a receiver and then give each receiver equal weight. Repeat the pairing within alignment and coverage type as a stricter check.
# %%
clean <- clean_fit$context
compare_space <- function(d, byvars, min_each=2L) {
  cell <- d[cushion<=3 | cushion>6,
    .(tight_n=sum(cushion<=3),off_n=sum(cushion>6),
      tight=mean(gain[cushion<=3]),off=mean(gain[cushion>6])),by=byvars]
  cell <- cell[tight_n>=min_each & off_n>=min_each]
  cell[,.(tight=mean(tight),off=mean(off),gap=mean(off-tight),matched=.N,
          routes=sum(tight_n+off_n)),by=.(nfl_id,draft_year)]
}
gap_score <- function(d,name,B=5000L){
  dr <- colMeans(matrix(sample(d$gap,nrow(d)*B,replace=TRUE),nrow=nrow(d)))
  data.table(contrast=name,n=nrow(d),routes=sum(d$routes),cells=sum(d$matched),
        tight=mean(d$tight),off=mean(d$off),difference=mean(d$gap),median_gap=median(d$gap),
        lo=unname(quantile(dr,.025)),hi=unname(quantile(dr,.975)),positive=sum(d$gap>0))
}
pair_by <- c("nfl_id","draft_year","route_ran")
matched <- compare_space(clean,pair_by)
strict <- compare_space(clean,c(pair_by,"lined_up_position","team_coverage_man_zone"))
set.seed(20270108)
space <- rbindlist(list(gap_score(matched,"Same receiver and route"),
    gap_score(matched[draft_year==2023],"2023"),gap_score(matched[draft_year==2024],"2024"),
    gap_score(matched[draft_year==2025],"2025"),
    gap_score(strict,"Also match alignment and coverage"),
    gap_score(compare_space(clean,pair_by,3L),"At least three on each side"),
    gap_score(compare_space(clean[release<=4 & red==0],pair_by),"Outside red zone, throw by 4 s")))
stopifnot(nrow(primary)==58L, nrow(main_fit$test)==15L, nrow(main_fit$context)==3853L,
          nrow(clean)==3828L, nrow(matched)==55L, sum(matched$routes)==2751L)
print(space,digits=4)
export(space,"cushion")
# %% [markdown]
# For 55 receivers an eligible match exists within at least one route. All 55 show greater mean progress with more space. The 1.10-yard gap is similar when matching more tightly on alignment and man or zone coverage. These are exploratory associations. A defender can choose a cushion because of who the receiver is, what the defense expects or what the scheme requires.
#
# ## Is a straight-line comparison any different?
#
# Exploratory timing check. For a common set of longer-developing GO routes with at least five plays per rookie, compare the same receiver's early and later field progress against Combine GO pace at 3–9 and 15–30 yards. Each correlation has one observation per receiver. Bootstrap intervals are descriptive and unadjusted for multiple comparisons.
# %%
go <- ct[drill_name=="GO_ROUTE_RIGHT",{
  sec <- rep_seconds(time)
  d <- x-x[1]
  .(early=6/(crossing(d,sec,9)-crossing(d,sec,3)),
    late=15/(crossing(d,sec,30)-crossing(d,sec,15)))
},by=.(nfl_id,event_id)]
go <- go[is.finite(early)&is.finite(late),.(early=mean(early),late=mean(late)),by=nfl_id]
later <- clean[route_ran=="GO" & release>=3 & is.finite(x30),
          .(n=.N,second=mean(gain),third=mean(sign_forward*(x30-x20))),by=.(nfl_id,draft_year)][n>=5]
timed <- merge(later,go,by="nfl_id")
set.seed(20270109)
timing <- rbindlist(lapply(c("early","late"),function(a) rbindlist(lapply(c("second","third"),function(b){
  f <- function(i) cor(timed[[a]][i],timed[[b]][i],method="spearman")
  draws <- replicate(2000L,f(sample.int(nrow(timed),replace=TRUE)))
  data.table(combine=a,game=b,n=nrow(timed),routes=sum(timed$n),rho=f(seq_len(nrow(timed))),
     lo=unname(quantile(draws,.025)),hi=unname(quantile(draws,.975)))
}))))
print(timing,digits=3)
export(timing,"timing")
# %% [markdown]
# ## A film-room benchmark
#
# This follow-up predicts progress for individual routes. Learn expected progress for a recorded route, alignment and field zone, then add starting cushion, then Combine information. Use recorded route labels as proxies for calls. They may differ from the intended assignments. The sample still conditions on eventual throw timing and a recorded route label, so this is a retrospective benchmark. Each receiver receives equal total weight during training and scoring.
# %%
play_check <- function(fit) {
  feats <- rbindlist(list(fit$train,fit$test),fill=TRUE)[,.(nfl_id,forty,ten_yd_split,tempo)]
  d <- merge(fit$context,feats,by="nfl_id")
  test_year <- unique(fit$test$draft_year)
  d[,wt:=1/.N,by=nfl_id]
  tr <- d[draft_year!=test_year]
  te <- d[draft_year==test_year]
  b0 <- lm(gain~route_ran+slot+red,data=tr,weights=wt)
  b1 <- update(b0,.~.+cushion+I(pmax(0,cushion-3))+I(pmax(0,cushion-7)))
  b2 <- update(b1,.~.+forty+ten_yd_split)
  b3 <- update(b2,.~.+tempo)
  b4 <- update(b3,.~.+tempo:cushion)
  for (j in 0:4) te[,(paste0("e",j)):=abs(gain-predict(get(paste0("b",j)),te))]
  a <- te[,lapply(.SD,mean),by=nfl_id,.SDcols=paste0("e",0:4)]
  rbindlist(lapply(0:4,function(k) {
    v <- a[[paste0("e",k)]]
    delta <- a[[paste0("e",max(k-1,0))]]-v
    boots <- colMeans(matrix(sample(delta,length(delta)*5000,replace=TRUE),nrow=length(delta)))
    data.table(test=test_year,n=nrow(a),routes=nrow(te),model=c("Route, alignment, red zone",
      "Add cushion","Add both sprint times","Add route pace","Add pace by cushion interaction")[k+1L],
      mae=mean(v),reduction=mean(delta),lo=unname(quantile(boots,.025)),hi=unname(quantile(boots,.975)),
      improved=sum(delta>0))
  }))
}
set.seed(20270110)
play_scores <- rbindlist(lapply(c(2025L,2023L,2024L),function(yr)
                     play_check(make_comparison(held_out=yr,custom=confirmed))))
print(play_scores,digits=4)
export(play_scores,"play_benchmark")
# %% [markdown]
# The separate route-level comparison concerns much noisier individual plays. Adding cushion reduced error from 0.744 to 0.648 yard for the 2025 receivers. Adding sprint times and Combine pace after that produced 0.656 yard of error. The analysis followed the original test, so another season is needed to validate this observation independently.
#
# ## Benchmarks for the film room
#
# Recreate the second play model for a small table of film-review scenarios. Hold the red-zone flag at zero. Count the training plays within half a yard of the chosen cushion to make sparse examples visible. Also test whether the matched comparison changes when players without complete Combine timing data are included.
# %%
support <- confirmed[nfl_id %in% confirmed[,.N,by=nfl_id][N>=10,nfl_id]]
coverage_check <- gap_score(compare_space(support,pair_by),"Include receivers without complete testing")
print(coverage_check)
export(coverage_check,"coverage_check")
film_train <- copy(clean[draft_year<2025])
film_train[,wt:=1/.N,by=nfl_id]
film_base <- lm(gain~route_ran+slot+red,data=film_train,weights=wt)
film_model <- update(film_base,.~.+cushion+I(pmax(0,cushion-3))+I(pmax(0,cushion-7)))
grid <- CJ(route_ran=c("GO","POST","CORNER"),slot=0:1,cushion=seq(2,10,by=.5),red=0L)
grid[,without:=as.numeric(predict(film_base,grid))]
grid[,with_space:=as.numeric(predict(film_model,grid))]
grid[,nearby:=vapply(seq_len(nrow(grid)), function(i) {
  sum(film_train$route_ran==grid$route_ran[i] & film_train$slot==grid$slot[i] &
      film_train$red==0 & abs(film_train$cushion-grid$cushion[i])<=.5)
}, integer(1))]
stopifnot(nrow(grid)==102L,all(is.finite(grid$with_space)))
print(grid[cushion %in% c(2,8)],digits=3)
export(grid,"film_room")
# %% [markdown]
# ## Earlier forward test, annual drill drift and influence
#
# Only after inspecting the 2025 results, check 2023 → 2024. Also inspect shifts in the Combine drills by year. Centering against all participating receivers at that year's Combine uses no game results. The three-drill subset was prompted by the observed drift and serves as a sensitivity check.
# %%
drift <- by_drill[,.(participants=.N,mean_pace=mean(pace),median_pace=median(pace),
                     minimum=min(pace),maximum=max(pace)),by=.(drill_name,draft_year)]
setorder(drift,drill_name,draft_year)
print(drift,digits=4)
export(drift,"drill_years")
annual <- function(filter_drills=drills,robust=FALSE,required=3L) {
  d <- copy(by_drill[drill_name %chin% filter_drills])
  d[,centered:=pace-mean(pace),by=.(drill_name,draft_year)]
  yr <- d[,.(tempo=if (robust) median(centered) else mean(centered),n=.N),by=nfl_id]
  player <- rbindlist(list(main_fit$train,main_fit$test),fill=TRUE)
  p <- merge(player[,.(nfl_id,actual,forty,ten_yd_split,plays_used,draft_year)],yr,by="nfl_id")
  p <- p[n>=required]
  tr <- p[draft_year<2025]
  te <- p[draft_year==2025]
  base <- lm(actual~forty+ten_yd_split,tr)
  added <- lm(actual~forty+ten_yd_split+tempo,tr)
  te[,standard:=as.numeric(predict(base,te))]
  te[,added:=as.numeric(predict(added,te))]
  te[,reference:=mean(tr$actual)]
  te[,delta:=abs(actual-standard)-abs(actual-added)]
  list(test=te,train=tr,slope=unname(coef(added)["tempo"]),sd_pace=sd(tr$tempo))
}
set.seed(20270113)
transfer_checks <- rbindlist(list(
   score(make_comparison(held_out=2024L,custom=p5[draft_year<2025]),"2023 to 2024"),
   score(annual(),"Annual Combine centering"),
   score(annual(robust=TRUE),"Annual centers and median"),
   score(annual(drills[c(1,2,4)],required=2L),"Annual centers for go, dagger and comeback")))
print(transfer_checks[,.(analysis,n_train,n_test,mean_only,baseline,with_pace,reduction)],digits=4)
export(transfer_checks,"transfer_checks")
leave_one <- function(ids) vapply(ids,function(id){
  fit <- make_comparison(custom=p5[nfl_id!=id])
  mean(fit$test$delta)
},numeric(1))
influence <- rbindlist(lapply(c("train","test"),function(set){
  z <- leave_one(main_fit[[set]]$nfl_id)
  data.table(omitted=set,n=length(z),min_reduction=min(z),max_reduction=max(z),positive=sum(z>0))
}))
print(influence)
export(influence,"influence")
# %% [markdown]
# The post-corner mean shifted from 6.17 to 6.86 yd/s between 2024 and 2025 across all participating wideouts. Re-centering within each year's Combine left a difference of less than 0.001 yard in 2025 forecast error. Dropping one receiver at a time sometimes reversed the sign. This feature offers little evidence for separating similar prospects.
# %% [markdown]
# ## Refit the route comparison with whole receivers
#
# Recheck the film benchmark on earlier and later rookies. Estimate uncertainty by drawing players within year, refitting both models with equally weighted players and measuring the paired reduction in error. Additional checks add the recorded man/zone shell to both models, or score all observed eligible 2025 throws without conditioning on a rookie's eventual season volume or complete testing. They are retrospective.
# %%
play_refit <- function(year=2025L,shell=FALSE,expand=FALSE,B=2000L) {
  tr <- copy(clean[draft_year<year])
  te <- if(expand) copy(confirmed[draft_year==year]) else copy(clean[draft_year==year])
  stopifnot(!length(intersect(tr$nfl_id,te$nfl_id)))
  d <- rbindlist(list(tr,te),fill=TRUE)
  f <- if(shell) ~route_ran+slot+red+man else ~route_ran+slot+red
  X <- model.matrix(f,d)
  k <- ncol(X)
  Z <- cbind(X,d$cushion,pmax(d$cushion-3,0),pmax(d$cushion-7,0),d$gain)
  m <- ncol(Z)
  block <- split(seq_len(nrow(tr)),tr$nfl_id)
  grams <- vapply(block,function(i) as.vector(crossprod(Z[i,,drop=FALSE])/length(i)),numeric(m*m))
  split_year <- split(seq_along(block),vapply(block,function(i) tr$draft_year[i[1]],integer(1)))
  te_rows <- nrow(tr)+seq_len(nrow(te))
  group <- as.integer(factor(te$nfl_id))
  per_player <- tabulate(group)
  compare <- function(a,b) {
    M <- matrix(rowSums(grams[,a,drop=FALSE]),m,m)
    err <- function(s) {
      beta <- solve(M[s,s],M[s,m])
      loss <- abs(drop(Z[te_rows,s,drop=FALSE]%*%beta)-te$gain)
      as.numeric(rowsum(loss,group))/per_player
    }
    e0 <- err(seq_len(k))[b]
    e1 <- err(seq_len(m-1L))[b]
    c(base=mean(e0),adjusted=mean(e1),delta=mean(e0-e1),better=sum(e1<e0))
  }
  point <- compare(seq_along(block),seq_along(per_player))
  draws <- replicate(B, compare(unlist(lapply(split_year,function(i) sample(i,length(i),replace=TRUE))),
                          sample.int(length(per_player),replace=TRUE))["delta"])
  stopifnot(all(is.finite(draws)))
  data.table(season=year,shell=shell,expand=expand,training=length(block),n=length(per_player),routes=nrow(te),
    baseline=unname(point[1]),with_space=unname(point[2]),reduction=unname(point[3]),
    improved=unname(point[4]),B=B,lo=unname(quantile(draws,.025)),hi=unname(quantile(draws,.975)))
}
set.seed(20270114)
film_refits <- rbindlist(list(play_refit(),play_refit(2024L),play_refit(shell=TRUE),play_refit(expand=TRUE)))
stopifnot(max(abs(c(film_refits$baseline[1],film_refits$with_space[1])-play_scores$mae[1:2]))<1e-8)
print(film_refits,digits=4)
export(film_refits,"film_refits")
# %% [markdown]
# The two chronological tests point in the same direction. Cushion lowered per-route error by 0.118 yard for the 2024 rookies and 0.096 for 2025. The 2025 improvement remained 0.071 yard when both models had the recorded coverage family.
# %% [markdown]
# ## Start the same clock three yards into both go routes
#
# This exploratory check uses the same athlete and the same route. On each Combine go rep, interpolate the time from the third to the ninth downfield yard. Average times within the player. On each NFL go, start that clock as he crosses three yards from his position at the snap. At expiry, how many yards short of nine is he? Negative means ahead. A game route never has to reach nine. Measure time to three yards separately to avoid silently attributing the whole difference to the release.
#
# Require a confirmed throw at or after 3 s, all 31 frames and a readable clock by 3 s. Check the exclusions by cushion. Keep at least two plays per band per receiver. Compare the same plays with one common clock learned from 2023–24. The individual reference is descriptive and cannot, by itself, validate scouting value.
# %%
go_clock <- reps[ok & drill_name=="GO_ROUTE_RIGHT" & nfl_id %in% clean$nfl_id,
                 .(clock=mean(t9-t3)),by=.(nfl_id,draft_year)]
common_clock <- go_clock[draft_year<2025,mean(clock)]
all_stem <- merge(clean[route_ran=="GO"],go_clock,by=c("nfl_id","draft_year"),all.x=TRUE)
stopifnot(nrow(all_stem)==clean[route_ran=="GO",.N],all(is.finite(go_clock$clock)))
measure_stem <- function(path,sign,clock) {
  if (length(path)!=31L) return(c(NA_real_,NA_real_,NA_real_))
  f <- (path-path[1])*sign
  t <- (0:30)/10
  start <- crossing(f,t,3)
  end <- start+c(clock,common_clock)
  c(start,9-approx(t,f,xout=end,rule=1)$y)
}
journey <- t(vapply(seq_len(nrow(all_stem)), function(i)
  measure_stem(all_stem$x_path[[i]],all_stem$sign_forward[i],all_stem$clock[i]),numeric(3L)))
all_stem[,c("start","short","common_short"):=as.data.table(journey)]
all_stem[,band:=fcase(cushion<=3,"Tight",cushion>6,"Off",default="Middle")]
all_stem[,usable:=is.finite(short) & is.finite(common_short) & start+pmax(clock,common_clock)<=release]
stem <- all_stem[release>=3]
clock_audit <- stem[,.(routes=.N,missing_drill=sum(!is.finite(clock)),
    incomplete=sum(is.finite(clock) & lengths(x_path)!=31L),
    too_late=sum(is.finite(clock) & lengths(x_path)==31L & !usable),
    retained=sum(usable),receivers=uniqueN(nfl_id[usable])),by=band]
stopifnot(clock_audit[,all(routes==retained+missing_drill+incomplete+too_late)])
print(clock_audit)
export(clock_audit,"clock_audit")
stem_pair <- function(d,bycols,min_each=2L) {
  a <- d[usable & band!="Middle",.(reps=.N,early=mean(start),personal=mean(short),
                 common=mean(common_short),clock=mean(clock)),by=c(bycols,"band")]
  b <- merge(a[band=="Tight" & reps>=min_each],a[band=="Off" & reps>=min_each],
             by=bycols,suffixes=c("_tight","_off"))
  b[,.(routes=sum(reps_tight+reps_off),cells=.N,clock=mean(clock_tight),
       time_tight=mean(early_tight),time_off=mean(early_off),
       short_tight=mean(personal_tight),short_off=mean(personal_off),
       fixed_tight=mean(common_tight),fixed_off=mean(common_off)),by=.(nfl_id,draft_year)]
}
stem_ids <- c("nfl_id","draft_year")
direct <- stem_pair(stem,stem_ids)
clock_summary <- function(p,label,B=5000L){
  draws <- matrix(sample.int(nrow(p),B*nrow(p),replace=TRUE),nrow=nrow(p))
  rbindlist(lapply(c("time","short","fixed"),function(j){
    a <- p[[paste0(j,"_tight")]]
    b <- p[[paste0(j,"_off")]]
    diff <- a-b
    ci <- quantile(colMeans(matrix(diff[draws],nrow=nrow(p))),c(.025,.975))
    data.table(sample=label,measure=j,receivers=nrow(p),routes=sum(p$routes),
      seconds=if(j=="fixed") common_clock else if(j=="short") mean(p$clock) else NA_real_,
      tight=mean(a),off=mean(b),gap=mean(diff),lo=unname(ci[1]),hi=unname(ci[2]),positive=sum(diff>0))
  }))
}
set.seed(20270111)
clocks <- rbindlist(list(clock_summary(direct,"Matched GO"),
   clock_summary(stem_pair(stem,c(stem_ids,"slot","man")),"Match alignment and coverage"),
   clock_summary(stem_pair(stem,stem_ids,3L),"Minimum three per band"),
   clock_summary(stem_pair(stem[target==FALSE],stem_ids),"Non-targets only"),
   clock_summary(stem_pair(stem[red==0],stem_ids),"Outside red zone"),
   clock_summary(stem_pair(all_stem,stem_ids),"Any eligible throw with both clocks before pass"),
   rbindlist(lapply(2023:2025,function(y) clock_summary(direct[draft_year==y],as.character(y))))))
print(clocks[measure=="short" | sample=="Matched GO"],digits=4)
export(clocks,"go_clock")
# %% [markdown]
# ## How much of the remaining gap reflects the direction of travel?
#
# The earlier clock result prompted this exploratory check. Sum consecutive two-dimensional path segments, interpolating both ends of the interval. Any distance in excess of downfield displacement includes lateral movement and backtracking. The downfield gap equals the difference in total distance traveled plus the difference in this excess. Repeat at half the sampling frequency, keeping the endpoints fixed.
# %%
path_length <- function(x,y,start,clock,stride=1L){
  stopifnot(length(x)==31L,length(y)==31L,all(is.finite(y)))
  end <- start+clock
  t <- (0:30)/10
  mid <- seq(0L,30L,by=stride)/10
  at <- c(start,mid[mid>start & mid<end],end)
  dx <- diff(approx(t,x,xout=at)$y)
  dy <- diff(approx(t,y,xout=at)$y)
  sum(sqrt(dx^2+dy^2))
}
paired_paths <- stem[usable & band!="Middle" & nfl_id %in% direct$nfl_id]
geometry <- function(stride=1L,strict=FALSE) {
  d <- copy(paired_paths)
  d[,travel:=mapply(path_length,x_path,y_path,start,clock,MoreArgs=list(stride=stride))]
  d[,extra:=travel-(6-short)]
  stopifnot(all(is.finite(d$extra)),min(d$extra)> -1e-8,nrow(d)==sum(direct$routes))
  group <- if(strict) c(stem_ids,"slot","man") else stem_ids
  cells <- d[,.(nt=sum(band=="Tight"), no=sum(band=="Off"),
    travel_t=mean(travel[band=="Tight"]),travel_o=mean(travel[band=="Off"]),
    extra_t=mean(extra[band=="Tight"]),extra_o=mean(extra[band=="Off"])),by=group][nt>=2 & no>=2]
  a <- cells[,.(travel_t=mean(travel_t),travel_o=mean(travel_o),
             extra_t=mean(extra_t),extra_o=mean(extra_o)),by=nfl_id]
  matched_go <- stem_pair(d,group)
  a <- merge(a,matched_go[,.(nfl_id,down=short_tight-short_off)],by="nfl_id")
  a[,distance:=travel_o-travel_t]
  a[,direction:=extra_t-extra_o]
  stopifnot(nrow(a)==nrow(matched_go),max(abs(a$down-a$distance-a$direction))<1e-8)
  idx <- matrix(sample.int(nrow(a),5000L*nrow(a),replace=TRUE),nrow=nrow(a))
  a[,direction_minus_distance:=direction-distance]
  rbindlist(lapply(c("distance","direction","down","direction_minus_distance"),function(j){
    ci <- quantile(colMeans(matrix(a[[j]][idx],nrow=nrow(a))),c(.025,.975))
    p <- switch(j,distance=c(mean(a$travel_t),mean(a$travel_o)),
       direction=c(mean(a$extra_t),mean(a$extra_o)), down=c(6-mean(matched_go$short_tight),6-mean(matched_go$short_off)),
       direction_minus_distance=c(NA_real_,NA_real_))
    data.table(hz=10/stride,strict=strict,measure=j,n=nrow(a),routes=sum(matched_go$routes),tight=p[1],off=p[2],
               component=mean(a[[j]]),lo=unname(ci[1]),hi=unname(ci[2]))
  }))
}
# The same receiver order and resampling stream as the main clock contrast.
set.seed(20270111)
geometry_check <- rbindlist(list(geometry(),geometry(2L),geometry(strict=TRUE)))
print(geometry_check,digits=4)
export(geometry_check,"path_check")
# %% [markdown]
# What did the receiver's own go look like in Indianapolis? Sum actual x/y movement for each Combine rep between the same interpolated boundaries. Average repeated reps within each matched athlete, then average the 33 athletes. The straight-ahead distance at the Combine is six yards by definition. Path length can exceed six.
# %%
indianapolis <- merge(ct[drill_name=="GO_ROUTE_RIGHT" & nfl_id %in% direct$nfl_id],
     reps[ok & drill_name=="GO_ROUTE_RIGHT",.(nfl_id,event_id,t3,t9)],
     by=c("nfl_id","event_id"),all=FALSE)
setorder(indianapolis,nfl_id,event_id,time)
indianapolis <- indianapolis[,{
  t <- rep_seconds(time)
  at <- c(t3[1],t[t>t3[1] & t<t9[1]],t9[1])
  dx <- diff(approx(t,x,xout=at)$y)
  dy <- diff(approx(t,y,xout=at)$y)
  .(duration=t9[1]-t3[1],downfield=sum(dx),travel=sum(sqrt(dx^2+dy^2)))
},by=.(nfl_id,event_id)]
stopifnot(max(abs(indianapolis$downfield-6))<1e-7,uniqueN(indianapolis$nfl_id)==nrow(direct))
indy <- indianapolis[,.(time=mean(duration),travel=mean(travel)),by=nfl_id]
stopifnot(abs(mean(indy$time)-mean(direct$clock))<1e-8)
g <- geometry_check[hz==10 & !strict]
yardage <- data.table(setting=c("Combine","Off","Tight"),n=nrow(direct),
  reps=c(nrow(indianapolis),paired_paths[band=="Off",.N],paired_paths[band=="Tight",.N]),
  clock_seconds=mean(indy$time),downfield=c(6,g[measure=="down",off],g[measure=="down",tight]),
  travel=c(mean(indy$travel),g[measure=="distance",off],g[measure=="distance",tight]))
yardage[,excess:=travel-downfield]
yardage[,short_of_nine:=6-downfield]
print(yardage,digits=4)
export(yardage,"clock_distances")
# %% [markdown]
# At tight cushion, reaching three yards took 0.23 s longer. After resetting at that marker, the same players advanced 0.47 yard less during their own Combine windows. A common time for everyone also gave a 0.47-yard gap. Path direction accounts for 0.32 yard of the sample gap and less total travel accounts for 0.15. The interval for their difference crosses zero. The timing check describes these routes without identifying the cause.
# %% [markdown]
# ## Did he cover six yards without getting six yards downfield?
#
# The shared clock and the personal clocks gave almost the same average gap. Here is a different question about individual plays. At the end of the clock, look for a receiver who covered at least six yards along his path but advanced less than six yards downfield. This is a reason to check his assignment and leverage. It cannot tell us whether the route was wrong.
#
# Apply both clocks to the same 466 routes. For a stricter screen require travel of at least 6 + m yards and downfield progress below 6 − m. The 0.10 and 0.25 yard margins are sensitivity tests, not estimates of sensor accuracy. Also check sampling frequency and use each receiver’s actual Combine path length instead of six for the travel threshold. This exploration followed the first private notebook run.
# %%
watch <- merge(paired_paths,indianapolis[,.(indy_path=mean(travel),attempts=.N),by=nfl_id],by="nfl_id")
watch[,travel:=mapply(path_length,x_path,y_path,start,clock)]
watch[,shared:=mapply(path_length,x_path,y_path,start,common_clock)]
watch[,half:=mapply(path_length,x_path,y_path,start,clock,MoreArgs=list(stride=2L))]
watch[,halfshared:=mapply(path_length,x_path,y_path,start,common_clock,MoreArgs=list(stride=2L))]
watch[,own:=short>0 & travel>=6]
watch[,other:=common_short>0 & shared>=6]
stopifnot(nrow(watch)==nrow(paired_paths),uniqueN(watch$nfl_id)==nrow(direct))
flag_summary <- function(d,label,margin=0,half_hz=FALSE,measured=FALSE){
  x <- if(half_hz) d$half else d$travel
  y <- if(half_hz) d$halfshared else d$shared
  goal <- if(measured) d$indy_path else 6
  px <- d$short>margin & x>=goal+margin
  py <- d$common_short>margin & y>=goal+margin
  u <- data.table(who=d$nfl_id,diff=px!=py,flagged=px)
  each <- u[,.(change=mean(diff),yes=mean(flagged)),by=who]
  data.table(rule=label,n=nrow(each),one_rep=uniqueN(d$nfl_id[d$attempts==1L]),routes=nrow(d),
    both=sum(px&py),only_own=sum(px&!py),only_shared=sum(!px&py),neither=sum(!px&!py),
    personal=sum(px),shared=sum(py),changed=sum(px!=py),receivers_changed=sum(each$change>0),
    receivers_own=sum(each$yes>0),equal_wr_flagged=mean(each$yes),equal_wr_change=mean(each$change),
    changes_from_main_personal=sum(px!=d$own),changes_from_main_shared=sum(py!=d$other))
}
flags <- rbindlist(list(flag_summary(watch,"All"),flag_summary(watch[band=="Tight"],"Tight"),
   flag_summary(watch[band=="Off"],"Off"),flag_summary(watch,"5 Hz",half_hz=TRUE),
   flag_summary(watch,"0.10 yd",.10),flag_summary(watch,"0.25 yd",.25),
   flag_summary(watch,"Combine path as threshold",measured=TRUE),
   rbindlist(lapply(2023:2025,function(y) flag_summary(watch[draft_year==y],as.character(y))))))
stopifnot(flags[,all(routes==both+only_own+only_shared+neither & changed==only_own+only_shared)])
print(flags[,.(rule,n,one_rep,routes,personal,shared,both,only_own,only_shared,changed)],digits=4)
export(flags,"clock_flags")
# %% [markdown]
# The personal clock picked 46 plays by 19 receivers. The shared clock picked 51. The lists overlapped on 27 and differed on 43. Sampling every other frame retained the same flags. Requiring a quarter-yard margin on each side left only five personal flags, all also flagged by the shared rule. The 2023 class supplied 34 of the 46 original flags. For 30 of 33 receivers there was just one Combine go attempt. These counts describe film selection. They do not establish a stable player trait or an advantage for the personal clock.
#
# ### One receiver on both fields
#
# Use the play nearest the median downfield deficit of those five personal-clock flags, breaking ties by game, play and receiver key. The selected receiver has one Combine attempt. Translate the paths to a common starting point and rotate leftward plays so all progress is to the right. Interpolate the start and end. Keep the actual 10 Hz points between them. The snap and the start of the drill are different time origins, so align the two routes at the first crossing of three downfield yards.
# %%
focus <- watch[short>.25 & travel>=6.25]
focus[,med:=abs(short-median(short))]
chosen <- focus[order(med,game_id,play_id,nfl_id)][1L]
stopifnot(nrow(focus)==flags[rule=="0.25 yd",personal],chosen$attempts==1L,
          chosen$half>=6.25,chosen$shared>=6.25,chosen$common_short>.25)
trial <- reps[ok & drill_name=="GO_ROUTE_RIGHT" & nfl_id==chosen$nfl_id]
rep_points <- ct[nfl_id==chosen$nfl_id & event_id==trial$event_id][order(time)]
align_path <- function(sec,x,y,start,sign,label) {
  end <- start+chosen$clock
  at <- c(start,sec[sec>start & sec<end],end)
  along <- approx(sec,x,xout=at)$y
  cross <- approx(sec,y,xout=at)$y
  data.table(setting=label,elapsed=at-start,forward=3+sign*(along-along[1]),
             across=sign*(cross-cross[1]))
}
sample_trace <- rbindlist(list(
  align_path(rep_seconds(rep_points$time),rep_points$x,rep_points$y,trial$t3,1,"Combine"),
  align_path((0:30)/10,chosen$x_path[[1]],chosen$y_path[[1]],chosen$start,chosen$sign_forward,"NFL")))
trace_stats <- sample_trace[,.(seconds=last(elapsed),travel=sum(sqrt(diff(forward)^2+diff(across)^2)),
   downfield=last(forward)-3,across=last(across),shortfall=9-last(forward)),by=setting]
stopifnot(max(abs(trace_stats$seconds-chosen$clock))<1e-8,
  max(abs(trace_stats$travel-c(chosen$indy_path,chosen$travel)))<1e-8,
  max(abs(trace_stats$shortfall-c(0,chosen$short)))<1e-8)
trace_stats[abs(shortfall)<1e-8,shortfall:=0]
print(trace_stats,digits=5)
export(trace_stats,"clock_example")
# %% [markdown]
# ## One clip per receiver each week
#
# Recreate a retrospective meeting using the 2025 class. On a receiver's weeks with at least three eligible plays, select the largest expected minus observed progress. Compare the same rule with and without pre-snap cushion. Choose one clip even if all plays beat expectation. A higher shortfall is a review prompt. No coach grades were available. Break ties at eight decimal places by game and play.
# %%
weekly_replay <- function(year,expand=FALSE) {
  tr <- copy(clean[draft_year<year])
  tr[,wt:=1/.N,by=nfl_id]
  b0 <- lm(gain~route_ran+slot+red,data=tr,weights=wt)
  b1 <- update(b0,.~.+cushion+I(pmax(0,cushion-3))+I(pmax(0,cushion-7)))
  d <- if (expand) copy(confirmed[draft_year==year]) else copy(clean[draft_year==year])
  stopifnot(!length(intersect(tr$nfl_id,d$nfl_id)),max(tr$season)<min(d$season))
  d[,expected0:=as.numeric(predict(b0,d))]
  d[,expected1:=as.numeric(predict(b1,d))]
  d[,s0:=round(expected0-gain,8)]
  d[,s1:=round(expected1-gain,8)]
  setorder(d,nfl_id,week,game_id,play_id)
  replay <- d[,{
    i <- order(-s0,game_id,play_id)
    j <- order(-s1,game_id,play_id)
    a <- i[1]
    b <- j[1]
    .(routes=.N,changed=a!=b,old_tight=cushion[a]<=3,new_tight=cushion[b]<=3,
      old_off=cushion[a]>6,new_off=cushion[b]>6,
      margin0=s0[a]-s0[i[2]],margin1=s1[b]-s1[j[2]],
      first=.I[a],second=.I[b],picks_below=s1[b]>0)
  },by=.(nfl_id,week)]
  stopifnot(sum(replay$routes)==nrow(d),all(d$nfl_id[replay$first]==replay$nfl_id),
            all(d$week[replay$second]==replay$week), all(is.finite(d$s1)))
  list(d=d,weekly=replay,year=year,expand=expand)
}
weekly_score <- function(x,minimum=3L) {
  w <- x$weekly[routes>=minimum]
  p <- w[,.(prop=mean(changed)),by=nfl_id]
  stable <- w[pmin(margin0,margin1)>=.1]
  data.table(season=x$year,include_all=x$expand,minimum=minimum,receivers=nrow(p),
    routes=sum(w$routes),weeks=nrow(w),changed=sum(w$changed),rate=mean(w$changed),
    equal_wr=mean(p$prop),tight_before=sum(w$old_tight),tight_after=sum(w$new_tight),
    off_before=sum(w$old_off),off_after=sum(w$new_off),below=sum(w$picks_below),
    clear_weeks=nrow(stable),clear_changes=sum(stable$changed))
}
replay25 <- weekly_replay(2025)
meeting <- rbindlist(list(weekly_score(replay25),weekly_score(replay25,2L),weekly_score(replay25,5L),
                      weekly_score(weekly_replay(2025,TRUE)),weekly_score(weekly_replay(2024))))
print(meeting,digits=4)
export(meeting,"weekly_review")
# %% [markdown]
# For an illustration, take the earliest 2025 switch from tight to off on two go routes with the same alignment, red-zone indicator and man/zone label. Require the leader in each list to be at least 0.10 yard ahead of the runner-up. Among 145 eligible weeks for a receiver, the selection changed 41 times. The two rows below explain one such change without identifiers.
# %%
choice <- replay25$weekly[routes>=3 & changed & old_tight & new_off & pmin(margin0,margin1)>=.1]
a <- replay25$d[choice$first]
b <- replay25$d[choice$second]
choice[,pair_ok:=a$route_ran=="GO" & b$route_ran=="GO" & a$slot==b$slot & a$red==b$red & a$man==b$man]
choice[,date_key:=a$game_id]
choice[,play_key:=a$play_id]
selected_pair <- choice[pair_ok==TRUE][order(week,date_key,play_key)][1L]
sample_clips <- replay25$d[c(selected_pair$first,selected_pair$second)]
stopifnot(nrow(sample_clips)==2L,uniqueN(sample_clips$nfl_id)==1L,uniqueN(sample_clips$week)==1L,
  uniqueN(sample_clips$game_id)==1L,sample_clips$s0[1]>sample_clips$s0[2],sample_clips$s1[1]<sample_clips$s1[2])
clip_demo <- sample_clips[,.(clip=c("A","B"),route=route_ran,alignment=lined_up_position,
      red,man,cushion,target,release,actual=gain,base=expected0,with_cushion=expected1,shortfall0=s0,shortfall1=s1)]
clip_paths <- rbindlist(lapply(1:2,function(i) {
  one <- sample_clips[i]
  data.table(clip=clip_demo$clip[i],tick=10:20,
    forward=one$sign_forward*(one$x_path[[1]][11:21]-one$x10),
    across=one$sign_forward*(one$y_path[[1]][11:21]-one$y_path[[1]][11]))
}))
clip_demo <- merge(clip_demo,clip_paths[,.(travel=sum(sqrt(diff(forward)^2+diff(across)^2)),
             lateral=last(across)),by=clip],by="clip")
stopifnot(max(abs(clip_demo$actual-clip_paths[tick==20,forward]))<1e-8)
# Only report derived distances and a rounded contextual value for each anonymous example.
clip_values <- clip_demo[,.(clip,cushion=round(cushion,2),actual,base,with_cushion,shortfall0,shortfall1,travel,lateral)]
print(clip_values,digits=4)
export(clip_values,"clip_example")
# %% [markdown]
# ## Figures for review
#
# Start with one rookie on two fields. Next compare the matched receivers, the scouting signal and the route models. The final two figures show the group clock and the weekly film comparison. All six figures use aggregate or anonymous summaries.
# %%
navy <- "#162E44"
teal <- "#007665"
rust <- "#B54A1C"
gray <- "#506578"
paper <- "#FFFFFF"
draw <- function(plot,name,height) {
  if ((!kaggle && interactive()) || "IRkernel" %in% loadedNamespaces()) {
    options(repr.plot.height=height)
    print(plot)
  }
  ggsave(file.path(out,paste0(name,".png")),plot,width=10,height=height,
         units="in",dpi=180,bg=paper)
}
style <- function() {
  theme_minimal(base_size=12)+
    theme(panel.grid.minor=element_blank(),panel.grid.major=element_line(colour="#DFE6EB",linewidth=.4),
          panel.spacing=grid::unit(1.25,"lines"),axis.title=element_text(colour=navy,size=11),
          axis.text=element_text(colour=gray,size=10),strip.text=element_text(colour=navy,face="bold",size=11),
          plot.title=element_text(colour=navy,face="bold",size=17,margin=margin(b=5)),
          plot.subtitle=element_text(colour=gray,size=11,margin=margin(b=10)),
          plot.caption=element_text(colour=gray,size=9,hjust=0,lineheight=1.2,margin=margin(t=9)),
          plot.title.position="plot",plot.caption.position="plot",plot.margin=margin(14,18,14,18),
          legend.position="top",legend.justification="left",legend.title=element_blank(),
          legend.text=element_text(colour=navy,size=11))
}
# %% [markdown]
# ## A rookie on his own Combine clock
#
# The NFL play came from the slot against man coverage with a 1.67-yard cushion. The ball went elsewhere at 3.4 s. The receiver moved 4.25 yards across the field while he gained 5.17 downfield. His 6.71 yards of travel exceeded his Combine path length over the same time. Ask what angle the call required before inferring a lack of speed.
# %%
trace_ink <- c(Combine=navy,NFL=teal)
trace_end <- sample_trace[, .SD[.N],by=setting]
trace_values <- as.matrix(trace_stats[,.(travel,downfield,across,shortfall)])
trace_values[abs(trace_values)<1e-8] <- 0
trace_cells <- data.table(setting=rep(c("Combine","NFL"),each=4),
   x=rep(c(15.6,17.74),each=4),y=rep(c(3.35,2.52,1.69,.86),2),
   label=sprintf("%.2f",as.vector(t(trace_values))))
p_trace <- ggplot()+
  annotate("rect",xmin=3,xmax=9,ymin=-.28,ymax=5.03,fill="#EAF3F1",colour="#BBD2D4")+
  annotate("segment",x=4:8,xend=4:8,y=-.28,yend=5.03,colour="white",linewidth=1.05)+
  annotate("segment",x=9,xend=9,y=-.28,yend=5.03,colour=navy,linewidth=.64,linetype=2)+
  annotate("text",x=3:9,y=-.62,label=as.character(3:9),size=3.45,colour=gray)+
  annotate("text",x=2.69,y=c(0,2,4),label=c("0","2","4"),size=3.45,colour=gray)+
  annotate("text",x=2.06,y=2.38,label="Across field (yd)",angle=90,size=3.7,colour=navy)+
  annotate("text",x=6,y=-1.16,label="Downfield from starting position (yd)",size=3.55,colour=navy)+
  geom_path(data=sample_trace,aes(forward,across,group=setting,colour=setting,linetype=setting),linewidth=1.12)+
  geom_point(data=sample_trace[elapsed>0],aes(forward,across,colour=setting,shape=setting),size=2.1)+
  geom_point(data=trace_end,aes(forward,across,colour=setting,shape=setting),size=3.25)+
  annotate("point",x=3,y=0,shape=21,fill=navy,colour=paper,size=3.1)+
  annotate("text",x=6.9,y=4.4,label="NFL go",size=4.2,fontface="bold",colour=teal)+
  annotate("text",x=7.49,y=.76,label="Combine go",size=4.2,fontface="bold",colour=navy)+
  annotate("segment",x=trace_end[setting=="NFL",forward],xend=9,y=trace_end[setting=="NFL",across],yend=trace_end[setting=="NFL",across],
        colour=rust,linewidth=.7,arrow=grid::arrow(length=grid::unit(.055,"inches"),ends="both",type="closed"))+
  annotate("text",x=8.55,y=4.75,label="0.83",size=3.65,fontface="bold",colour=rust)+
  annotate("text",x=10.12,y=4.41,label="YARDS",size=3.7,hjust=0,fontface="bold",colour=gray)+
  annotate("text",x=c(15.6,17.74),y=4.41,label=c("Combine","NFL"),size=4.05,fontface="bold",colour=c(navy,teal))+
  annotate("segment",x=10.12,xend=18.74,y=3.95,yend=3.95,colour="#BBD2D4",linewidth=.45)+
  annotate("rect",xmin=10,xmax=18.8,ymin=2.11,ymax=2.94,fill="#EAF3F1")+
  annotate("text",x=10.12,y=c(3.35,2.52,1.69,.86),hjust=0,
           label=c("Total travel","Downfield gain","Across field","Short of yard 9"),size=3.95,colour=navy)+
  geom_text(data=trace_cells,aes(x,y,label=label,colour=setting),size=4.15,fontface="bold")+
  annotate("text",x=10.12,y=-.22,hjust=0,label="Slot  /  Man coverage  /  1.67 yd of cushion",size=3.65,colour=gray)+
  scale_colour_manual(values=trace_ink)+scale_shape_manual(values=c(Combine=15,NFL=16))+
  scale_linetype_manual(values=c(Combine="22",NFL="solid"))+
  coord_fixed(xlim=c(1.63,18.96),ylim=c(-1.43,5.25),expand=FALSE,clip="off")+
  labs(title="He ran farther in the NFL and came up 0.83 yard short",
    subtitle="Same rookie, same 0.848 seconds. Start both paths three yards downfield. Stop when his Combine go reaches nine.",
    caption="NFL Big Data Bowl 2027   /   Aligned 10 Hz tracking with interpolated endpoints. The axes use the same scale.\nMedian shortfall among five plays with at least 6.25 yards of travel and under 5.75 yards of downfield gain.")+
  style()+theme(legend.position="none",panel.grid.major=element_blank(),axis.text=element_blank(),
                axis.title=element_blank(),axis.ticks=element_blank())
draw(p_trace,"06_same_receiver",5.55)
# %% [markdown]
# ## Same receiver and route type, two levels of cushion
#
# Read each line horizontally. The same set of route types contributes to both endpoints. These routes use a fixed one-second window after the snap. They include earlier throws than the Combine clock comparison.
# %%
m <- copy(matched)
m[,row:=frank(tight,ties.method="first"),by=draft_year]
m[,lab:=sprintf("%d   /   %d receivers",draft_year,.N),by=draft_year]
long <- melt(m,id.vars=c("lab","row"),measure.vars=c("tight","off"),variable.name="start")
p_gap <- ggplot(m)+
  geom_segment(aes(x=tight,xend=off,y=row,yend=row),linewidth=.85,colour="#A4BAC3")+
  geom_point(data=long,aes(x=value,y=row,shape=start,colour=start),size=2.6)+
  scale_shape_manual(values=c(tight=15,off=16),labels=c("Tight  (3 yards or less)","Off  (more than 6 yards)"))+
  scale_colour_manual(values=c(tight=rust,off=teal),labels=c("Tight  (3 yards or less)","Off  (more than 6 yards)"))+
  facet_wrap(~lab,nrow=1,scales="free_y")+
  scale_x_continuous(breaks=c(4,5,6,7),limits=c(3.84,7.16),expand=c(0,0))+
  labs(title="Every matched receiver gained more ground with room to start",
       subtitle="Each line compares the same rookie on the same route types. The average difference was 1.10 yards.",
       x="Downfield yards gained from 1 to 2 seconds after the snap",y=NULL,
       caption="NFL Big Data Bowl 2027   /   2,751 regular-season routes, 55 rookies. At least two throws in each distance band per route type.\nOrdered by tight-cushion progress within each class. Pre-snap distance cannot establish contact.")+
  style()+theme(panel.grid.major.y=element_blank(),axis.text.y=element_blank())
draw(p_gap,"01_matched_receivers",5.9)
# %%
plot_players <- rbindlist(list(main_fit$train,main_fit$test),fill=TRUE)
strength <- plot_players[,.(receivers=.N,rho=cor(tempo,actual,method="spearman")),by=draft_year]
export(strength,"pace_association")
plot_players <- merge(plot_players,strength,by="draft_year")
plot_players[,lab:=sprintf("%d   /   n = %d   /   rank r = %.2f",draft_year,receivers,rho)]
p_pace <- ggplot(plot_players,aes(tempo,actual))+
  geom_vline(xintercept=0,linetype=2,colour="#9DAFB8")+
  geom_point(aes(colour=draft_year==2025),size=2.8,alpha=.87)+
  scale_colour_manual(values=c("FALSE"=navy,"TRUE"=teal),guide="none")+
  facet_wrap(~lab,nrow=1)+scale_x_continuous(breaks=c(-.8,-.4,0,.4))+
  labs(title="Combine pace did not rank rookies consistently across classes",
       subtitle="Each point represents one receiver. The 2025 receivers were held out of the primary model fit.",
       x="Combine speed relative to each drill's training average (yards per second)",
       y="Adjusted progress (yards)",
       caption="NFL Big Data Bowl 2027   /   58 wide receivers, 3,853 routes. Spearman rank correlations are descriptive.\nProgress covers seconds 1 to 2. Training-only adjustment includes route, alignment, coverage, cushion and red-zone position.")+
  style()
draw(p_pace,"02_combine_transfer",4.9)
# %% [markdown]
# ## Use only earlier classes for the forecast
#
# This figure shows the two chronological comparisons and two 2025 sensitivity checks. In the coverage row, both models also know man versus zone. The expanded sample removes the Combine testing and season-volume criteria at scoring. For the reverse-time stability folds and the full sequence of Combine additions, see the earlier table.
# %%
play_plot <- copy(film_refits[c(2L,1L,3L,4L)])
play_plot[,row:=4:1]
play_plot[,lab:=c("2024 rookies","2025 rookies","2025  /  coverage added","2025  /  broader sample")]
play_plot[,detail:=sprintf("%d receivers    %s routes",n,format(routes,big.mark=",",trim=TRUE))]
p_models <- ggplot(play_plot)+
  annotate("rect",xmin=-.303,xmax=.305,ymin=2.58,ymax=3.42,fill="#EAF5F2")+
  annotate("segment",x=c(0,.1,.2),xend=c(0,.1,.2),y=.61,yend=4.46,colour=c("#678698","#CDDFE4","#CDDFE4"),linewidth=.5)+
  annotate("text",x=-.293,y=4.95,label="TEST CLASS",colour=gray,hjust=0,fontface="bold",size=3.35)+
  annotate("text",x=c(-.126,-.056),y=4.95,label=c("WITHOUT","WITH"),colour=gray,fontface="bold",size=3.35)+
  annotate("text",x=.105,y=4.95,label="ERROR REDUCTION  /  YARDS",colour=gray,fontface="bold",size=3.35)+
  annotate("text",x=c(0,.1,.2),y=.18,label=c("0.00","0.10","0.20"),colour=gray,size=3.5)+
  geom_text(aes(x=-.293,y=row+.135,label=lab),hjust=0,size=3.69,colour=navy,fontface="bold")+
  geom_text(aes(x=-.293,y=row-.185,label=detail),hjust=0,size=3.19,colour=gray)+
  geom_text(aes(x=-.126,y=row,label=sprintf("%.3f",baseline)),size=3.95,colour=navy)+
  geom_text(aes(x=-.056,y=row,label=sprintf("%.3f",with_space)),size=3.95,colour=teal,fontface="bold")+
  geom_segment(aes(x=lo,xend=hi,y=row,yend=row),linewidth=1.1,colour=teal)+
  geom_point(aes(x=reduction,y=row),size=3.35,colour=teal,shape=21,fill=teal,stroke=.8)+
  geom_text(aes(x=hi+.012,y=row,label=sprintf("%.3f",reduction)),size=3.7,colour=navy,hjust=0)+
  coord_cartesian(xlim=c(-.303,.30),ylim=c(-.08,5.25),expand=FALSE,clip="off")+
  labs(title="Adding cushion lowered route error in both forward tests",
       subtitle="Mean absolute error in yards per route, with every receiver weighted equally. Lines show 95% bootstrap intervals.",
       caption="NFL Big Data Bowl 2027   /   Train on earlier classes only. Baseline uses route, alignment and red zone. Refit 2,000 times.\nCoverage adds man or zone to both models. The broader test includes rookies with incomplete tests or fewer than ten routes.")+
  style()+theme(panel.grid.major=element_blank(),axis.text=element_blank(),axis.title=element_blank(),
                axis.ticks=element_blank())
draw(p_models,"03_play_benchmark",4.55)
# %% [markdown]
# ## Six yards at the Combine, measured again on an NFL go
#
# Reset at three downfield yards in both settings. Follow the receiver for his own 3-to-9 yard Combine time. The length of each colored bar is the net downfield displacement after the reset. A 6-yard Combine bar is the definition of the reference. The two game averages allow shortfalls and overruns.
# %%
scale_rows <- copy(yardage)
scale_rows[,row:=c(3,2,1)]
scale_rows[,lab:=c("Combine","Off","Tight")]
scale_rows[,detail:=sprintf("%d %s",reps,c("drill reps","routes","routes"))]
scale_rows[,center:=3+downfield/2]
scale_rows[,finish:=3+downfield]
palette_clock <- c(Combine=navy,Off=teal,Tight=rust)
p_clock <- ggplot(scale_rows)+
  annotate("rect",xmin=3,xmax=9,ymin=.5,ymax=3.51,fill="#EFF4F5")+
  annotate("segment",x=3:9,xend=3:9,y=.5,yend=3.51,colour="white",linewidth=1)+
  annotate("text",x=3:9,y=3.76,label=as.character(3:9),size=3.9,fontface="bold",colour=navy)+
  annotate("text",x=6,y=4.2,label="DOWNFIELD YARDS FROM THE STARTING POSITION",size=3.45,fontface="bold",colour=gray)+
  annotate("text",x=10.05,y=3.76,label="SHORT OF 9",size=3.5,fontface="bold",colour=gray)+
  geom_rect(aes(xmin=3,xmax=finish,ymin=row-.28,ymax=row+.28,fill=setting))+
  geom_text(aes(center,row,label=sprintf("+%.2f yd",downfield)),colour=paper,fontface="bold",size=4.4)+
  geom_text(aes(x=1.36,y=row+.12,label=lab,colour=setting),hjust=0,fontface="bold",size=4.35)+
  geom_text(aes(x=1.36,y=row-.16,label=detail),hjust=0,colour=gray,size=3.3)+
  geom_text(aes(x=10.05,y=row,label=sprintf("%.2f yd",short_of_nine)),fontface="bold",colour=navy,size=4.3)+
  annotate("segment",x=3,xend=3,y=.45,yend=3.59,linewidth=.7,colour=navy)+
  annotate("segment",x=9,xend=9,y=.45,yend=3.59,linewidth=.7,colour=navy,linetype=2)+
  annotate("text",x=1.36,y=.08,hjust=0,label="The 0.47-yard gap",fontface="bold",size=4.5,colour=navy)+
  annotate("text",x=1.36,y=-.36,hjust=0,label="0.32 yd from a less direct path   +   0.15 yd from covering less ground",size=3.94,colour=navy)+
  scale_fill_manual(values=palette_clock)+scale_colour_manual(values=palette_clock)+
  coord_cartesian(xlim=c(1.25,10.94),ylim=c(-.6,4.42),expand=FALSE)+
  labs(title="How far did each rookie get on his own Combine clock?",
       subtitle="Start at yard three. Stop after the receiver’s Combine time to yard nine, averaging 0.84 seconds across 33 rookies.",
       caption="NFL Big Data Bowl 2027   /   466 matched go routes with a throw at or after 3 s. Each receiver counts equally.\nTight means at most 3 yards of cushion. Off means more than 6. The 95% receiver bootstrap interval for the gap is 0.30–0.64 yd.")+
  style()+theme(legend.position="none",panel.grid.major=element_blank(),axis.text=element_blank(),
                axis.title=element_blank(),axis.ticks=element_blank())
draw(p_clock,"04_combine_clock",5.55)
# %% [markdown]
# ## A weekly film decision
#
# The traced paths are two real, anonymized snaps selected by the rule above. Both are labeled wide go routes against zone outside the red zone. Rotate leftward plays and move the origin to the receiver at one second. The receiver travels fewer yards on A. B has more room, travels farther and still falls farther below its context benchmark. The quarterback targeted A at 2.0 s and threw elsewhere at 2.4 s on B. The chart poses a film question, without assigning blame.
# %%
ink <- c(A=rust,B=teal)
field <- data.table(x=0:5)
mark <- CJ(x=seq(0,5,.2),y=c(0,6))
endpoints <- clip_paths[tick==20]
clip_labels <- c("Cushion before snap","Distance traveled","Downfield progress",
                 "Ignoring cushion","Including cushion")
cell_values <- rbind(clip_demo$cushion,clip_demo$travel,clip_demo$actual,clip_demo$shortfall0,clip_demo$shortfall1)
cell_text <- data.table(x=rep(c(11.25,13.50),each=5),y=rep(c(4.95,4.24,3.53,1.67,.82),2),
    lab=sprintf("%.2f",as.vector(cell_values)),clip=rep(c("A","B"),each=5))
cell_text[,pick:=.I %in% c(4L,10L)]
p_clips <- ggplot()+
  annotate("rect",xmin=0,xmax=5,ymin=0,ymax=6,fill="#EAF3F1",colour="#C1D5D5")+
  geom_segment(data=field,aes(x=x,xend=x,y=0,yend=6),colour="white",linewidth=1)+
  geom_segment(data=mark,aes(x=x,xend=x,y=y,yend=ifelse(y>0,5.87,.13)),colour="#AEC9C6",linewidth=.4)+
  annotate("text",x=0:5,y=-.32,label=as.character(0:5),size=3.45,colour=gray)+
  annotate("text",x=-.27,y=c(0,2,4,6),label=c("0","2","4","6"),size=3.45,colour=gray)+
  annotate("text",x=-.86,y=3,label="Across field (yd)",angle=90,size=3.7,colour=navy)+
  annotate("text",x=2.5,y=-.84,label="Downfield (yd)",size=3.7,colour=navy)+
  geom_path(data=clip_paths,aes(forward,across,group=clip,colour=clip,linetype=clip),linewidth=1.05)+
  geom_point(data=clip_paths[tick>10],aes(forward,across,colour=clip,shape=clip),size=2.05)+
  geom_point(data=endpoints,aes(forward,across,colour=clip,shape=clip),size=3.3)+
  geom_text(data=endpoints,aes(forward+.41,across,label=clip,colour=clip),fontface="bold",size=5)+
  annotate("point",x=0,y=0,shape=21,size=3,fill=navy,colour="white")+
  annotate("text",x=.44,y=5.59,hjust=0,label="1.0 to 2.0 s",size=3.5,fontface="bold",colour=navy)+
  annotate("text",x=6,y=5.83,hjust=0,label="MEASURE  /  YARDS",size=3.45,fontface="bold",colour=gray)+
  annotate("text",x=c(11.25,13.5),y=5.83,label=c("A","B"),size=5,fontface="bold",colour=c(rust,teal))+
  annotate("segment",x=6,xend=14.43,y=c(5.43,2.1),yend=c(5.43,2.1),linewidth=.45,colour="#BBD0D5")+
  annotate("text",x=6,y=c(4.95,4.24,3.53,1.67,.82),hjust=0,label=clip_labels,size=3.95,colour=navy)+
  annotate("text",x=6,y=2.52,hjust=0,label="YARDS BELOW EXPECTATION",size=3.45,fontface="bold",colour=gray)+
  geom_rect(data=cell_text[pick==TRUE],aes(xmin=x-.88,xmax=x+.88,ymin=y-.34,ymax=y+.34,fill=clip))+
  geom_text(data=cell_text[pick==FALSE],aes(x,y,label=lab),colour=navy,size=4.15)+
  geom_text(data=cell_text[pick==TRUE],aes(x,y,label=lab),colour=paper,fontface="bold",size=4.15)+
  annotate("text",x=6,y=-.35,hjust=0,label="First clip to review",size=4.05,fontface="bold",colour=navy)+
  annotate("text",x=11.25,y=-.35,label="A",size=5,fontface="bold",colour=rust)+
  annotate("segment",x=11.72,xend=13.01,y=-.35,yend=-.35,colour=gray,linewidth=.7,
           arrow=grid::arrow(length=grid::unit(.09,"inches"),type="closed"))+
  annotate("text",x=13.5,y=-.35,label="B",size=5,fontface="bold",colour=teal)+
  scale_colour_manual(values=ink)+scale_fill_manual(values=ink)+
  scale_shape_manual(values=c(A=15,B=16))+scale_linetype_manual(values=c(A="solid",B="22"))+
  coord_fixed(xlim=c(-1.12,14.68),ylim=c(-1.14,6.17),expand=FALSE,clip="off")+
  labs(title="Which go route would you review first?",
       subtitle="Same rookie, same game, both split wide against zone. Accounting for cushion switches the choice from A to B.",
       caption="NFL Big Data Bowl 2027   /   Paths start one second after the snap. Each mark is 0.1 s. Shading identifies the larger shortfall.\nA was targeted at 2.0 s. The pass went elsewhere at 2.4 s on B. Check the assignment before grading either release.")+
  style()+theme(legend.position="none",panel.grid.major=element_blank(),axis.text=element_blank(),
                axis.title=element_blank(),axis.ticks=element_blank())
draw(p_clips,"05_weekly_clips",6.05)
# %% [markdown]
# ## How a coach could use the comparison
#
# For a receiver with at least three eligible plays, start with the largest shortfall and a comparable route. Confirm the call and leverage. Compare time to three yards, distance traveled and net downfield progress. A detour can be intentional. If every route beats the benchmark, use the clip for comparison without a negative label.
#
# The replay changes which clip gets seen. It cannot establish that the alternative is a better teaching clip. The sample misses quick throws and many low-volume rookies. Shared quarterbacks and opponents may make receiver-only intervals too narrow. The next test should ask blinded coaches to grade the two lists on a new class.
#
# AI assistance supported coding, checking and drafting. This notebook uses the official competition inputs only.
# %%
# The prose and charts describe the attached data release. Fail loudly on a changed release.
stopifnot(identical(flags$personal,c(46L,26L,20L,46L,19L,5L,46L,34L,3L,9L)),
  flags[1L,shared==51L & both==27L & changed==43L & one_rep==30L & receivers_own==19L],
  flags[rule=="0.25 yd",both==5L],flags[rule=="5 Hz",changes_from_main_personal==0L & changes_from_main_shared==0L],
  chosen$slot==1L,chosen$man==1L,!chosen$target,round(chosen$cushion,2)==1.67,chosen$release==3.4,
  round(chosen$clock,3)==.848,
  identical(round(trace_stats$travel,2),c(6,6.71)),identical(round(trace_stats$downfield,2),c(6,5.17)),
  identical(round(trace_stats$across,2),c(.1,4.25)),identical(round(trace_stats$shortfall,2),c(0,.83)),
  nrow(direct)==33L,sum(direct$routes)==466L,meeting$weeks[1]==145L,
  meeting$changed[1]==41L,meeting$routes[1]==914L,selected_pair$routes==8L,
  identical(round(clip_demo$cushion,2),c(1.96,9.75)),
  identical(round(clip_demo$shortfall1,2),c(1.55,2.17)),
  identical(round(clip_demo$actual,2),c(3.05,3.72)),identical(clip_demo$target,c(TRUE,FALSE)),
  identical(round(clip_demo$release,1),c(2,2.4)),all(clip_demo$man==0 & clip_demo$red==0 & clip_demo$alignment=="WR"),
  abs(geometry_check[1:2,sum(component)]-clocks[sample=="Matched GO" & measure=="short",gap])<1e-8,
  identical(round(geometry_check$component[1:3],2),c(.15,.32,.47)),
  identical(round(play_scores$mae[1:4],3),c(.744,.648,.653,.656)),
  identical(round(c(primary_result$mean_only,primary_result$baseline,primary_result$with_pace),4),c(.2348,.2590,.2587)))
cat("Release checks passed. All reported figures use de-identified or aggregate results.\n")
print(sessionInfo())
