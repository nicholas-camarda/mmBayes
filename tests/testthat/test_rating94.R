source(testthat::test_path("../../scripts/rating94/model.R"), local = TRUE)

test_that("paired games preserve order invariance and require connected schedules", {
    a <- data.frame(game_id = 1:6, team_id = c(1,1,1,2,2,3),
        opponent_team_id = c(2,2,3,3,3,4), location = c(1,-1,0,1,0,-1),
        team_score = 67:72, opponent_team_score = c(70,62,80,77,60,69),
        poss = 70, home_conference_id = 1, away_conference_id = 2)
    b <- transform(a, team_id = opponent_team_id, opponent_team_id = team_id,
        team_score = opponent_team_score, opponent_team_score = team_score, location = -location)
    set.seed(9)
    x <- rating_draws(rbind(a,b), 1:4, 100)
    set.seed(9)
    expect_equal(x, rating_draws(rbind(b,a), 1:4, 100))
    expect_equal(x$audit$games, 6)
    expect_error(rating_draws(rbind(a,b), 1:5, 10))
    expect_error(rating_draws(rbind(a,b)[rep(c(TRUE,TRUE,FALSE,FALSE,FALSE,TRUE),2),], 1:4, 10), "Disconnected")
    expect_error(rating_draws(rbind(a,b,a), 1:4, 10))
})

test_that("shared shifts cancel within conference and persist to the final", {
    slots <- lapply(LETTERS[1:4], function(team) list(type="slot",teams=team))
    game <- function(a,b) list(type="game",left=a,right=b)
    tree <- game(game(slots[[1]],slots[[2]]),game(slots[[3]],slots[[4]]))
    eta <- matrix(0,100,4,dimnames=list(NULL,LETTERS[1:4]))
    expect_equal(unname(play_tree(tree,eta,NULL)$win_prob),rep(.25,4))
    eta[,1:2] <- rep(c(-1,1),50)
    x <- play_tree(tree,eta,NULL)
    expect_equal(x$left$win_draws[,1],rep(.5,100))
    expect_equal(x$win_draws[,1],.5*plogis(eta[,1]))
    expect_true(all(x$sim == x$left$sim | x$sim == x$right$sim))
    expect_equal(apply(independent_draws(eta),2,sort),apply(eta,2,sort))
    expect_equal(season_likelihood(matrix(1,10,2),1),2*log(plogis(1)))
})

test_that("known play-in retains both original slots but only winner can advance", {
    slot <- list(type="slot",teams=c("A","B"))
    tree <- list(type="game",left=slot,right=list(type="slot",teams="C"))
    eta <- matrix(0,10,3,dimnames=list(NULL,LETTERS[1:3]))
    result <- play_tree(tree,eta,"B")
    expect_equal(result$left$win_prob,c(A=0,B=1))
    expect_equal(result$win_prob,c(B=.5,C=.5))
    expect_error(play_tree(tree,eta,"D"))
    expect_error(slope_draws(list(list(ll=c(1,2),mean_gap2=1)),0:1,2))
})

test_that("replay preserves distinct team names and rejects alias collisions", {
    expect_equal(replay_names(c("Gardner Webb","Other")),c("Gardner-Webb","Other"))
    expect_error(replay_names(c("Gardner-Webb","Gardner Webb")))
})

test_that("draws align by unique id even after column permutation", {
    x <- matrix(1:6,2,dimnames=list(NULL,c("C","A","B")))
    expect_equal(align_draws(x,c("A","B","C")),x[,c(2,3,1)])
    expect_error(align_draws(x,c("A","B","D")))
    expect_error(align_draws(x,c("A","B","B")))
    expect_error(align_draws(unname(x),c("A","B","C")))
})

test_that("compiled sensitivity kernels match the original R calculations", {
    folder <- testthat::test_path("../../scripts/rating94")
    source(file.path(folder,"repeat.R"),local=TRUE)
    Rcpp::sourceCpp(file.path(folder,"integrate.cpp"),env=environment())
    Rcpp::sourceCpp(file.path(folder,"moves.cpp"),env=environment())
    d <- rbind(c(-2,1,3),c(2,-1,-3),c(.25,.5,.75))
    grid <- seq(-.2,5,.02)
    calc <- integrate_grid(d,-.2,.02,length(grid))
    expect_equal(calc[,1],season_likelihood(d,grid),tolerance=1e-10)
    expect_equal(calc[11,2],3)
    expect_error(integrate_grid(d,0,0,2))
    set.seed(94)
    eta <- matrix(rnorm(4000*4),4000,dimnames=list(NULL,LETTERS[1:4]))
    slots <- lapply(LETTERS[1:4], function(team) list(type="slot",teams=team))
    game <- function(a,b,r) list(type="game",left=a,right=b,round=r)
    tree <- game(game(slots[[1]],slots[[2]],"R1"),game(slots[[3]],slots[[4]],"R1"),"R2")
    g <- flatten_bracket_games(play_tree(tree,eta,NULL),c(R1=1,R2=2))
    starts <- list(list(c(1L,3L,1L),c(1L,4L,4L)))
    sim <- simulate94(g,eta,94)
    expect_true(all(sim[,3]==sim[,1] | sim[,3]==sim[,2]))
    expect_equal(sim,simulate94(g,eta,94))
    expect_equal(fast_pair(g,sim,starts),search_entry_set(g,sim,starts))
})

test_that("raw checks separate duplicate rows from conflicting keys", {
    source(testthat::test_path("../../scripts/rating94/audit.R"),local=TRUE)
    rows <- data.frame(game=c(1,1,1,2),team=c(1,1,1,1),points=c(2,2,3,4))
    expect_equal(key_counts(rows,c("game","team")),c(repeats=1,conflicts=1))
    set.seed(618)
    x <- cbind(1,c(-1,0,1,-1,1))
    y <- c(1,3,4,2,3)
    draws <- draw_effects(x,y,rep(1,5),1000,4,TRUE)
    expect_equal(dim(draws),c(5L,1000L))
    expect_equal(mean(draws),mean(y),tolerance=.1)
})

test_that("archive ratings enforce cutoff, field identity and paired possession inputs", {
    source(testthat::test_path("../../scripts/rating94/archive_model.R"),local=TRUE)
    g <- data.frame(date=as.Date("2020-01-01")+0:5,w=c("a","b","c","a","d","c"),
        l=c("b","c","d","c","b","a"),ws=71:76,ls=61:66,location=c(1,0,1,-1,0,1),
        WFGA=60,LFGA=60,WOR=5,LOR=5,WTO=10,LTO=10,WFTA=10,LFTA=10,poss=69.75)
    cut <- max(g$date)
    ids <- letters[1:4]
    # Reversing field order must reverse the output.
    fit <- archive_rating(g,ids,cut)
    expect_equal(archive_rating(g,rev(ids),cut),rev(fit))
    expect_equal(archive_rating(g[6:1,],ids,cut),fit)
    expect_error(archive_rating(g,ids,cut-1))
    expect_error(archive_rating(g,c(ids,"x"),cut))
    expect_error(archive_rating(rbind(g,g[1,]),ids,cut))
    expect_error(archive_rating(transform(g,poss=70),ids,cut))
})

test_that("pace screening uses the duration of overtime only for eligibility", {
    source(testthat::test_path("../../scripts/rating94/archive_model.R"),local=TRUE)
    expect_equal(valid_pace(c(40,110,111,115,130,41),c(0,0,0,1,1,1)),
        c(TRUE,TRUE,FALSE,TRUE,FALSE,FALSE))
    expect_error(valid_pace(90,-1))
    expect_error(valid_pace(90,1.5))
    expect_error(valid_pace(90,NA))
})

test_that("archive ratings recover known strengths and home advantage without error", {
    source(testthat::test_path("../../scripts/rating94/archive_model.R"),local=TRUE)
    attack <- c(a=9,b=2,c=-4,d=-7)
    allow <- c(a=-6,b=1,c=3,d=2)
    pairs <- t(combn(names(attack),2))
    g <- do.call(rbind,lapply(c(1,0,-1),function(side) data.frame(x=pairs[,1],y=pairs[,2],side)))
    # An uneven home schedule keeps a sign error from cancelling out.
    g <- g[-(13:16),]
    score <- function(team,rival,side) .6975*(100+attack[team]+allow[rival]+3*side)
    first <- score(g$x,g$y,g$side)
    second <- score(g$y,g$x,-g$side)
    won <- first>second
    d <- data.frame(date=as.Date("2020-01-01")+seq_along(won),w=ifelse(won,g$x,g$y),
        l=ifelse(won,g$y,g$x),ws=pmax(first,second),ls=pmin(first,second),
        location=ifelse(won,g$side,-g$side),WFGA=60,LFGA=60,WOR=5,LOR=5,WTO=10,LTO=10,
        WFTA=10,LFTA=10,poss=69.75,ot=0)
    known <- unname(11.5*log((100+attack)/(100+allow)))
    expect_equal(archive_rating(d,names(attack),max(d$date)),known)
    # A long game counts only under the pace screen that allows for its overtime.
    long <- transform(d[1,],date=date+100,ls=1,WFGA=110.25,LFGA=110.25,poss=120,ot=2)
    all_games <- rbind(d,long)
    expect_equal(archive_rating(all_games,names(attack),long$date),known)
    expect_false(isTRUE(all.equal(archive_rating(all_games,names(attack),long$date,TRUE),known)))
})

test_that("effective draws fall when a few strength draws dominate", {
    Rcpp::sourceCpp(testthat::test_path("../../scripts/rating94/integrate.cpp"),env=environment())
    d <- rbind(c(6,5),c(-6,-5),c(-4,-6),c(.5,-.5))
    w <- apply(plogis(1.5*d),1,prod)
    calc <- integrate_grid(d,0,.5,5)
    expect_equal(calc[4,2],sum(w)^2/sum(w^2))
    expect_lt(calc[4,2],2)
    expect_equal(calc[1,2],4)
})
