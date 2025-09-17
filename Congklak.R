source("./functions.R", echo = FALSE)
# loads these functions I wrote:
# initialize_board()
# draw_board()
# deposit()
# reducer()
# playit()

####################################################################
# Question: 
# What is the best first move in the Indonesian game Congklak?


####################################################################
# how to play congklak
####################################################################

# choose any pocket (numbered 1-12) to play
# pick up the shells in that pocket and distribute them one by one,
# in clockwise order, into every pocket

# the pocket on the left (#13) is special
# you can only deposit shells into it - you can't play that pocket
# the number of shells in this pocket at the end of the game is your score

# this code is designed to play a single player's opening move
# in order to find out what the highest-scoring opening move is
# or which sequences of moves can achieve the maximum score of 84
# so far I've only found moves that score 83

# this is the opening configuration of the board: 7 shells in each pocket
board <- initialize_board()
board

# play pocket #6
playit(board,pocket=6)

# on this move, you pick up 7 shells from pocket 6 and land in the goal
# whenever you land in the goal, you get to choose which pocket to play next

# let's go back to the starting board and see what would happen if we played 
# pocket #1 first
playit(initialize_board(),pocket=1)

# when you play pocket 1, you don't land in the goal, you land in pocket 8
# so you pick up the shells in pocket 8 and keep playing
# on this move, you have to pickup of shells 9 times after your first move
# before you land in the goal

# whenever you land in an empty pocket, your turn is over
# this is the end of the first move
# we record what the score was for that first move


####################################################################
# For each of the 12 pockets, calculate move to depth = 1 
####################################################################

outcomes <- function(board) {
	score <- rep(0,12)
	moves <- rep(0,12)
	outcome <- rep(0,12)
	
	for (i in 1:12) {
		x <- board  # start fresh with the original input board
		print("========================================", quote=F)
		print(paste0("playing pocket #",i), quote=F)
		print("========================================", quote=F)
		result <- playit(x,i)
		x <- result[[1]]
		score[i] <- x[13]
		moves[i] <- result[[2]]
		outcome[i] <- result[[3]]
		print("", quote=F)
	}
	
	pocket <- seq(1,12)
	df <- data.frame(pocket,moves,score,outcome)
	return(df)
}

# can give it any board you want and see the outcome
board <- c(58,1,1,1,1,1,1,1,1,1,1,1,0)
df <- outcomes(board)
df

# result for the initial board - first move of the game
board <- initialize_board()
df <- outcomes(board)

# pocket = the pocket that you chose to play on the first move
df
"  pocket moves score outcome
1       1     9     6       0   <- end in empty pocket
2       2     3     2       1   <- landed in goal
3       3     9     6       0
4       4     5     3       1
5       5     9     6       0
6       6     1     1       1
7       7     6     4       1
8       8     9     6       0
9       9     7     5       1
10     10     8     6       1
11     11     2     2       1
12     12     9     7       0"

# these are the moves that don't end your turn yet
go <- which(df$outcome == 1)
go
# 2  4  6  7  9 10 11


####################################################################
# play through one pre-specified path
####################################################################

# play any given sequence of pockets
# this sequence specifies which decision to make (on which pocket to play)
# when the play from the previous decision lands in the goal
# if the play lands in the goal, play the next pocket in the path
# runs until lands in empty pocket or plays the entire given path
play_path <- function(board,path,verbose=TRUE) {
	stillplaying <- TRUE
	i <- 1
	moves <- 0
	
	while (stillplaying == TRUE) {
		if (verbose==TRUE) { print(paste("playing pocket",path[i])) }
		x <- playit(board,pocket=path[i],verbose)  # play current pocket on current board
		board <- x[[1]]
		moves <- moves + x[[2]]
		outcome <- x[[3]]
		
		if (outcome == 1) {  # landed in goal
			i <- i+1  # then play the next pocket in the path
		} else {
			stillplaying <- FALSE
			if (verbose==TRUE) { print(paste("exit with outcome",outcome),quote=F) }
		}
		
		if (i > length(path)) { stillplaying <- FALSE }
	}
	
	# print what path was played
	path_string <- paste(path[1:i],collapse="-")
	
	#print(paste("total number of moves: ",moves),quote=F)
	
	#d <- data.frame(path_string,outcome)
	#names(d) <- c("path","outcome")
	#return(d)
	
	return(list(board,path_string,outcome,moves))
}

# example usage
path <- c(2,3,5)  # at each decision point, choose these pockets in this order
board <- initialize_board()
play_path(board,path)

result <- play_path(board,path,verbose=FALSE)
result[[1]]  # the final state of the board
result[[2]]  # the decision points played (the "path" played)
result[[3]]  # outcome (exit codes 0, 1, or -1)
result[[4]]  # the number of pockets picked up when playing the path

####################################################################
# tree search
####################################################################

# to get all possible paths of length N
N <- 5   # 5
input_paths <- expand.grid(rep(list(1:12), N))
nrow(input_paths)  # 248832 in total

# this gives you an idea of the number of paths we have to search
# so we won't follow each one, instead we'll program a tree search
# with stopping criteria as soon as the path fails

####################################################################
# DO THE TREE SEARCH

# only save paths discovered if they had a final score of this or higher
score_threshold <- 80

# choose where to start the tree search
path <- 1  # initialize path at 1 to search the entire tree
path <- 7   # this starts the search partway through the tree at starting pocket 7
path <- c(7,7,2)  # this starts the search on path 7-7-2 (this is a good one for scores > 80)

board <- initialize_board()
top <- 12  # set to 12 (but set lower for development)

# save paths discovered to this dataframe
df <- data.frame("initialize",0,0,0)
names(df) <- c("path","moves","score","outcome")
df

keepgoing <- TRUE
while (keepgoing == TRUE) {
	result <- play_path(initialize_board(),path,verbose=F)
	r1 <- result[[1]]  # board array
	r2 <- result[[2]]  # path string
	outcome <- result[[3]]  # outcome number
	r4 <- result[[4]]  # number of moves  - I CHANGED THIS AND IT QUIT WORKING
	score <- r1[13]
	
	# only save the path if it has outcome = 0 (to not waste storage)
	# meaning it is a completed and valid path of moves
	# around 60% of the entries have other outcomes (1 and -1)
	if (outcome == 0 && score >= score_threshold) {
		df <- rbind(df,c(r2,r4,score,outcome))  # save this path's result
	}
	
	print(path,quote=F)
	print(paste("outcome is",outcome),quote=F)
	
	if (outcome == 1) {  # append 1 to path
		path <- c(path,1)
	} 
	if (outcome == 0 || outcome == -1) {
		# check if path is all 12s
		if (all_12s(path,top) == TRUE) {  
			keepgoing <- FALSE
		} else {
			# if not, remove the final 12s
			path <- remove_final12s(path,top)
			path <- increase_last(path)
		}
	}
}

# if this search goes on for too long, click on "stop" in the console
# or press the esc key
# df will contain all of the paths you found up until you exited the search

# if you want to see the start of the search
# run the line at while (keepgoing == TRUE) and immediately hit esc
# then scroll to the top of the console output

# check how many paths you found
# if this = zero you didn't find any, so go run the search for longer
nrow(df)

####################################################################
# post-process df - just run this once

# remove the first row from the dataframe - just run this once
# coz it'll keep removing the top row
df <- df[-1,]

# convert rows 2 and 3 to numerics (they're currently strings)
df[,2] <- as.numeric(df[,2])
df[,3] <- as.numeric(df[,3])

# check if there were any duplicate rows
dupes <- df[!duplicated(df), ]
nrow(dupes) == nrow(df)  # TRUE means no duplicates

####################################################################
# look at results

# see how many paths you discovered that met your criteria
nrow(df)

# see how many paths ended in each score
table(df$score)

# look at the paths
df

# find highest score
max(df$score) 

# show all paths with highest score
subset(df,score==max(df$score))


####################################################################
# notes from previous runs:

# these were some high scoring paths I found
# but I still haven't found one that scores 84 points!

# 82 points
p1 <- c(2,7,8,2,4,3,1,1,1,1,2,1,8,4,6,1,7,10,1,9,12,10,9,1,12,11,12,5,12,2,12,11,12,9,12,3,12,4,12,9,12,7,12,9,12,11,12,1) # 147 moves
p2 <- c(2,7,8,2,4,3,1,1,1,1,2,1,8,4,6,1,7,10,1,9,12,10,9,1,12,11,12,5,12,2,12,11,12,9,12,3,12,4,12,9,12,7,12,9,12,11,12,5) # 147
p3 <- c(4,6,2,2,3,2,3,2,6,12,3,1,6,3,2,6,11,5,10,2,6,6,7,11,3,4,12,10,12,2,4,12,9,12,2,12,10,12,4,12,7,12,9,12,11,12,5) # 143
p4 <- c(4,6,2,2,3,2,3,2,6,12,3,1,6,3,2,6,11,5,10,2,6,6,7,11,3,4,12,10,12,2,4,12,9,12,2,12,10,12,5,12,7,12,9,12,11,12,4) # 143
p5 <- c(4,6,2,2,3,2,3,2,6,12,3,1,6,3,2,6,11,5,10,2,6,9,1,11,8,1,9,5,7,12,12,11,11,12,3,12,5,12,7,12,10,12,9,12,1) # 147
p6 <- c(4,6,2,2,3,2,3,2,6,12,3,1,6,3,2,6,11,5,10,2,6,9,1,11,8,1,9,5,7,12,12,11,11,12,3,12,5,12,7,12,10,12,9,12,10) # 147
p7 <- c(6,1,5,9,1,4,1,4,1,6,11,7,7,11,12,2,1,6,3,4,10,8,3,4,11,1,7,9,6,12,11,11,2,10,12,12,2,12,7,12,11,12,8,12,10,12,3) # 148
p8 <- c(6,1,5,9,1,4,1,4,1,6,11,7,7,11,12,2,1,6,3,4,10,8,3,4,11,1,7,9,6,12,11,11,2,10,12,12,2,12,7,12,11,12,8,12,10,12,5) # 139

# 83 points
p9 <- c(7,7,2,3,1,2,3,3,4,1,11,2,3,1,1,2,9,10,5,2,3,7,12,1,5,12,7,11,9,12,12,1,12,4,12,11,12,3,12,9,12,6,12,4,12,6,12,8,12,10,12,9,12,1) # 139
p10 <- c(7,7,2,3,1,2,3,3,4,1,11,2,3,1,1,2,9,10,5,2,3,7,12,3,2,11,1,12,11,12,10,12,4,8,10,11,12,3,12,5,12,9,12,7,12,9,12,11,12,1) # 149
p11 <- c(9,6,7,3,8,3,3,2,1,4,7,2,4,5,8,9,6,2,6,12,10,4,12,12,6,12,11,12,4,12,6,12,8,12,10,12,11,12,2) # 151
p12 <- c(9,6,7,3,8,3,3,2,1,4,7,2,5,12,6,9,11,10,1,9,12,1,12,3,12,11,12,4,12,10,12,6,12,7,12,8,12,10,12,11,12,9) # 145

# show some of the boards after the move
play_path(initialize_board(),p9)   # other player will get the remaining point
play_path(initialize_board(),p10)  # other player will get the remaining point
play_path(initialize_board(),p11)  # you will get all 84 points
play_path(initialize_board(),p12)  # same board and result as p9

# p9 is the one with the least moves and the highest score, so far


####################################################################
# END
####################################################################