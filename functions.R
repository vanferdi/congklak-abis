####################################################################
# define the congklak board

# store the number of shells that are in each pocket in a vector
# i = 1 is the top left pocket, continuing clockwise to
# i = 12 is the bottom left pocket
# and i = 13 is the "store house" pocket

initialize_board <- function(pocket_contents=NULL) {
	
	if (is.null(pocket_contents) == TRUE) {
		# if no pocket contents are supplied
		# initialize to the board to the standard starting setup of 7 shells per pocket
		# and zero shells in the store house pocket
		board <- c(rep(7,12),0)
	} else {
		# if pocket contents are supplied, make sure there are 13 entries
		# and then fill the board with those entries
		if (length(pocket_contents) == 13) {  # if so, then proceed
			board <- pocket_contents
		} else {  # if not, throw an error
			stop("pocket_contents is not a vector of length 13 - oh noooo!")
		}
	}
	
	return(board)
}

# example usage
board <- initialize_board()
board
board <- initialize_board(c(0,0,1,2,3,4,1,1,1,1,1,1,25))
board

####################################################################
# create an ASCII drawing of the board that prints to the console
# the board shows the number of shells in each pocket

draw_board <- function(board) {
	spacer <- function(n) {
		if (nchar(n) == 1) { x <- paste0(" ",n) }
		if (nchar(n) > 1) { x <- paste0(n) }
		return(x)
	}
	a <- spacer(board[1])
	b <- spacer(board[2])
	c <- spacer(board[3])
	d <- spacer(board[4])
	e <- spacer(board[5])
	f <- spacer(board[6])
	g <- spacer(board[7])
	h <- spacer(board[8])
	i <- spacer(board[9])
	j <- spacer(board[10])
	k <- spacer(board[11])
	l <- spacer(board[12])
	m <- spacer(board[13])
	
	print("-------------------------------------------", quote=F)
	print(paste0("|    | (",a,") (",b,") (",c,") (",d,") (",e,") (",f,") |    |"), quote=F)
	print(paste0("| ",m," | ============================= |    |"), quote=F)
	print(paste0("|    | (",l,") (",k,") (",j,") (",i,") (",h,") (",g,") |    |"), quote=F)
	print("-------------------------------------------", quote=F)
}

# example usage
board <- initialize_board()
draw_board(board)

####################################################################
# deposit one shell into each board pocket listed in the variable "depos"
# depos is a vector of pocket indeces, ex: c(2,3,4) means one shell will
# be added into pockets 2, 3 and 4
# if a pocket appears in the list n times, n shells will be added to it

deposit <- function(board,depos) {
	for (i in depos) {
		board[i] <- board[i]+1
	}
	return(board)
}

# example usage
depos <- c(1,1,2,2,3,3,3,4,5,13)  # add one shell into each of these pockets
board <- deposit(board,depos)
draw_board(board)

####################################################################
# support function that reformats the pocket indeces

# if you pick up 20 shells in pocket 4, you will deposit one in each pocket
# starting with pocket 5, making 1 full lap of the board, and ending in pocket 11
# the function reducer() converts the run of shells picked up into
# a list of the pocket indeces that they will be deposited into
# length(run) = the number of shells picked up
# run = the pre-formatted indeces of the pockets the shells will be dropped into

reducer <- function(run) {
	depos <- run-(floor(run/13)*13)
	depos[depos==0] <- 13
	return(depos)
}

# example usage
pocket_chosen <- 4
shells_picked_up <- 20
run <- seq(pocket_chosen+1,pocket_chosen+shells_picked_up)
depos <- reducer(run)
depos

head(depos,1)  # the pocket you start playing into: 5
tail(depos,1)  # the pocket you end in: 11

##############################################
# full example of depositing shells into board

pocket_chosen <- 4
shells_picked_up <- 20
run <- seq(pocket_chosen+1,pocket_chosen+shells_picked_up)
board <- initialize_board()
draw_board(board)
board <- deposit(board,reducer(run))
draw_board(board)

####################################################################
# play out one pocket

# choose one pocket (1 through 12)
# pick up all the shells in that pocket and play them into the subsequent pockets
# if you end up on a pocket with shells > 0, pick those shells up and keep going
# if you end up in a pocket with 0 shells, end the move (exit code 0) and end your turn
# if you end up in the goal (pocket 13), end the move (exit code 1) and choose your next pocket
# if you attempted to start a turn with an empty pocket, that's not allowed (exit code -1)
playit <- function(board,pocket,verbose=TRUE) {
	if (verbose == TRUE) {
		print("starting board:", quote=F)
		draw_board(board)
	}
	moves <- 0
	stillgoing = TRUE
	
	while (stillgoing == TRUE) {
		number_picked_up <- board[pocket]  # the number of shells you pick up
		
		# check if the pocket is playable (i.e. has any shells in it) or not
		if (number_picked_up > 0) {
			if (verbose == TRUE) {
				print(paste("playing pocket",pocket), quote=F)
				print(paste("picked up",number_picked_up,"shells"), quote=F)
			}
			moves <- moves+1  # for counting the number of pockets played in 1 turn
			board[pocket] <- 0  # empty the pocket when you pick the shells up
			starton <- pocket+1  # this is the first pocket to deposit into
			endon <- pocket+number_picked_up  # last pocket to deposit into
			depos <- reducer(starton:endon)  # convert seq to pockets (indexed 1 through 13)
			board <- deposit(board,depos)  # add one shell to each deposit pocket
			if (verbose == TRUE) { draw_board(board) }  # print board after each move in the turn
			
			# check if your last deposit was made into the goal or not
			if (reducer(endon) == 13) {  # it did end in the goal
				stillgoing = FALSE
				if (verbose == TRUE) { print("LANDED IN GOAL, CONTINUE", quote=F) }
				outcome <- 1
			} else {  # it didn't end in the goal
				# check if your last deposit was made into an empty pocket
				# if so, there will be one shell in the endon pocket
				if (board[reducer(endon)] == 1) {  # if yes, end the turn
					stillgoing = FALSE
					if (verbose == TRUE) { print("LANDED IN EMPTY POCKET, STOP", quote=F) }
					outcome <- 0
				} else {  # otherwise, keep going
					pocket <- reducer(endon)  # set what the new pocket is
				}
			}
		} else {  # if the pocket was not playable, end the turn
			stillgoing = FALSE
			if (verbose == TRUE) { print("PLAYING EMPTY POCKET, INVALID", quote=F) }
			outcome <- -1  # code for attempting to start a turn on an empty pocket
		}
	}  # while statement end
	return(list(board,moves,outcome))
}

# example usage
board <- initialize_board(c(25,0,1,1,1,1,1,1,1,1,1,1,0))  # set the number of shells
playit(board,pocket=1,verbose=F)  # play the 25 shells in pocket 1
# set verbose=T to print each updated board state and commentary to the console

####################################################################
# tree search functions

remove_final12s <- function(path,x) {
	while (path[length(path)] == x) {
		path <- path[-length(path)]
	}
	return(path)
}

# example usage
path <- c(1,2,3,12,12,12)
remove_final12s(path,12)

# increase the last number in the path by 1
increase_last <- function(path) {
	path[length(path)] <- path[length(path)]+1
	return(path)
}

# example usage
path <- c(1,4,6)
increase_last(path)

# check if path is composed of all 12s
all_12s <- function(path,x) {
	ans <- FALSE
	if (length(path) == 1) {  # if there's only one number in the path
		if (path[1] == x) { ans <- TRUE }
	} else {  # if there are multiple numbers in the path
		if (path[1] == x && var(path) == 0) { ans <- TRUE }
	}
	return(ans)
}

# example usage
path <- c(1,12,5)
path <- c(12,12,12,12)
path <- c(12)
path <- c(2,2,2)
all_12s(path,12)


####################################################################
# END
####################################################################