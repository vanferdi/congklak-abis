# congklak-abis

Find the best first moves in the Indonesian board game congklak

SPOILER ALERT: this code reveals moves in the game congklak that can score up to 83 points on the first move.

### Get started

Open `congklak.R` and run the code in there. The comments in that file will explain what's going on.

Some functions are stored in `functions.R` and these are automatically loaded for you by the code in `congklak.R` using `source()`. But see the comments in `functions.R` to understand what those functions do.

### Tree search

This code conducts a tree search over all possible sequences of plays for the first move of the game. Since it takes a long time to search the tree, you can search starting from any specified initial pocket played or initial set of moves. This starting point for the search is set in line 187. Hit your esc key when you want to end the search - or let it run until it reaches the end of the search itself. This is an unknowlable length of time, so do be prepared. You can end the search at any time and still view the moves it found so far.


### Output

The output of this code is a dataframe called `df` , where each row is one move and the 4 columns are: <br>
1) the sequence of pockets played (the "path" of decision points, i.e. pockets chosen, during the move) <br>
2) the total number of pockets that are picked up during the move (higher numbers here means the move takes longer to play IRL) <br>
3) the score acheived by the move <br>
4) an exit code (0, 1, or -1) stating how the tree branch ended for this move. (These entries will all be 0, and if they aren't that means there was an error in the code.)

The only paths saved to `df` are complete and valid plays (exit code 0) that ended in a score higher than a minimum score, which you can set in line 184.

### Enjoy!

The maximim score (for the 6 pocket version of this game) is 84 points, and so far the highest score for the moves I've discovered is 83! Perhaps, this is the true congklak "abis" move - leaving a single shell for your opponent to play, rather than taking all 84 for yourself.

"Abis" is a Bahasa Indonesia word with a slang meaning of "ultimate!!!"