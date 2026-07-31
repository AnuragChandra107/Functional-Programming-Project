{- 
   DomsMatch: code to play a dominoes match between two players.
   
   The top level function is domsMatch - it takes five arguments:
       games - the number of games to play
       target - the target score to reach
       player1, player2 - two DomsPlayer functions, representing the two players
       seed - an integer to seed the random number generator
   The function returns a pair showing how many games were won by each player.

   The functions of type DomsPlayer must take four arguments:
       The current Hand
       The current Board
       The Player (which will be one of P1 or P2)
       The current Scores
   The function returns a tuple containing the Domino to play and End to play it on.

   Stub with types provided by Emma Norling (October 2023).

   You should add your functions and any additional types that you require to your own copy of
   this file. Before you submit, make sure you update this header documentation to remove these
   instructions and replace them with authorship details and a brief summary of the file contents.

   Similarly, remember you will be assessed not *just* on correctness, but also code style,
   including (but not limited to) sensible naming, good functional decomposition, good layout,
   and good comments.
 -}

module DomsMatch where
    import System.Random
    import Data.List
    import Data.Ord (comparing)


    -- types used in this module
    type Domino = (Int, Int) -- a single domino
    {- Board data type: either an empty board (InitState) or the current state as represented by
        * the left-most domino (such that in the tuple (x,y), x represents the left-most pips)
        * the right-most domino (such that in the tuple (x,y), y represents the right-most pips)
        * the history of moves in the round so far
     -}
    data Board = InitState | State Domino Domino History deriving (Eq, Show)
    {- History should contain the *full* list of dominos played so far, from leftmost to
       rightmost, together with which player played that move and when they played it
     -}
    type History = [(Domino, Player, MoveNum)]
    data Player = P1 | P2 deriving (Eq, Show)
    data End = L | R deriving (Eq, Show)
    type Scores = (Int, Int) -- P1’s score, P2’s score
    type MoveNum = Int
    type Hand = [Domino]
    {- DomsPlayer is a function that given a Hand, Board, Player and Scores will decide
       which domino to play where. The Player information can be used to "remember" which
       moves in the History of the Board were played by self and which by opponent
     -}
    type DomsPlayer = Hand -> Board -> Player -> Scores -> (Domino, End)

    {- domSet: a full set of dominoes, unshuffled -}
    domSet = [ (l,r) | l <- [0..6], r <- [0..l] ]

    {- shuffleDoms: returns a shuffled set of dominoes, given a number generator
       It works by generating a random list of numbers, zipping this list together
       with the ordered set of dominos, sorting the resulting pairs based on the random
       numbers that were generated, then outputting the dominos from the resulting list.
     -}
    shuffleDoms :: StdGen -> [Domino]
    shuffleDoms gen = [ d | (r,d) <- sort (zip (randoms gen :: [Int]) domSet)]

    domInHand :: Domino -> Hand -> Bool
    domInHand (l,r) hand = [ 1 | (dl, dr) <- hand, (dl == l && dr == r) || (dr == l && dl == r) ] /= []

    {- domsMatch: play a match of n games between two players,
        given a seed for the random number generator
       input: number of games to play, number of dominos in hand at start of each game,
              target score for each game, functions to determine the next move for each
              of the players, seed for random number generator
       output: a pair of integers, indicating the number of games won by each player
     -}
    domsMatch :: Int -> Int -> Int -> DomsPlayer -> DomsPlayer -> Int -> (Int, Int)
    domsMatch games handSize target p1 p2 seed
        = domsGames games p1 p2 (mkStdGen seed) (0, 0)
          where
          domsGames 0 _  _  _   wins               = wins
          domsGames n p1 p2 gen (p1_wins, p2_wins)
            = domsGames (n-1) p1 p2 gen2 updatedScore
              where
              updatedScore
                | playGame handSize target p1 p2 (if odd n then P1 else P2) gen1 == P1 = (p1_wins+1,p2_wins)
                | otherwise                                            = (p1_wins, p2_wins+1)
              (gen1, gen2) = split gen
              {- Note: the line above is how you split a single generator to get two generators.
                 Each generator will produce a different set of pseudo-random numbers, but a given
                 seed will always produce the same sets of random numbers.
               -}

    {- playGame: play a single game (where winner is determined by a player reaching
          target exactly) between two players
       input: functions to determine the next move for each of the players, player to have
              first go, random number generator 
       output: the winning player
     -}
    playGame :: Int -> Int -> DomsPlayer -> DomsPlayer -> Player -> StdGen -> Player
    playGame handSize target p1 p2 firstPlayer gen
        = playGame' p1 p2 firstPlayer gen (0, 0)
          where
          playGame' p1 p2 firstPlayer gen (s1, s2)
            | s1 == target = P1
            | s2 == target = P2
            | otherwise   
                = let
                      newScores = playDomsRound handSize target p1 p2 firstPlayer currentG (s1, s2)
                      (currentG, nextG) = split gen
                  in
                  playGame' p1 p2 (if firstPlayer == P1 then P2 else P1) nextG newScores

    {- playDomsRound: given the starting hand size, two dominos players, the player to go first,
        the score at the start of the round, and the random number generator, returns the score at
        the end of the round.
        To complete a round, turns are played until either one player reaches the target or both
        players are blocked.
     -}
    playDomsRound :: Int -> Int -> DomsPlayer -> DomsPlayer -> Player -> StdGen -> (Int, Int) -> (Int, Int)
    playDomsRound handSize target p1 p2 first gen scores
        = playDomsRound' p1 p2 first (hand1, hand2, InitState, scores)
          where
          -- shuffle the dominoes and generate the initial hands
          shuffled = shuffleDoms gen
          hand1 = take handSize shuffled
          hand2 = take handSize (drop handSize shuffled)
          {- playDomsRound' recursively alternates between each player, keeping track of the game state
             (each player's hand, the board, the scores) until both players are blocked -}
          playDomsRound' p1 p2 turn gameState@(hand1, hand2, board, (score1,score2))
            | (score1 == target) || (score2 == target) || (p1_blocked && p2_blocked) = (score1,score2)
            | turn == P1 && p1_blocked = playDomsRound' p1 p2 P2 gameState
            | turn == P2 && p2_blocked = playDomsRound' p1 p2 P1 gameState
            | turn == P1               = playDomsRound' p1 p2 P2 newGameState
            | otherwise                = playDomsRound' p1 p2 P1 newGameState
              where
              p1_blocked = blocked hand1 board
              p2_blocked = blocked hand2 board
              (domino, end)          -- get next move from appropriate player
                  | turn == P1 = p1 hand1 board turn (score1, score2)
                  | turn == P2 = p2 hand2 board turn (score1, score2)
                                     -- attempt to play this move
              maybeBoard             -- try to play domino at end as returned by the player
                  | turn == P1 && not (domInHand domino hand1) = Nothing -- can't play a domino you don't have!
                  | turn == P2 && not (domInHand domino hand2) = Nothing
                  | otherwise = playDom turn domino board end
              newGameState           -- if successful update board state (exit with error otherwise)
                 | maybeBoard == Nothing = error ("Player " ++ show turn ++ " attempted to play an invalid move.")
                 | otherwise             = (newHand1, newHand2, newBoard,
                                              (limitScore score1 newScore1, limitScore score2 newScore2))
              (newHand1, newHand2)   -- remove the domino that was just played
                 | turn == P1 = (hand1\\[domino], hand2)
                 | turn == P2 = (hand1, hand2\\[domino])
              score = scoreBoard newBoard (newHand1 == [] || newHand2 == [])
              (newScore1, newScore2) -- work out updated scores
                 | turn == P1 = (score1+score,score2)
                 | otherwise  = (score1,score2+score)
              limitScore old new     -- make sure new score doesn't exceed target
                 | new > target = old
                 | otherwise    = new
              Just newBoard = maybeBoard -- extract the new board from the Maybe type

    score35 :: Int -> Int
    score35 n   -- Scoring of a 3 and 5 game of dominos
         | (n `mod` 3 == 0) && (n `mod` 15 /= 0) = n `div` 3 -- If n is divisible by 3
         | (n `mod` 5 == 0) && (n `mod` 15 /= 0) = n `div` 5 -- If n is divisible by 5
         | (n `mod` 15 == 0)                     = (n `div` 3) + (n `div` 5) -- If n is divisible by both 3 and 5
         | otherwise                             = 0    -- If n is not divisible by either 3 or 5
    
 
    scoreBoard :: Board -> Bool -> Int
    scoreBoard InitState _ = 0  -- No dominos on the board
    scoreBoard (State (a,b) (x,y) []) _ = 0 -- Similar to InitState:
    scoreBoard (State (a,b) (x,y) hist) isLastDomino -- Scoring a board. If the domino played was the last domino then +1 for "chipping out"
         | length hist == 1 && isLastDomino == False = score35 (a+b)
         | length hist == 1 && isLastDomino == True = 1 + score35 (a+b)
         | isLastDomino == True     = 1 + score35 ((if a == b then 2*a else a) + (if x == y then 2*y else y)) -- Checking if a double is played or not 
         | otherwise                = score35 ((if a == b then 2*a else a) + (if x == y then 2*y else y)) 

    -- Function to check if a domino cannot be played on the board
    blocked :: Hand -> Board -> Bool 
    blocked [] _ = True  -- If no dominos left in the hand then false
    blocked ((x) : (xs)) InitState = False -- Any domino can be played on an empty board
    blocked ((x) : (xs)) (State (a,b) (c,d) hist) -- Check if the board is not empty 
         |  (fst x == d) || (snd x == a) || (fst x == a) || (snd x ==d) = False
         |  otherwise                                                   =  blocked (xs) (State (a,b) (c,d) hist)

    -- Function to play a domino 
    playDom :: Player -> Domino -> Board -> End -> Maybe Board
    playDom player (a,b) InitState _ = Just (State (a,b) (a,b) [((a,b) ,player ,1)]) -- Domino played on empty board
    playDom player (a,b) (State (x,y) right hist) L -- Domino played on normal board on the left hand side
         | (a == x)  = Just (State (b,a) right (((b,a) ,player ,n+1):hist))
         | (b == x)  = Just (State (a,b) right (((a,b) ,player ,n+1):hist))
         | otherwise = Nothing
         where 
           n = maximum [moveNum |(_,_,moveNum)<-hist] 
    
    playDom player (a,b) (State left (x,y) hist) R -- Domino played on the left hand side
         | (a == y)  = Just (State left (a,b) (((a,b) ,player ,n+1):hist))
         | (b == y)  = Just (State left (b,a) (((b,a) ,player ,n+1):hist))
         | otherwise = Nothing
         where
           n = maximum [moveNum |(_,_,moveNum)<-hist]

    -- Checking if a domino has been played or not
    played :: Domino -> Board -> Bool
    played (a,b) InitState = False -- No domino from the hand could have been played on an empty board
    played (a,b) (State (x,y) (f,g) hist) -- Checking if a domino was played on a normal board
         | (length hist == 1) && (a == x) && (b == y)       = True 
         | ((a == x) && (b == y)) || ((a == f) && (b == g)) = True 
         | elem (a,b) prevPlayed  == True                   = True
         | otherwise                                        = False
         where 
           prevPlayed = [a |(a, b ,c) <- hist] -- Checking which dominos were played before
    
    -- Returning which dominos can be played on the left hand side from the hand
    possPlaysLeft :: Hand -> Board -> Hand
    possPlaysLeft [] board = [] -- If no dominos in the hand then empty hand is returned
    possPlaysLeft ((x:xs)) board -- Checking which dominos can be played on a normal board
         | (canPlayLeft (x) board == True) = x:(possPlaysLeft (xs) board)  
         | otherwise                        = possPlaysLeft (xs) board  
       
    -- Returning which dominos can be played on the right hand side from the hand
    possPlaysRight :: Hand -> Board -> Hand
    possPlaysRight [] board = [] -- Checking which dominos can be played on a normal board
    possPlaysRight ((x:xs)) board   
         | (canPlayRight (x) board == True) = x:(possPlaysRight (xs) board)
         | otherwise                        = possPlaysRight (xs) board 

    -- Checking which dominos can be played on the left hand side from the hand
    canPlayLeft :: Domino -> Board -> Bool
    canPlayLeft _ InitState = True -- All dominos can be played on an empty board 
    canPlayLeft (d1,d2) (State (a,b) _ _) -- Checking which dominos can be played on the left hand side of a normal board
         | (a == d1)||(a == d2) = True
         | otherwise            = False

    -- Checking which dominos can be played on the right hand side from the hand
    canPlayRight :: Domino -> Board -> Bool
    canPlayRight _ InitState = True  -- All dominos can be played on an empty board
    canPlayRight (d1,d2) (State _ (a,b) _) -- Checking which dominos can be played on the left hand side of a normal board
         | (b == d1)||(b == d2) = True
         | otherwise            = False

    -- Function for a simple player
    simplePlayer :: DomsPlayer
    simplePlayer hand board player scores
         | (left /= [])     = ((head left) , L)
         | otherwise        = ((head right) , R)
         where
           left = possPlaysLeft hand board -- Getting dominos which will be played on the left hand side 
           right = possPlaysRight hand board -- Getting dominos which will be played on the right hand side

    -- Returning normal value of something if it has Just in front of it
    justValue :: (Maybe a) -> a
    justValue (Just x) = x

    -- Checking whether the value returned is Nothing or Just value
    justValueCheck :: (Maybe a) -> Bool
    justValueCheck (Just _) = True 
    justValueCheck Nothing = False

    -- Getting all the domino scores from a hand when placed on an empty board
    allDomScoresIS :: Hand -> Board -> [Int]
    allDomScoresIS [] InitState = [] 
    allDomScoresIS ((x:xs)) InitState = (score35 (fst(x) + snd(x))):(allDomScoresIS (xs) InitState) 

    -- Getting all the domino scores from a hand when placed on a normal board on the left
    allDomScoresL :: Hand -> Board -> [Int]
    allDomScoresL [] board = [] 
    allDomScoresL ((x:xs)) board
         | ((canPlayLeft x board) == True) = (scoreBoard (justValue (playDom P1 (x) board L)) False):(allDomScoresL (xs) board)
         -- Checking if the domino can be played on the left and then calculating the score if it can. If not run the function on the rest of the hand
         | otherwise                       = allDomScoresL (xs) board
 
    -- Getting all the domino scores from a hand when placed on a normal board on the right
    allDomScoresR :: Hand -> Board -> [Int]
    allDomScoresR [] board = [] 
    allDomScoresR ((x:xs)) board
         | ((canPlayRight x board) == True) = (scoreBoard (justValue (playDom P1 (x) board R))  False):(allDomScoresR (xs) board)
         -- Checking if the domino can be played on the left and then calculating the score if it can. If not run the function on the rest of the hand
         | otherwise                       = allDomScoresR (xs) board   
 
    -- Playing the highest scoring dom on the board all the time
    playHighestScoringDom :: Hand -> Board -> (Domino, End) 
    playHighestScoringDom hand InitState = (maxDomInitState, L) -- For an empty board
         where 
          allDomsAndDomScores = zip hand (allDomScoresIS hand InitState) -- [Domino, Score] list
          maxDomInitState              = fst (maximumBy (comparing snd) allDomsAndDomScores) -- Getting the domino that returns the max score
             

    playHighestScoringDom hand board = (maxDomBoard, end) -- For a normal board
         where 
          allLeftDomsAndScores = zip (possPlaysLeft hand board) (allDomScoresL hand board)
          -- [Domino, Score] list for all dominos that can be played on the left 
          allRightDomsAndScores = zip (possPlaysRight hand board) (allDomScoresR hand board)
           -- [Domino, Score] list for all dominos that can be played on the right
 
          maxDomBoardL = if (allLeftDomsAndScores /= []) then (maximumBy (comparing snd) allLeftDomsAndScores) else ((0,0), -100)
          -- Checking what the highest scoring domino is on the left hand side and if the list is empty then returning a false value 
          maxDomBoardR = if (allRightDomsAndScores /= []) then (maximumBy (comparing snd) allRightDomsAndScores) else ((0,0), -100)
          -- Checking what the highest scoring domino is on the left hand side and if the list is empty then returning a false value
          (maxDomBoard, end) = if ((snd maxDomBoardL) >= (snd maxDomBoardR)) then ((fst maxDomBoardL), L) else ((fst maxDomBoardR), R)
          -- Getting the highest scoring domino and its end
 
    -- Returning a list of all the dominos that can get to 61 while being played on the left
    canGetTo61L :: Hand -> Board -> Scores -> Player -> [Bool]
    canGetTo61L [] board scores player = [] -- Nothing for an empty list
    canGetTo61L ((x:xs)) board scores player
         | (canPlayLeft x board == True) && ((61-n) == (scoreBoard (justValue (playDom player (x) board L))  False)) = True: (canGetTo61L (xs) board scores player)   -- If x can be played on the left such that it scores 61 then returns true and then checks for rest of the list 
         | (canPlayLeft x board == True) && ((61-n) == (scoreBoard (justValue (playDom player (x) board L))  True)) = True: (canGetTo61L (xs) board scores player)
         | otherwise                                                                                               = False: (canGetTo61L (xs) board scores player)   -- If x can be played on the left such that it scores 61 then returns false and then checks for rest of the list
         where 
           n = myScore player scores

     -- Returning a list of all the dominos that can get to 61 while being played on the right
    canGetTo61R :: Hand -> Board -> Scores -> Player -> [Bool]
    canGetTo61R [] board scores player = []
    canGetTo61R ((x:xs)) board scores player
         | (canPlayRight x board == True) && ((61-n) == (scoreBoard (justValue (playDom player (x) board R)) False)) = True: (canGetTo61R (xs) board scores player) -- If x can be played on the right such that it scores 61 then returns true and then checks for rest of the list
         | (canPlayRight x board == True) && ((61-n) == (scoreBoard (justValue (playDom player (x) board R)) True)) = True: (canGetTo61R (xs) board scores player)
         | otherwise                                                                                                = False: (canGetTo61R (xs) board scores player) -- If x can be played on the rightt such that it scores 61 then returns false and then checks for rest of the list
         where
           n = myScore player scores
    
    -- Returning the first domino that can get to 61 on the left
    getTo61L :: Hand -> Board -> Scores -> Player ->Maybe Domino 
    getTo61L [] board scores player = Nothing
    getTo61L hand board scores player 
         | (allDoms61L /= []) = Just (head (allDoms61L)) 
         | otherwise          = Nothing
         where 
        allDomsL = zip (possPlaysLeft hand board) (canGetTo61L (possPlaysLeft hand board) board scores player) -- [Domino, Boolean] list for the left   
        allDoms61L = map fst (filter (\(_, n) -> (n == True)) allDomsL) -- Filtering all the true values 

     -- Returning the first domino that can get to 61 on the right
    getTo61R :: Hand -> Board -> Scores -> Player -> Maybe Domino 
    getTo61R [] board scores player = Nothing
    getTo61R hand board scores player
         | (allDoms61R /= []) = Just (head (allDoms61R))
         | otherwise          = Nothing
         where
           allDomsR = zip (possPlaysRight hand board) (canGetTo61R (possPlaysRight hand board) board scores player)  -- [Domino, Boolean] list for the right
           allDoms61R = map fst (filter (\(_, n) -> (n == True)) allDomsR)  -- Filtering all the true values

    -- Returning the first domino that can get to 59 on the left
    canGetTo59L :: Hand -> Board -> Scores -> Player -> [Bool]
    canGetTo59L [] board scores player = []
    canGetTo59L ((x:xs)) board scores player
         | (canPlayLeft x board == True) && ((59-n) == (scoreBoard (justValue (playDom player (x) board L))  False)) = True: (canGetTo59L (xs) board scores  player)  -- Same procedure as 61 except it is not the last domino played
         | otherwise                                                                                               = False: (canGetTo59L (xs) board scores  player)
         where
           n = myScore player scores

    -- -- Returning the first domino that can get to 59 on the right 
    canGetTo59R :: Hand -> Board -> Scores -> Player -> [Bool]
    canGetTo59R [] board scores player = []
    canGetTo59R ((x:xs)) board scores player
         | (canPlayRight x board == True) && ((59-n) == (scoreBoard (justValue (playDom player (x) board R))  False)) = True: (canGetTo59R (xs) board scores player)  -- Same procedure as 61 except it is not the last domino played
         | otherwise                                                                                                = False: (canGetTo59R (xs) board scores player)
         where
           n = myScore player scores
 
    -- First domino that can get to 59 on the left
    getTo59L :: Hand -> Board -> Scores -> Player ->Maybe Domino
    getTo59L [] board scores player = Nothing
    getTo59L hand board scores player
         | (allDoms59L /= []) = Just (head (allDoms59L))
         | otherwise          = Nothing
         where
           allDomsL = zip (possPlaysLeft hand board) (canGetTo59L (possPlaysLeft hand board) board scores player)
           allDoms59L = map fst (filter (\(_, n) -> (n == True)) allDomsL)
 
    -- First domino that can get to 59 on the right
    getTo59R :: Hand -> Board -> Scores -> Player -> Maybe Domino
    getTo59R [] board scores player = Nothing
    getTo59R hand board scores player
         | (allDoms59R /= []) = Just (head (allDoms59R))
         | otherwise          = Nothing
         where
           allDomsR = zip (possPlaysRight hand board) (canGetTo59R (possPlaysRight hand board) board scores player)
           allDoms59R = map fst (filter (\(_, n) -> (n == True)) allDomsR)      

    -- Getting my score
    myScore :: Player -> Scores -> Int
    myScore player (a, b)
         | (player == P1) = a
         | (player == P2) = b
 
    -- Code for the smart player
    smartPlayer :: DomsPlayer
    smartPlayer hand board player scores
         | (domInHand (5,4) hand == True) && (board == InitState)                                                           = ((5,4), L)
         -- (5,4) is the best domino to play first up   
         | (domInHand (6,6) hand == True) && (domInHand (6,3) hand == True) && (board == InitState)                         = ((6,6), L)
         -- (6,6) is also good if you have (6,3) in hand
         | (elem True (canGetTo61L hand board scores player)) && (justValueCheck (getTo61L hand board scores player))       = (justValue (getTo61L hand board scores player), L) -- Checking if there is any domino that can get to 61 on the left and then giving the first domino that can be played
         | (elem True (canGetTo61R hand board scores player)) && (justValueCheck (getTo61R hand board scores player))       = (justValue (getTo61R hand board scores player), R) -- Checking if there is any domino that can get to 61 on the right and then giving the first domino that can be played
         | (elem True (canGetTo59L hand board scores player)) && (justValueCheck (getTo59L hand board scores player))       = (justValue (getTo59L hand board scores player), L) -- Checking if there is any domino that can get to 59 on the left and then giving the first domino that can be played
         | (elem True (canGetTo59R hand board scores player)) && (justValueCheck (getTo59R hand board scores player))       = (justValue (getTo59R hand board scores player), R) -- Checking if there is any domino that can get to 59 on the right and then giving the first domino that can be played
         | otherwise                                                                                                        = playHighestScoringDom hand board       -- Otherwise we are playing the highest scoring dom
