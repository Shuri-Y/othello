package prg1.othello

object OthelloLib {

  /** マス目 */
  trait Square

  /** 空のマス目 */
  case object Empty extends Square

  /** プレイヤー(白と黒) */
  enum Player extends Square {
    /** 黒プレイヤー */
    case Black
    /** 白プレイヤー */
    case White
  }


  /** 座標 (x, y) = 左から x (1 ~ 8) 番目 上から y (1 ~ 8) 番目のマス */
  type Position = (Int, Int)

  /** ゲームの盤面 */
  type Board = List[List[Square]]
  
  /**
    * ゲームの状態
    * @param board 現在の盤面
    * @param currentPlayer 手番プレイヤー
    */
  case class Game(board: Board, currentPlayer: Player)

  /** 戦略 = ゲーム状態 (盤面 と 手番プレイヤーの組) => 打つ手 */
  type Strategy = Game => Position

  import Player.*

  /** マス目の座標のリスト */
  val posList: List[Position] = 
    (for (y <- 1 to 8; x <- 1 to 8) yield (x, y)).toList

  /** 盤面の初期値 */
  val initBoard: Board =
    (1 to 8).map { y =>
      (1 to 8).map { x =>
        (x, y) match {
          case (4, 4) | (5, 5) => White
          case (4, 5) | (5, 4) => Black
          case _ => Empty
        }
      }.toList
    }.toList
  
  /*
  Empty, Empty, Empty, Empty, Empty, Empty, Empty, Empty
  Empty, Empty, Empty, Empty, Empty, Empty, Empty, Empty
  Empty, Empty, Empty, Empty, Empty, Empty, Empty, Empty
  Empty, Empty, Empty, White, Black, Empty, Empty, Empty
  Empty, Empty, Empty, Black, White, Empty, Empty, Empty
  Empty, Empty, Empty, Empty, Empty, Empty, Empty, Empty
  Empty, Empty, Empty, Empty, Empty, Empty, Empty, Empty
  Empty, Empty, Empty, Empty, Empty, Empty, Empty, Empty
  */


  /** ゲームの初期状態 */
  val newGame = Game(initBoard, Black)

  /**
    * 指定したマス目の情報を取得
    * @return ボート board の 座標 pos にあるマス目の情報
    */
  def boardRef(board: Board, pos: Position): Square = {
    val (x, y) = pos
    board(y - 1)(x - 1)
  }

  /**
    * 石をおけるか判定
    * @return board の 座標 pos に player が石を置いたときに、相手の石を取り囲むとき true
    */
  def outflanks(board: Board, player: Player, pos: Position): Boolean = {
    (boardRef(board, pos) == Empty) && (!(flippedPositions(board, player, pos) == Nil))
  }

  /**
    * 相手プレイヤーの計算
    * @return player の 相手プレイヤー
    */
  def opponent(player: Player): Player = {
    if (player == Black) White else Black
  }

  /**
    * 石数のカウント
    * @return board 上にある player の石数
    */
  def countPieces(board: Board, player: Player): Int = {
    board.foldRight(0)((row, r) => row.foldRight(0)((s, r) => if (s == player) r + 1 else r) + r)
  }

  /**
    * マス目を文字列に変換
    * @return 空マス/黒/白 → "."/"x"/"o"
    */
  def squareToString(s: Square): String = {
    s match {
      case Empty => "."
      case Black => "x"
      case White => "o"
    }
  }

  /** 盤面の標準出力への出力 */
  def drawBoard(board: Board): Unit = {

    def drawRow(row: List[Square]): Unit = {
      row match {
        case Nil     => printf("\n")
        case s :: ss => printf("%s ", squareToString(s)); drawRow(ss)
      }
    }

    board match {
      case Nil     => printf("\n"); printf("---------------\n")
      case r :: rs => drawRow(r); drawBoard(rs)
    }
  }

  /**
    * 対局終了かを判定
    * @return ゲーム状態 game おいて 両プレイヤー石を置けないとき true
    */
  def gameOver(game: Game): Boolean = {
    !(posList.foldRight(false)((p, b) => b || outflanks(game.board, game.currentPlayer, p)) ||
      posList.foldRight(false)((p, b) => b || outflanks(game.board, opponent(game.currentPlayer), p)))
  }

  /**
    * 着手後にひっくり返る石の計算
    * @return board の pos に player が石を置いたときに、色が反転するマス目の座標のリスト
    */
  def flippedPositions(board: Board, player: Player, pos: Position): List[Position] = {

    // Position の足し算
    def posPlus(pos: Position, x: Int, y: Int): Position = {
      val (x0, y0) = pos
      (x0 + x, y0 + y)
    }

    // pos から (x, y) 方向に向かって反転する点を探す
    def trim(pos: Position, x: Int, y: Int): List[Position] = {

      def trimAux(pos: Position, x: Int, y: Int, list: List[Position]): List[Position] = {
        val nextPos = posPlus(pos, x, y)
        nextPos match {
          case (nextx, nexty) =>
            if ((nextx < 1) || (nextx > 8) || (nexty < 1) || (nexty > 8)) Nil
            else if (boardRef(board, nextPos) == Empty) Nil
            else if (boardRef(board, nextPos) == player) list
            else trimAux(nextPos, x, y, nextPos :: list)
        }
      }

      trimAux(pos, x, y, Nil)
    }

    trim(pos, 0, 1) ++ trim(pos, 1, 1) ++ trim(pos, 1, 0) ++ trim(pos, 1, -1) ++
    trim(pos, 0, -1) ++ trim(pos, -1, -1) ++ trim(pos, -1, 0) ++ trim(pos, -1, 1)
  }

  /**
    * 着手可能手の列挙
    * @return board の player が石を置いたときに、色が反転するマス目の座標のリスト
    */
  def validMoves(board: Board, player: Player): List[Position] = {
    posList.filter(outflanks(board, player, _)).filter(boardRef(board, _) == Empty)
  }

  /**
    * 着手可能手の列挙
    * @return game の 手番プレイヤーがおけるマスの座標のリスト
    */
  def validMoves(game: Game): List[Position] = {
    validMoves(game.board, game.currentPlayer)
  }


  /**
    * 着手後の盤面計算（スキップは反映されない）
    * @return board の 座標 pos に player が石を置いた結果、得られる新しいゲーム状態
    */
  def applyMove(board: Board, player: Player, pos: Position): Game = {

    // 行数の分だけ makeRow を行い、その結果を使って盤面を作る
    def makeBoard(board: Board, flipList: List[Position], y: Int): Board = {
      board match {
        case Nil => Nil
        case r :: rs =>
          // y 行目の座標のうち、色が反転するもののリスト
          val flipListY = flipList.filter(p => p match { case (px, py) => py == y })
          makeRow(r, flipListY, 1, y) :: makeBoard(rs, flipList, y + 1)
      }
    }

    // 反転後の行を作る
    def makeRow(row: List[Square], flipListY: List[Position], x: Int, y: Int): List[Square] = {
        row match {
          case Nil => Nil
          case square :: squares => {
            val newSquare =
              // 反転リストに入っている座標は player
              if (contain(x, flipListY)) player
              // player が石を置く場所は player
              else if (pos == (x, y)) player
              // それ以外はそのまま
              else square
            newSquare :: makeRow(squares, flipListY, x + 1, y)
          }
        }
    }

    // (x, y) が flipListY に含まれるかを判定
    def contain(x: Int, flipListY: List[Position]): Boolean = {
      flipListY match {
        case Nil => false
        case (px, py) :: ps => if (px == x) true else contain(x, ps)
      }
    }

    if (!(outflanks(board, player, pos))) {
      throw new Exception("not a valid move")
    }
    else {
      // 反転する座標のリスト
      val flipList = flippedPositions(board, player, pos)
      // 反転後の盤面
      val newboard = makeBoard(board, flipList, 1)
      // 次のプレイヤー
      val nextplayer = opponent(player)
      Game(newboard, nextplayer)
    }
  }

  /**
    * 着手後の盤面計算（スキップは反映されない）
    * @return game の手番プレイヤー が 座標 pos に石を置いた結果、得られる新しいゲーム状態
    */
  def applyMove(game: Game, pos: Position): Game = applyMove(game.board, game.currentPlayer, pos)

  /** 愚直な戦略1: 着手可能手のうち常に最も左上をとる */
  val firstMove: Strategy = {
    (game: Game) => {
      def firstMoveAux(list: List[Position]): Position = {
        val Game(board, player) = game
        list match {
          case Nil => throw new Exception("no valid move")
          case p :: ps => if (outflanks(board, player, p)) p else firstMoveAux(ps)
        }
      }
      firstMoveAux(posList)
    }
  }

  /**
    * 戦略の適用
    * @param game ゲーム状態
    * @param strategy 戦略
    * @return game を strategy に従って進めた次の ゲーム盤面 (skip適用後)
    */
  def applyStrategy(game: Game, strategy: Strategy): Game = {
    val Game(board, player) = game
    val nextPlayer = opponent(player)
    if (!(posList.foldRight(false)((p, b) => b || outflanks(board, player, p)))) {
       printf(player.toString()+": skip!\n");
       Game(board, nextPlayer)
    }
    else {
      val pos = strategy(game)
      if (!(outflanks(board, player, pos))) {
        throw new Exception("invalid move by " + player.toString())
      }
      else {
        applyMove(board, player, pos)
      }
    }
  }

  /** ゲームの開始 */
  def playLoop(game: Game, strat1: Strategy, strat2: Strategy, timeCount: Boolean): Game = {
    val Game(board, player) = game
    if (gameOver(game)) {
      val blackscore = countPieces(board, Black)
      val whitescore = countPieces(board, White)
      val winner =
        if (blackscore > whitescore) "Black"
        else if (whitescore > blackscore) "White"
        else "None"
      drawBoard(board);
      printf("Black(x): %d, White(o): %d, Winner: %s\n", blackscore, whitescore, winner);
      sys.exit()
    }
    else {
      drawBoard(board);
      val start = System.currentTimeMillis
      val newgame = applyStrategy(game, strat1)
      if(timeCount) println((System.currentTimeMillis - start) + " msec")
      playLoop(newgame, strat2, strat1, timeCount)
    }
  }

  /**
    * ゲームの実行 (CUI)
    * @param blackstr 黒(x)の戦略
    * @param whitestr 白(o)の戦略
    */
  def play(blackstr: Strategy, whitestr: Strategy): Unit =
    playLoop(newGame, blackstr, whitestr, false)

  /**
    * 1手毎に時間を計測しながら ゲーム実行 (CUI)
    * @param blackstr 黒(x)の戦略
    * @param whitestr 白(o)の戦略
    */
  def playWithTimeCount(blackstr: Strategy, whitestr: Strategy): Unit =
    playLoop(newGame, blackstr, whitestr, true)
  
  /** トーナメント参加区分 */
  enum Attendance {
    case NoEntry  // 参加しない
    case WinDiv   // 最強部門に参加
    case LoseDiv     // 最弱部門に参加
    case Both     // 両方参加
  }
}