package prg1.othello

import scala.math.max
import scala.math.min
import scala.util.boundary

object StrategyLib {

  import OthelloLib.*
  import Player.*

  /**
    * 評価関数 = (board, player) => (player からみた board の評価値)
    */
  type Heuristic = (Board, Player) => Int

  /** 例 : 石数差 による評価関数 */
  def countDiff: Heuristic = {
    (board, player) => countPieces(board, player) - countPieces(board, opponent(player))
  }

  /* 実装済みの関数 (othelloLib.scala)
    - opponent(player) : player の敵を取得
    - validMoves(game) : 手番プレイヤーの可能な手のリストを取得
    - applyMove(game, pos) : pos に石を置いた次のゲーム状態 (Game 型) の取得（スキップは反映されない）
    - gameOver(game) : 対局終了の判定
  */

  // 1. minimaxEval
  /**
    * minimax法 に基づく再帰的盤面評価
    * @param player 自分（視点プレイヤー）
    * @param heuristic 評価関数
    * @param depth 探索の深さ
    * @param game 評価盤面 (board) と手番プレイヤー (currentPlayer)
    * @return game の 盤面評価値 (player視点)
    */
  def minimaxEval(player: Player, heuristic: Heuristic, depth: Int, game: Game): Int = {
    if (depth == 0 || gameOver(game)) {
      heuristic(game.board, player)
    } else {
      val moves = validMoves(game)

      if (moves.isEmpty) {
        minimaxEval(player, heuristic, depth - 1, Game(game.board, opponent(game.currentPlayer)))
      } else {
        val values = moves.map { pos =>
          val nextGame = applyMove(game, pos)
          minimaxEval(player, heuristic, depth - 1, nextGame)
        }

        if (game.currentPlayer == player) values.max else values.min
      }
    }
  }


  // 2. minimax
  /**
    * minimax法 に基づく戦略
    * @param heuristic 評価関数
    * @param depth 探索の深さ
    * @return heuristic を使った depth 手読みの minimax戦略
    */
  def minimax(heuristic: Heuristic, depth: Int): Strategy = {
    game => {
      val moves = validMoves(game)

      if (moves.isEmpty) {
        (1, 1)
      } else {
        val bestMove = moves.maxBy { pos =>
          val nextGame = applyMove(game, pos)
          minimaxEval(game.currentPlayer, heuristic, depth - 1, nextGame)
        }

        bestMove
      }
    }
  }

  // 3. alphabetaEval
  /**
    * alphabeta法 に基づく再帰的盤面評価
    * @param player 自分（視点プレイヤー）
    * @param heuristic 評価関数
    * @param depth 探索の深さ
    * @param game 評価盤面 (board) と手番プレイヤー (currentPlayer)
    * @param alpha maximizer の 関心の閾値
    * @param beta minimizer の 関心の閾値
    * @return game の 盤面評評価 (player視点)
    */
  def alphabetaEval(player: Player, heuristic: Heuristic, depth: Int, game: Game, alpha: Int, beta: Int): Int = {
    if (depth == 0 || gameOver(game)) {
      heuristic(game.board, player)
    } else {
      val moves = validMoves(game)

      if (moves.isEmpty) {
        alphabetaEval(
          player,
          heuristic,
          depth - 1,
          Game(game.board, opponent(game.currentPlayer)),
          alpha,
          beta
        )
      } else {

        var a = alpha
        var b = beta

        if (game.currentPlayer == player) {
          var value = Int.MinValue

          boundary {
            for (m <- moves) {
              val nextGame = applyMove(game, m)
              value = max(value, alphabetaEval(player, heuristic, depth - 1, nextGame, a, b))
              a = max(a, value)

              if (a >= b) boundary.break(value)
            }

            value
          }
        } else {
          var value = Int.MaxValue

          boundary {
            for (m <- moves) {
              val nextGame = applyMove(game, m)
              value = min(value, alphabetaEval(player, heuristic, depth - 1, nextGame, a, b))
              b = min(b, value)

              if (a >= b) boundary.break(value)
            }

            value
          }
        }
      }
    }
  }

  // 4. alphabeta
  /**
    * alphabeta法 に基づく戦略
    * @param heuristic 評価関数
    * @param depth 探索の深さ
    * @return heuristic を使った depth 手読みの alphabeta戦略
    */
  def alphabeta(heuristic: Heuristic, depth: Int): Strategy = {
    game => {
      val moves = validMoves(game)

      if (moves.isEmpty) {
        (1, 1)
      } else {
        val bestMove = moves.maxBy { pos =>
          val nextGame = applyMove(game, pos)
          alphabetaEval(
            game.currentPlayer,
            heuristic,
            depth - 1,
            nextGame,
            Int.MinValue,
            Int.MaxValue
          )
        }

        bestMove
      }
    }
  }


  // 5. 実験 => このファイルの最後

  // 6. オリジナル戦略・オセロAIトーナメント

  /* トーナメント参加区分 */

  import Attendance.{NoEntry, WinDiv, LoseDiv, Both}

  // 参加しない　　 => NoEntry
  // 最強部門に参加 => WinDiv
  // 最弱部門に参加 => LoseDiv
  // 両方参加　　　 => Both

  // あなたの大会参加区分 
  val yourAttendance: Attendance = WinDiv
  
  // 依存ファイル (othello.scala以外にある場合): 

  /* 工夫した点：
  自分自身、オセロをプレイするときに角をとるように心がけているため、角を優先的に取る戦略を実装した。
  角が取れない場合は、Alpha-Beta法で7手読みを行い最善手を探索するようにした。
  Alpha-Beta法で8手読むことにしていたのだが、実行時間が長くなってしまう上に、7手読みと比べてとった石の数が少なかった。
  また、6手読みと比べたところ、7手読みの方が勝率が上がったため、7手読みとした。
  ここでの実行時間の差は20秒ほどであった。
  */



  /** 最強部門用のオリジナル戦略 */
  val strategyForWinDiv: Strategy = {
    game => {
    val moves = validMoves(game)

    if (moves.isEmpty) {
      (1, 1)
    } else {

      // 角の定義
      val corners = Set((1,1), (1,8), (8,1), (8,8))

      // おける手の中に角があるかチェック
      val cornerMove = moves.find(pos => corners.contains(pos))

      if (cornerMove.isDefined) {
        // 角が取れるなら絶対に角に置く
        cornerMove.get
      } else {

        // 角以外 → AlphaBetaで最善手探索
        moves.maxBy { pos =>
          val nextGame = applyMove(game, pos)

          alphabetaEval(
            player = game.currentPlayer,
            heuristic = countDiff,  
            depth = 7,
            game = nextGame,
            alpha = Int.MinValue,
            beta = Int.MaxValue
          )
        }
      }
    }
  }
}


  // 最強戦略に愛称があれば (なければGitHubネームで呼びます)
  val nameForWinDiv: String = "kado"

  /** 最弱部門用のオリジナル戦略 */
  val strategyForLoseDiv: Strategy = {
    game => {
      (1, 1)
    }
  }
  // 最弱戦略に愛称があれば (なければGitHubネームで呼びます)
  val nameForLoseDiv: String = ""

}

object OthelloMain {

  import OthelloLib.*
  import StrategyLib.*
  import OthelloGUI.playGUI
  
  @main def gamestart = {

    // どれか1つのコメントを外す

    // 黒, 白ともに firstMove
    // play(firstMove, firstMove)

    // 黒, 白ともに 5手読み の Minimax 法
    // play(minimax(countDiff, 5), minimax(countDiff, 5))

    // 黒, 白ともに 5手読み の Alpha-Beta 法
    // play(alphabeta(countDiff, 5), alphabeta(countDiff, 5))

    // GUI対戦 黒：人間, 白：5手読み の Alpha-Beta 法
    // playGUI(PlayerType.Human, PlayerType.AI(alphabeta(countDiff, 5)))

    // 黒：オリジナル最強戦略, 白：5手読み の Alpha-Beta 法
    play(strategyForWinDiv, alphabeta(countDiff, 5))

    // 黒：オリジナル最弱戦略, 白：5手読み の Alpha-Beta 法
    // play(myStrategyForLose, alphabeta(countDiff, 5))


    // おまけ: GUI で AI と対戦
    // 黒：人間, 白：AI
    // playGUI(PlayerType.Human, PlayerType.AI(strategyForWinDiv))

    // おまけ2: 1手毎に時間を計測しながら対局させる場合 => play を playWithTimeCountに (CUIのみ) 
    // playWithTimeCount(myStrategyForWin, alphabeta(countDiff, 5))
  
  }

}

// 5. 実験結果
/*
実験１
黒の戦略：firstMove
白の戦略：firstMove
黒 vs. 白の数：19:45
実行時間 (Total time)：4s

実験２
黒の戦略：  Minimax 法 5手読み
白の戦略： Minimax 法 5手読み
黒 vs. 白の数：38:26
実行時間 (Total time)：7s

実験３
黒の戦略：Alpha-Beta 法 5手読み
白の戦略：Alpha-Beta 法 5手読み
黒 vs. 白の数：38:26
実行時間 (Total time)：2s

実験４
黒の戦略：角優先戦略　＋Alpha-Beta ＋ 7手読み
白の戦略：Alpha-Beta 法 5手読み
黒 vs. 白の数：59:5
実行時間 (Total time)：29s
*/