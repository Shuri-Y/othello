package prg1.othello

import prg1.support.world.*
import prg1.support.color.*
import OthelloLib.*
import Player.*
import scala.swing.event.*
import scala.util.boundary

enum Status {
    case Normal
    case Ilegal(p: Player)
    case RE(p: Player)
    case Skip(p: Player)

  
    def checkFoulLoss(): Boolean = {
      this match {
        case Ilegal(p) => true
        case RE(p) => true
        case _ => false
      }
    }
}

/** プレイヤータイプ（人間・AI; GUIモードのみ指定） */
enum PlayerType {
  /** 人間 */
  case Human

  /** 戦略 s に基づく AI */
  case AI(s: Strategy)
}

case class OthelloWorld(
  game: Game,
  black: PlayerType, 
  white: PlayerType,
  status: Status, 
  prevaction: Option[Position],
  tick_ms: Int) extends World(tick_ms) {

  import Status.*
  import PlayerType.*
  
  def SquareSize = Math.min(World.canvas.size.width / 8, World.canvas.size.height / 11)
  def infoH = SquareSize * 2 
  def offx = (World.canvas.size.width - SquareSize * 8) / 2 
  def halfsize: Int = SquareSize/2
  def quatsize: Int = SquareSize/4
  
  val bgcolor = Color.RGB(237, 228, 205)
  val blcolor = Color.RGB(20, 20, 20)
  val whcolor = Color.RGB(248, 244, 230)
  val whfcolor = Color.RGB(192, 198, 201)
  val textcolor = Color.RGB(0, 0, 0)
  val nextcolor = game._2 match {
    case Black => Color.RGBA(20, 20, 20, 50)
    case White => Color.RGBA(248, 244, 230, 50)
  }
  
  def drawSquare(pos: Position, offset: Position, sq: Square): Unit = {
    val (x, y) = pos
    val (dx, dy) = offset
    val framesize = 1
    val framecolor = Color.RGB(9, 26, 16) 
    val sqcolor = Color.RGB(62, 179, 112)
    val radius: Int = SquareSize / 2
    val stonecolor = sq match {
        case Black => blcolor
        case White => whcolor
        case _     => Color.RGBA(0, 0, 0, 0)
    }
    val tmpsfcolor = sq match {
        case Black => blcolor
        case White => whfcolor
        case _     => Color.RGBA(0, 0, 0, 0)
    }
    val stoneframecolor = prevaction match {
      case None => tmpsfcolor
      case Some(prev) => if(prev == pos) Color.RGB(255, 0, 0) else tmpsfcolor
    }
    drawRect(
      Pos(SquareSize * (x - 1) + dx, SquareSize * (y - 1) + dy),
      SquareSize,
      SquareSize,
      framecolor
    )
    drawRect(
      Pos(SquareSize * (x - 1) + framesize + dx, SquareSize * (y - 1) + framesize + dy),
      SquareSize - (framesize * 2),
      SquareSize - (framesize * 2),
      sqcolor
    )
    drawDisk(
      Pos(SquareSize * (x - 1) + radius + dx, SquareSize * (y - 1) + radius + dy),
      radius,
      stoneframecolor
    )
    drawDisk(
      Pos(SquareSize * (x - 1) + radius + dx, SquareSize * (y - 1) + radius + dy),
      radius * 15 / 16,
      stonecolor
    )
    if (validMoves(game.board, game.currentPlayer).contains(pos))
    drawDisk(
      Pos(SquareSize * (x - 1) + radius + dx, SquareSize * (y - 1) + radius + dy),
      radius / 2,
      nextcolor
    )
  }

  def drawBoard(board: Board, offset: Position): Unit = {
    for((square, pos) <- board.flatten.zip(posList)){
        drawSquare(pos, offset, square)
    }
  }

  def getStatusString(player: Player): (String, Color) = {
    if (gameOver(game)){
      val numMe = countPieces(game._1,player)
      val numOp = countPieces(game._1,opponent(player))
      if (numMe > numOp) ("Win", Color.RGB(255, 0, 0))
      else if (numMe < numOp) ("", Color.RGB(0, 0, 255))
      else ("Drow", Color.RGB(240, 94, 28))
    }
    else {
      status match
        case Ilegal(p) => if(p == player) ("反則", Color.RGB(0,0,255)) else ("Win", Color.RGB(255,0,0))
        case Skip(p) => if(p == player) ("Skip", Color.RGB(255,0,0)) else ("", Color.RGBA(0,0,0,0))
        case _ => ("", Color.RGBA(0,0,0,0))
    }
  }

  def drawInfo(player: Player): Unit = {
    val h: Int = (infoH * 2)/3
    val w = SquareSize * 2
    val pos = player match {
        case Black => Pos(quatsize * 5 + offx , halfsize)
        case White => Pos((SquareSize * 8) - (quatsize * 5) - w + offx, halfsize)
    }
    val framesize: Int = Math.max(1, SquareSize/40)
    val framecolor = 
        if (gameOver(game)) Color.RGB(9, 26, 16)
        else if (player == game._2) Color.RGB(255, 0, 0)
        else Color.RGB(9, 26, 16)
    drawRect(pos,w,h,framecolor)
    drawRect(
      Pos(pos.x + framesize, pos.y + framesize),
      w - (framesize * 2),
      h - (framesize * 2),
      bgcolor
    )
    val stonecolor = player match {
        case Black => blcolor
        case White => whcolor
    }
    val stoneframecolor = player match {
        case Black => blcolor
        case White => whfcolor
    }
    drawDisk(
      Pos(pos.x + quatsize, pos.y + quatsize),
      (quatsize * 3)/4,
      stoneframecolor
    )
    drawDisk(
      Pos(pos.x + quatsize, pos.y + quatsize),
      (quatsize * 3)/4-1,
      stonecolor
    )
    drawString(
        Pos(pos.x + halfsize, pos.y - quatsize/2), 
        countPieces(game._1,player).toString,
        (halfsize * 15)/16, 
        textcolor
    )
    val statstr = getStatusString(player)
    drawStringCentered(
        Pos(pos.x + w/2, pos.y + halfsize), 
        statstr._1,
        halfsize, 
        statstr._2
    )
  }


  // ゲーム画面の描画
  override def draw(): Unit = {
    def s = World.canvas.size
    drawRect(Pos(0, 0), s.width, s.height, bgcolor)
    drawBoard(game.board, (offx, infoH))
    drawInfo(Black)
    drawInfo(White)
  }

  // 時間の経過に応じて世界を更新する
  override def tick(): World = {
    val Game(board, player) = game
    if (status.checkFoulLoss()) this
    else if (gameOver(game))
      OthelloWorld(game, black, white, status, None, tick_ms)
    else if (!(posList.foldRight(false)((p, b) => b || outflanks(board, player, p))))
      OthelloWorld(Game(board, opponent(player)), black, white, Skip(player), None, tick_ms)
    else {
      val playing = game._2 match {
          case Black => black
          case White => white
      } 
      playing match {
        case Human => this
        case AI(strat) => {
          val next = applyStrGUI(game, strat)
          OthelloWorld(next._1, black, white, next._2, next._3, tick_ms)
        }
      }  
    }
  }

  

  // キー操作に応じて世界を更新する
  override def keyTyped(c: Char): World = {
    c match {
        case 'q' => endOfWorld("\'q\' is pressed")
        case _ => this
    }
  }

  //マウスを押すに応じて世界を更新する

  override def mousePressed(e: MousePressed): World = {
    if(gameOver(game)) return this
    val playing = game._2 match {
          case Black => black
          case White => white
      } 
    playing match {
      case Human => {
        val check = (p :Position) => {
          val (x, y) = p
          val dx = offx
          val dy = infoH
          (e.point.x > SquareSize * (x - 1) + dx) && (e.point.x < SquareSize * x + dx) &&
            (e.point.y > SquareSize * (y - 1) + dy) && (e.point.y < SquareSize * y + dy) 
        }
        posList.find(check) match {
          case None => this
          case Some(clickedPos) => {
            println(clickedPos)
            val next = applyStrGUI(game, _ => clickedPos)
            val nextstatus = next._2
            if(nextstatus.checkFoulLoss()) this
            else OthelloWorld(next._1, black, white, next._2, next._3, tick_ms)
          }
        }
      }
      case AI(_) => this
    }
  }
  

  // 戦略の適用
  def applyStrGUI(game: Game, strategy: Strategy): (Game, Status, Option[Position]) = {
    val Game(board, player) = game
    val nextPlayer = opponent(player)
    if (!(posList.foldRight(false)((p, b) => b || outflanks(board, player, p)))) {
       (Game(board, nextPlayer), Skip(player), None)
    }
    else {
      boundary {
        val pos = try {
          strategy(game)
        } catch {
          case e => {
            println(e.getMessage())
            boundary.break((game, RE(player), None))
          }
        }
        if (!(posList.contains(pos))) {
          println("log: " + player.toString() + " が " + pos.toString() + " に置きました")
          (Game(board, player), Ilegal(player), None)
        }
        else if (!(outflanks(board, player, pos))) {
          println("log: " + player.toString() + " が 置けない位置 " + pos.toString() + " に置きました")
          (Game(board, player), Ilegal(player), None)
        }
        else {
          (applyMove(board, player, pos), Normal, Some(pos))
        }
      }
    }
  }
}

object OthelloGUI {

  /**
    * GUIモードで対戦
    * @param black 黒のプレイヤータイプ
    * @param white 白のプレイヤータイプ
    */
  def playGUI(black: PlayerType, white: PlayerType) = {
    val world = OthelloWorld(newGame, black, white, Status.Normal, None, 200)
    val sizeDefault = 80
    World.bigbang2d(world, "GUI Mode", sizeDefault * 8, sizeDefault * 11)
  }

}
