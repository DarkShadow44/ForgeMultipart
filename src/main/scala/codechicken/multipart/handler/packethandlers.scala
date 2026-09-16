package codechicken.multipart.handler

import codechicken.lib.packet.PacketCustom.{IClientPacketHandler, IHandshakeHandler, IServerPacketHandler}
import codechicken.lib.packet.PacketCustom
import net.minecraft.client.Minecraft
import codechicken.multipart.MultiPartRegistry
import net.minecraft.entity.player.EntityPlayerMP
import codechicken.multipart.ControlKeyModifer
import net.minecraft.world.World
import net.minecraft.world.chunk.Chunk

import java.util.{Map => JMap}
import java.util.Iterator
import net.minecraft.tileentity.TileEntity
import codechicken.multipart.TileMultipart
import net.minecraft.entity.player.EntityPlayer

import scala.collection.mutable.{HashMap, Map, MultiMap, Set}
import codechicken.lib.vec.BlockCoord
import codechicken.lib.data.MCDataOutputWrapper

import java.io.DataOutputStream
import java.io.ByteArrayOutputStream
import net.minecraft.world.ChunkCoordIntPair
import MultipartProxy._
import com.gtnewhorizon.gtnhlib.api.world.WorldContextRegistry
import com.gtnewhorizon.gtnhlib.api.world.WorldContextRegistry.WorldAddress
import codechicken.multipart.PacketScheduler

import java.util.LinkedList
import scala.collection.JavaConversions._
import net.minecraft.network.play.{INetHandlerPlayClient, INetHandlerPlayServer}
import net.minecraft.network.play.server.S40PacketDisconnect
import net.minecraft.util.{ChatComponentText, ChatComponentTranslation}
import net.minecraft.network.NetHandlerPlayServer

class MultipartPH {
  val channel = MultipartMod
  val registryChannel = "ForgeMultipart"

  /** Names the world a whole packet applies to: host dimension in the ForgeMultipart payload, then a reference to the
    * world within it.
    */
  def writeWorld(packet: PacketCustom, world: World): PacketCustom = {
    packet.writeInt(WorldContextRegistry.addressOf(world).hostDimensionId)
    writeWorldRef(packet, world)
  }

  /** Names one world inside the host dimension already written at the start of the ForgeMultipart payload. Written per
    * entry where a single packet can span several worlds, and only costs the namespace key when the world is not the
    * host itself.
    */
  def writeWorldRef(packet: PacketCustom, world: World): PacketCustom = {
    val address = WorldContextRegistry.addressOf(world)
    packet.writeInt(address.subId)
    if (!address.isRoot)
      packet.writeInt(address.namespaceKey)
    packet
  }

  /** Reads what writeWorld wrote: the host dimension followed by a reference to the world within it. */
  def readWorldAddress(packet: PacketCustom): WorldAddress =
    readWorldAddress(packet, packet.readInt, packet.readInt)

  /** Reads what writeWorldRef wrote, completed by the host dimension already read for this packet. */
  def readWorldAddress(packet: PacketCustom, hostDimensionId: Int, subId: Int): WorldAddress = {
    val namespaceKey =
      if (subId != WorldContextRegistry.ROOT_SUB_ID) packet.readInt
      else WorldContextRegistry.ROOT_NAMESPACE_KEY
    new WorldAddress(hostDimensionId, namespaceKey, subId)
  }

  /** Chunk watches are per world, not per player: a player watching a virtual world is a different watcher from the
    * same player watching its host.
    */
  def watcherKey(p: EntityPlayer, world: World): WatcherKey = {
    val address = WorldContextRegistry.addressOf(world)
    WatcherKey(p.getEntityId, address.namespaceKey, address.subId)
  }
}

case class WatcherKey(entityId: Int, namespaceKey: Int, subId: Int)

object MultipartCPH extends MultipartPH with IClientPacketHandler {
  def handlePacket(
      packet: PacketCustom,
      mc: Minecraft,
      netHandler: INetHandlerPlayClient
  ) {
    try {
      WorldDebug.log(
        "client packet type=" + packet.getType +
          " theWorld=" + WorldDebug.describe(Minecraft.getMinecraft.theWorld)
      )
      packet.getType match {
        case 1 => handlePartRegistration(packet, netHandler)
        case 2 =>
          val address = readWorldAddress(packet)
          WorldDebug.log("  desc address host=" + address.hostDimensionId + " ns=" + address.namespaceKey + " sub=" + address.subId)
          val world = WorldContextRegistry.getClientWorld(address)
          WorldDebug.log("  desc resolved to " + WorldDebug.describe(world))
          handleCompressedTileDesc(packet, world)
        case 3 =>
          val hostWorld = WorldContextRegistry.getClientWorld(
            new WorldAddress(
              packet.readInt,
              WorldContextRegistry.ROOT_NAMESPACE_KEY,
              WorldContextRegistry.ROOT_SUB_ID
            )
          )
          handleCompressedTileData(packet, hostWorld)
      }
    } catch {
      case e: RuntimeException
          if e.getMessage != null && e.getMessage.startsWith("DC: ") =>
        netHandler.handleDisconnect(
          new S40PacketDisconnect(
            new ChatComponentText(e.getMessage.substring(4))
          )
        )
    }
  }

  def handlePartRegistration(
      packet: PacketCustom,
      netHandler: INetHandlerPlayClient
  ) {
    val missing = MultiPartRegistry.readIDMap(packet)
    if (!missing.isEmpty)
      netHandler.handleDisconnect(
        new S40PacketDisconnect(
          new ChatComponentTranslation(
            "multipart.missing",
            missing.mkString(", ")
          )
        )
      )
  }

  def handleCompressedTileDesc(packet: PacketCustom, world: World) {
    val cc = new ChunkCoordIntPair(packet.readInt, packet.readInt)
    val num = packet.readUShort
    for (i <- 0 until num)
      TileMultipart.handleDescPacket(
        world,
        new BlockCoord(
          packet.readByte + (cc.chunkXPos << 4),
          packet.readInt,
          packet.readByte + (cc.chunkZPos << 4)
        ),
        packet
      )
  }

  /** Entries carry their own world reference, so one packet can cover several worlds sharing a host dimension. */
  def handleCompressedTileData(packet: PacketCustom, hostWorld: World) {
    var subId = packet.readInt
    while (subId != Int.MaxValue) {
      val address = readWorldAddress(packet, hostWorld.provider.dimensionId, subId)
      WorldDebug.log(
        "  data entry host=" + address.hostDimensionId + " ns=" + address.namespaceKey + " sub=" + address.subId +
          " in " + WorldDebug.describe(hostWorld)
      )
      val world = WorldContextRegistry.getSubWorld(hostWorld, address)
      WorldDebug.log("  data entry resolved to " + WorldDebug.describe(world))
      val pos = new BlockCoord(packet.readInt, packet.readInt, packet.readInt)
      var i = packet.readUByte
      while (i < 255) {
        TileMultipart.handlePacket(pos, world, i, packet)
        i = packet.readUByte
      }
      subId = packet.readInt
    }
  }
}

object MultipartSPH
    extends MultipartPH
    with IServerPacketHandler
    with IHandshakeHandler {
  class MCByteStream(bout: ByteArrayOutputStream)
      extends MCDataOutputWrapper(new DataOutputStream(bout)) {
    def getBytes = bout.toByteArray
  }

  private val updateMap = Map[World, Map[BlockCoord, MCByteStream]]()

  /** These maps are keyed by watcher rather than by player object, so that new player instances with the same entity
    * id don't conflict world references, and so that one player watching several worlds keeps them apart.
    */
  private val chunkWatchers = new HashMap[WatcherKey, Set[ChunkCoordIntPair]]
    with MultiMap[WatcherKey, ChunkCoordIntPair]
  private val newWatchers = Map[WatcherKey, LinkedList[ChunkCoordIntPair]]()

  def handlePacket(
      packet: PacketCustom,
      sender: EntityPlayerMP,
      netHandler: INetHandlerPlayServer
  ) {
    packet.getType match {
      case 1 => ControlKeyModifer.map.put(sender, packet.readBoolean)
    }
  }

  def handshakeRecieved(netHandler: NetHandlerPlayServer) {
    val packet = new PacketCustom(registryChannel, 1)
    MultiPartRegistry.writeIDMap(packet)
    netHandler.sendPacket(packet.toPacket)
  }

  def onWorldUnload(world: World) {
    if (!world.isRemote)
      updateMap.remove(world)
  }

  def getTileStream(world: World, pos: BlockCoord) = {
    WorldDebug.log("getTileStream " + WorldDebug.describe(world) + " pos=" + pos)
    updateMap
      .getOrElseUpdate(
        world, {
          if (world.isRemote)
            throw new IllegalArgumentException(
              "Cannot use MultipartSPH on a client world"
            )
          Map()
        }
      )
      .getOrElseUpdate(
        pos, {
          val s = new MCByteStream(new ByteArrayOutputStream)
          s.writeCoord(pos)
          s
        }
      )
  }

  def onTickEnd(players: Seq[EntityPlayerMP]) {
    PacketScheduler.sendScheduled()

    // Worlds this call is responsible for. Their updates are cleared once every player here has been served, rather
    // than inside the player loop, where a second watcher of the same world would miss them.
    val serviced = Set[World]()

    if (WorldDebug.enabled && (updateMap.exists(!_._2.isEmpty) || !newWatchers.isEmpty)) {
      WorldDebug.log(
        "onTickEnd players=" + players.size + " updateMap=" + updateMap
          .map(e => WorldDebug.describe(e._1) + "->" + e._2.size)
          .mkString("{", ", ", "}") +
          " newWatchers=" + newWatchers.map(e => e._1 + "->" + e._2.size).mkString("{", ", ", "}") +
          " chunkWatchers=" + chunkWatchers.map(e => e._1 + "->" + e._2.size).mkString("{", ", ", "}")
      )
    }

    for (p <- players) {
      var packet: PacketCustom = null
      // A player can hold updates in any world sharing its host dimension, not only the one it stands in.
      val playerWorlds = WorldContextRegistry.getWorlds(p.worldObj)
      WorldDebug.log(
        "  player " + WorldDebug.describe(p) + " worlds=" + playerWorlds.map(WorldDebug.describe).mkString("[", " | ", "]")
      )
      for (world <- playerWorlds) {
        val key = watcherKey(p, world)
        WorldDebug.log(
          "    world " + WorldDebug.describe(world) + " key=" + key + " watched=" + chunkWatchers.containsKey(key) +
            " pendingUpdates=" + updateMap.get(world).map(_.size).getOrElse(0)
        )
        if (chunkWatchers.containsKey(key)) {
          serviced += world
          updateMap.get(world) match {
            case Some(m) if !m.isEmpty =>
              val chunks = chunkWatchers(key)
              for (
                (pos, stream) <- m
                if chunks(new ChunkCoordIntPair(pos.x >> 4, pos.z >> 4))
              ) {
                if (packet == null) {
                  packet = new PacketCustom(channel, 3).compress()
                  packet.writeInt(WorldContextRegistry.addressOf(p.worldObj).hostDimensionId)
                }
                WorldDebug.log("      sending update pos=" + pos + " in " + WorldDebug.describe(world))
                writeWorldRef(packet, world)
                packet.writeByteArray(stream.getBytes)
                packet.writeByte(255) // terminator
              }
            case _ =>
          }
        }
      }
      if (packet != null) {
        packet.writeInt(Int.MaxValue) // terminator
        WorldDebug.log("  -> update packet to " + WorldDebug.describe(p))
        packet.sendToPlayer(p)
      }
    }
    for (world <- serviced)
      updateMap.get(world).foreach(_.clear())

    for (p <- players) {
      // Watches are recorded against the world the chunk belongs to, so a player picks up new watches in every world
      // sharing its host dimension, not only the one it stands in.
      for (world <- WorldContextRegistry.getWorlds(p.worldObj)) {
        val key = watcherKey(p, world)
        if (newWatchers.containsKey(key)) {
          WorldDebug.log(
            "  draining newWatchers key=" + key + " count=" + newWatchers(key).size + " in " + WorldDebug.describe(world)
          )
          for (c <- newWatchers(key)) {
            val chunk = world.getChunkFromChunkCoords(c.chunkXPos, c.chunkZPos)
            val pkt = getDescPacket(
              chunk,
              chunk.chunkTileEntityMap
                .asInstanceOf[JMap[_, TileEntity]]
                .values
                .iterator
            )
            WorldDebug.log(
              "    desc chunk=(" + c.chunkXPos + "," + c.chunkZPos + ") tiles=" +
                chunk.chunkTileEntityMap.size + " packet=" + (if (pkt == null) "none" else "sent to " + p.getCommandSenderName)
            )
            if (pkt != null) {
              pkt.sendToPlayer(p)
            }
            chunkWatchers.addBinding(key, c)
          }
          newWatchers.remove(key)
        }
      }
    }
  }

  def onChunkWatch(p: EntityPlayer, c: ChunkCoordIntPair) {
    val key = watcherKey(p, p.worldObj)
    WorldDebug.log(
      "onChunkWatch " + WorldDebug.describe(p) + " chunk=(" + c.chunkXPos + "," + c.chunkZPos + ") key=" + key
    )
    newWatchers.getOrElseUpdate(key, new LinkedList).add(c)
  }

  def onChunkUnWatch(p: EntityPlayer, c: ChunkCoordIntPair) {
    val key = watcherKey(p, p.worldObj)
    WorldDebug.log(
      "onChunkUnWatch " + WorldDebug.describe(p) + " chunk=(" + c.chunkXPos + "," + c.chunkZPos + ") key=" + key
    )
    newWatchers.get(key) match {
      case Some(chunks) => chunks.remove(c)
      case _            =>
    }
    chunkWatchers.removeBinding(key, c)
  }

  def getDescPacket(chunk: Chunk, it: Iterator[TileEntity]): PacketCustom = {
    val s = new MCByteStream(new ByteArrayOutputStream)

    var num = 0
    while (it.hasNext) {
      val tile = it.next
      if (tile.isInstanceOf[TileMultipart]) {
        s.writeByte(tile.xCoord & 0xf)
        s.writeInt(tile.yCoord)
        s.writeByte(tile.zCoord & 0xf)
        tile.asInstanceOf[TileMultipart].writeDesc(s)
        num += 1
      }
    }
    WorldDebug.log(
      "getDescPacket chunk=(" + chunk.xPosition + "," + chunk.zPosition + ") multiparts=" + num + " in " +
        WorldDebug.describe(chunk.worldObj)
    )
    if (num != 0) {
      return writeWorld(new PacketCustom(channel, 2).compress(), chunk.worldObj)
        .writeInt(chunk.xPosition)
        .writeInt(chunk.zPosition)
        .writeShort(num)
        .writeByteArray(s.getBytes)
    }
    return null
  }
}
