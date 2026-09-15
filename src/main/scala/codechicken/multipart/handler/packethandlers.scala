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

  /** Names the world a whole packet applies to: host dimension in the packet header, then a reference to the world
    * within it.
    */
  def writeWorld(packet: PacketCustom, world: World): PacketCustom = {
    packet.setDimensionOverride(WorldContextRegistry.addressOf(world).hostDimensionId)
    writeWorldRef(packet, world)
  }

  /** Names one world inside the host dimension already in the packet header. Written per entry where a single packet
    * can span several worlds, and only costs the namespace key when the world is not the host itself.
    */
  def writeWorldRef(packet: PacketCustom, world: World): PacketCustom = {
    val address = WorldContextRegistry.addressOf(world)
    packet.writeInt(address.subId)
    if (!address.isRoot)
      packet.writeInt(address.namespaceKey)
    packet
  }

  /** Reads what writeWorldRef wrote, completed by the host dimension from the packet header. */
  def readWorldAddress(packet: PacketCustom): WorldAddress = readWorldAddress(packet, packet.readInt)

  def readWorldAddress(packet: PacketCustom, subId: Int): WorldAddress = {
    val namespaceKey =
      if (subId != WorldContextRegistry.ROOT_SUB_ID) packet.readInt
      else WorldContextRegistry.ROOT_NAMESPACE_KEY
    new WorldAddress(packet.getDimensionOverride, namespaceKey, subId)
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
      packet.getType match {
        case 1 => handlePartRegistration(packet, netHandler)
        case 2 =>
          val world = WorldContextRegistry.getClientWorld(readWorldAddress(packet))
          handleCompressedTileDesc(packet, world)
        case 3 =>
          val hostWorld = WorldContextRegistry.getClientWorld(
            new WorldAddress(
              packet.getDimensionOverride,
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
      val world =
        WorldContextRegistry.getSubWorld(hostWorld, readWorldAddress(packet, subId))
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

  def getTileStream(world: World, pos: BlockCoord) =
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

  def onTickEnd(players: Seq[EntityPlayerMP]) {
    PacketScheduler.sendScheduled()

    // Worlds this call is responsible for. Their updates are cleared once every player here has been served, rather
    // than inside the player loop, where a second watcher of the same world would miss them.
    val serviced = Set[World]()

    for (p <- players) {
      var packet: PacketCustom = null
      // A player can hold updates in any world sharing its host dimension, not only the one it stands in.
      for (world <- WorldContextRegistry.getWorlds(p.worldObj)) {
        val key = watcherKey(p, world)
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
                  packet.setDimensionOverride(
                    WorldContextRegistry.addressOf(p.worldObj).hostDimensionId
                  )
                }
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
          for (c <- newWatchers(key)) {
            val chunk = world.getChunkFromChunkCoords(c.chunkXPos, c.chunkZPos)
            val pkt = getDescPacket(
              chunk,
              chunk.chunkTileEntityMap
                .asInstanceOf[JMap[_, TileEntity]]
                .values
                .iterator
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
    newWatchers.getOrElseUpdate(watcherKey(p, p.worldObj), new LinkedList).add(c)
  }

  def onChunkUnWatch(p: EntityPlayer, c: ChunkCoordIntPair) {
    val key = watcherKey(p, p.worldObj)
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
