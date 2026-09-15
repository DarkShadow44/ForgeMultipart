package codechicken.multipart.handler

import net.minecraft.entity.player.EntityPlayer
import net.minecraft.world.World

import org.apache.logging.log4j.LogManager

import com.gtnewhorizon.gtnhlib.api.world.WorldContextRegistry

/** Tracing for the virtual-world addressing path. Off unless -Dforgemultipart.worlddebug=true is passed, since every
  * hook here sits on a per-tick or per-packet path.
  */
object WorldDebug {

  val enabled: Boolean =
    java.lang.Boolean.getBoolean("forgemultipart.worlddebug")

  private val logger = LogManager.getLogger("FMP-WorldDebug")

  def log(msg: => String) {
    if (enabled) logger.info(msg)
  }

  /** Identifies a world without assuming it resolves: a broken address is exactly what we are hunting. */
  def describe(world: World): String = {
    if (world == null) return "null"
    val side = if (world.isRemote) "client" else "server"
    val dim = try { String.valueOf(world.provider.dimensionId) }
    catch { case e: Throwable => "dim?" }
    val address = try {
      val a = WorldContextRegistry.addressOf(world)
      "host=" + a.hostDimensionId + " ns=" + a.namespaceKey + " sub=" + a.subId
    } catch { case e: Throwable => "addressOf threw " + e }
    side + " " + world.getClass.getSimpleName + " provider.dim=" + dim + " [" + address + "]"
  }

  def describe(p: EntityPlayer): String = {
    if (p == null) return "null"
    p.getClass.getSimpleName + "#" + p.getEntityId + " '" + p.getCommandSenderName + "' in " + describe(p.worldObj)
  }
}
