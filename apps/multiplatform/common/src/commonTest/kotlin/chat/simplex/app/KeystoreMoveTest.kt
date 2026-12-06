package chat.simplex.app

import chat.simplex.common.model.SharedPreference
import chat.simplex.common.platform.CryptorInterface
import chat.simplex.common.views.helpers.DatabaseUtils
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNull
import kotlin.test.assertTrue

class KeystoreMoveTest {
  private class Crash : Exception()

  private data class Key(val id: Int, val strongBox: Boolean)

  private class Device(
    val keys: MutableMap<String, Key> = mutableMapOf(),
    val disk: MutableMap<String, String> = mutableMapOf(),
    var nextId: Int = 0,
  ) : CryptorInterface {
    val prefs = disk.toMutableMap()
    val writes = mutableListOf<Pair<String, String?>>()
    var keyChangesLeft = Int.MAX_VALUE
    var strongBoxFails = false

    fun copy() = Device(keys.toMutableMap(), disk.toMutableMap(), nextId).also { it.strongBoxFails = strongBoxFails }

    fun item() = DatabaseUtils.KeyStoreItem(ALIAS, pref("P"), pref("IV"), pref("S"), this)

    fun start(): Device {
      try {
        item().moveFromStrongBox()
      } catch (e: Crash) {
      }
      return this
    }

    fun restart(durableWrites: Int = writes.size): Device {
      writes.take(durableWrites).forEach { (name, value) -> if (value == null) disk.remove(name) else disk.put(name, value) }
      return Device(keys, disk, nextId).also { it.strongBoxFails = strongBoxFails }
    }

    fun settle(): Device = (1..8).fold(this) { device, _ -> device.start().restart() }

    fun newKey(alias: String, strongBox: Boolean): Key {
      changeKeys()
      return Key(nextId++, strongBox).also { keys[alias] = it }
    }

    private fun changeKeys() {
      if (keyChangesLeft-- <= 0) throw Crash()
    }

    private fun pref(name: String) = SharedPreference<String?>(
      get = { prefs[name] },
      set = { value ->
        if (value == null) prefs.remove(name) else prefs.put(name, value)
        writes += name to value
      }
    )

    override fun encryptText(text: String, alias: String): Pair<ByteArray, ByteArray> {
      val key = keys[alias] ?: newKey(alias, strongBox = false)
      val iv = "${nextId++}"
      return "${key.id}|$iv|$text".toByteArray() to iv.toByteArray()
    }

    override fun decryptText(data: ByteArray, iv: ByteArray, alias: String): String? {
      val key = keys[alias] ?: return null
      if (key.strongBox && strongBoxFails) return null
      val (id, keyIv, text) = String(data).split("|", limit = 3)
      return if (id == "${key.id}" && keyIv == String(iv)) text else null
    }

    override fun decryptData(data: ByteArray, iv: ByteArray, alias: String): String? = decryptText(data, iv, alias)

    override fun deleteKey(alias: String) {
      if (alias !in keys) return
      changeKeys()
      keys.remove(alias)
    }

    override fun keyStorage(alias: String): String? = null

    override fun isStrongBoxKey(alias: String): Boolean = keys[alias]?.strongBox == true
  }

  private fun strongBoxDevice(secret: String): Device =
    Device().apply {
      newKey(ALIAS, strongBox = true)
      item().set(secret)
    }.restart()

  private fun Device.assertMoved(secret: String) {
    assertEquals(secret, item().get())
    assertFalse(isStrongBoxKey(ALIAS))
    assertNull(prefs["S"])
    assertFalse(STAGING_ALIAS in keys)
  }

  @Test
  fun strongBoxKeyIsMoved() {
    val device = strongBoxDevice("secret").settle()
    device.assertMoved("secret")
    val settled = device.copy()
    device.start()
    assertEquals(settled.keys, device.keys)
    assertEquals(settled.disk, device.prefs)
  }

  @Test
  fun keyOutsideStrongBoxIsKept() {
    val device = Device().apply { item().set("secret") }.restart()
    val key = device.keys[ALIAS]
    val stored = device.disk.toMap()
    val settled = device.settle()
    assertEquals(key, settled.keys[ALIAS])
    assertEquals(stored, settled.disk)
  }

  @Test
  fun interruptedMoveKeepsSecret() {
    fun explore(device: Device, starts: Int) {
      device.copy().settle().assertMoved("secret")
      if (starts == 0) return
      val full = device.copy().start()
      val keyChanges = Int.MAX_VALUE - full.keyChangesLeft
      for (allowed in 0..keyChanges) {
        val run = device.copy().apply { keyChangesLeft = allowed }.start()
        for (durable in 0..run.writes.size) {
          explore(device.copy().apply { keyChangesLeft = allowed }.start().restart(durable), starts - 1)
        }
      }
    }
    explore(strongBoxDevice("secret"), 4)
  }

  @Test
  fun secretChangedDuringMoveIsKept() {
    for (startsBefore in 1..3) {
      val device = (1..startsBefore).fold(strongBoxDevice("secret")) { d, _ -> d.start().restart() }
      device.item().set("new secret")
      device.restart().settle().assertMoved("new secret")
    }
  }

  @Test
  fun secretRemovedDuringMoveStaysRemoved() {
    for (startsBefore in 1..3) {
      val device = (1..startsBefore).fold(strongBoxDevice("secret")) { d, _ -> d.start().restart() }
      device.item().remove()
      val settled = device.restart().settle()
      assertNull(settled.item().get())
      assertNull(settled.disk["P"])
      assertNull(settled.disk["S"])
      assertTrue(settled.keys.isEmpty())
    }
  }

  @Test
  fun secretUnreadableInStrongBoxStaysAsItWas() {
    val device = strongBoxDevice("secret")
    val stored = device.disk.toMap()
    val failing = device.apply { strongBoxFails = true }.settle()
    assertTrue(failing.isStrongBoxKey(ALIAS))
    assertEquals(stored, failing.disk)
    failing.apply { strongBoxFails = false }.settle().assertMoved("secret")
  }

  companion object {
    private const val ALIAS = "databasePassword"
    private const val STAGING_ALIAS = "databasePasswordStaged"
  }
}
