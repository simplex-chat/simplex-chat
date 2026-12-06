package chat.simplex.common.platform

interface CryptorInterface {
  fun decryptData(data: ByteArray, iv: ByteArray, alias: String): String?
  fun encryptText(text: String, alias: String): Pair<ByteArray, ByteArray>
  fun deleteKey(alias: String)
  fun keyStorage(alias: String): String?
  fun decryptText(data: ByteArray, iv: ByteArray, alias: String): String?
  fun isStrongBoxKey(alias: String): Boolean
}

expect val cryptor: CryptorInterface
