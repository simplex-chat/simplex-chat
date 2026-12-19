plugins {
  id("com.android.library")
  kotlin("android")
}

android {
  namespace = "chat.simplex.testjni"
  compileSdk = 36
  ndkVersion = "23.1.7779620"
  defaultConfig {
    minSdk = 26
    ndk.abiFilters += listOf("arm64-v8a", "armeabi-v7a")
  }
  externalNativeBuild {
    cmake {
      path(file("src/main/cpp/CMakeLists.txt"))
    }
  }
}
