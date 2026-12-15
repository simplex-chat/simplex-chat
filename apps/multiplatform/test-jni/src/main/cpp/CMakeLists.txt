cmake_minimum_required(VERSION 3.10.2)

project("test-jni")

add_library(test-jni SHARED signal-handlers.c)
