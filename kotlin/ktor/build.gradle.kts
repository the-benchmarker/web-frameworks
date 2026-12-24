
val ktor_version: String by project
val kotlin_version: String by project
val logback_version: String by project

plugins {
    kotlin("jvm") version "2.5.+"
    id("io.ktor.plugin") version "3.5.+"
}

kotlin {
    val target = providers.gradleProperty("jvmTarget").getOrElse(JavaVersion.current().majorVersion)
    jvmToolchain(target.toInt())
}

group = "com.example"
version = "0.0.1"

application {
    mainClass.set("com.example.ApplicationKt")
}

repositories {
    mavenCentral()
}

dependencies {
    implementation("io.ktor:ktor-server-core-jvm")
    implementation("io.ktor:ktor-server-netty-jvm")
    implementation("ch.qos.logback:logback-classic:$logback_version")
}

ktor {
    fatJar {
        archiveFileName.set("server.jar")
    }
}

dependencies { implementation("com.fasterxml.jackson.core:jackson-databind:2.20.1") }
