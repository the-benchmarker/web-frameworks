plugins {
    kotlin("jvm") version "2.5.+"
    application
    id("com.gradleup.shadow") version "+"
}

kotlin {
    val target = providers.gradleProperty("jvmTarget").getOrElse(JavaVersion.current().majorVersion)
    jvmToolchain(target.toInt())
}

application {
    mainClass = "benchmark.javalin.BenchKt"
}

repositories {
    mavenCentral()
}

dependencies {
    implementation("io.javalin:javalin:7.3.+")
    implementation("org.slf4j:slf4j-nop:2.0.+")
}

tasks {
    shadowJar {
        archiveBaseName.set("server")
        archiveClassifier = null
        archiveVersion = null
        mergeServiceFiles()
        isZip64 = true
    }

    build {
        dependsOn(shadowJar)
    }
}

dependencies { implementation("com.fasterxml.jackson.core:jackson-databind:2.20.1") }
