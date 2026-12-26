import org.jetbrains.kotlin.gradle.tasks.KotlinJvmCompile

plugins {
    kotlin("jvm") version "2.5.+"
    application
    id("com.gradleup.shadow") version "+"
}

buildscript {
    repositories {
        mavenCentral()
        gradlePluginPortal()
    }
}

kotlin {
    val target = providers.gradleProperty("jvmTarget").getOrElse(JavaVersion.current().majorVersion)
    jvmToolchain(target.toInt())
}

application {
	mainClass = "org.http4k.benchmark.BenchmarkServerKt"
}

tasks {
    shadowJar {
        archiveBaseName.set("server")
        archiveClassifier = null
        archiveVersion = null
        mergeServiceFiles()
        dependsOn(distTar, distZip)
        isZip64 = true
    }
}

repositories {
    mavenCentral()
}

tasks {
    withType<KotlinJvmCompile>().configureEach {
        compilerOptions {
            allWarningsAsErrors = false
            freeCompilerArgs.add("-Xjvm-default=all")
        }
    }

}

dependencies {
    implementation(platform("org.http4k:http4k-bom:6.61.+"))
    implementation("org.http4k:http4k-core")
    implementation("org.http4k:http4k-server-undertow")
}


