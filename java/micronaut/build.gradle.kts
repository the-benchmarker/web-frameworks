plugins {
    id("io.micronaut.application") version "5.1.+"
    id("com.gradleup.shadow") version "9.+"
    id("io.micronaut.aot") version "5.1.+"
}

version = "0.1"
group = "com.example"

repositories {
    mavenCentral()
    gradlePluginPortal()
}

dependencies {
    annotationProcessor("io.micronaut:micronaut-http-validation")
    annotationProcessor("io.micronaut.serde:micronaut-serde-processor")
    implementation("io.micronaut:micronaut-runtime")
    implementation("io.micronaut.serde:micronaut-serde-jackson")
    compileOnly("io.micronaut:micronaut-http-client")
    runtimeOnly("ch.qos.logback:logback-classic")
}

application {
    mainClass.set("com.example.Application")
}

val jvmTarget = providers.gradleProperty("jvmTarget")

java {
    val target = jvmTarget.getOrElse(JavaVersion.current().majorVersion)
    toolchain.languageVersion.set(JavaLanguageVersion.of(target.toInt()))
}

graalvmNative.toolchainDetection = false

micronaut {
    runtime("netty")
    processing {
        incremental.set(true)
        annotations.add("com.example.*")
        annotations.add("server.controller.*")
    }
    aot {
        optimizeServiceLoading = false
        convertYamlToJava = false
        precomputeOperations = true
        cacheEnvironment = true
        optimizeClassLoading = true
        deduceEnvironment = true
        optimizeNetty = true
        replaceLogbackXml = true
    }
}

tasks.named<io.micronaut.gradle.docker.NativeImageDockerfile>("dockerfileNative") {
    jdkVersion = jvmTarget.getOrElse("25")
}
