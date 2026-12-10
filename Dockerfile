FROM sbtscala/scala-sbt:eclipse-temurin-25.0.5_8_1.13.1_2.13.18
LABEL maintainer="alexander.dobrynin@th-koeln.de"

WORKDIR /lwm
COPY . .
RUN sbt clean stage
CMD target/universal/stage/bin/lwm-reloaded -Dconfig.file=conf/application-prod.conf