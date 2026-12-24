# Package index

## Appenders

- [`AppenderAWSCloudWatchLog`](https://s-fleck.github.io/lgrExtra/reference/AppenderAWSCloudWatchLog.md)
  : Log to AWS CloudWatch Logs
- [`AppenderDbi`](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md)
  : Log to databases via DBI
- [`AppenderDynatrace`](https://s-fleck.github.io/lgrExtra/reference/AppenderDynatrace.md)
  : Log to Dynatrace via HTTP
- [`AppenderElasticSearch`](https://s-fleck.github.io/lgrExtra/reference/AppenderElasticSearch.md)
  : Log to ElasticSearch
- [`AppenderGmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderGmail.md)
  : Send emails via the Gmail REST API
- [`AppenderSendmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderSendmail.md)
  : Send emails via sendmailR
- [`AppenderPool`](https://s-fleck.github.io/lgrExtra/reference/AppenderPool.md)
  : Log to databases via pool
- [`AppenderPushbullet`](https://s-fleck.github.io/lgrExtra/reference/AppenderPushbullet.md)
  : Send push-notifications via RPushbullet
- [`AppenderSyslog`](https://s-fleck.github.io/lgrExtra/reference/AppenderSyslog.md)
  : Log to the POSIX system log

## Other functions and classes

- [`LayoutDbi`](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)
  [`LayoutSqlite`](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)
  [`LayoutRjdbc`](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)
  [`LayoutRjdbcDb2`](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)
  [`LayoutDb2`](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)
  [`LayoutMySql`](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)
  [`LayoutPostgres`](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)
  : Format log events for output to databases
- [`LayoutElasticSearch`](https://s-fleck.github.io/lgrExtra/reference/LayoutElasticSearch.md)
  : Format log events for output to ElasticSearch
- [`transform_event_elasticsearch()`](https://s-fleck.github.io/lgrExtra/reference/ElasticSearchLayout.md)
  [`ElasticSearchLayout`](https://s-fleck.github.io/lgrExtra/reference/ElasticSearchLayout.md)
  : A json layout for Elasticsearch ingestion
- [`transform_event_dynatrace()`](https://s-fleck.github.io/lgrExtra/reference/DynatraceLayout.md)
  [`DynatraceLayout`](https://s-fleck.github.io/lgrExtra/reference/DynatraceLayout.md)
  : A json layout for Dynatrace ingestion
- [`Serializer`](https://s-fleck.github.io/lgrExtra/reference/Serializer.md)
  [`SerializerJson`](https://s-fleck.github.io/lgrExtra/reference/Serializer.md)
  : Serializers
- [`select_dbi_layout()`](https://s-fleck.github.io/lgrExtra/reference/select_dbi_layout.md)
  : Automatically select appropriate layout for logging to a database
- [`unpack_json_cols()`](https://s-fleck.github.io/lgrExtra/reference/unpack_json_cols.md)
  : Unserialize data frame columns that contain JSON
- [`as_unix_epoch_ms()`](https://s-fleck.github.io/lgrExtra/reference/as_unix_epoch_ms.md)
  : Convert POSIXct to Unix Epoch milliseconds

## Abstract classes

For developers only

- [`AppenderDigest`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.md)
  : Abstract class for digests (multi-log message notifications)
- [`AppenderMail`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.md)
  : Abstract class for email Appenders
