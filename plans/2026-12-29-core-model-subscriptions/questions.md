# Questions

- Q1. Is the servers summary moved in the same pull request as the indicator?
  - The indicator holds three numbers; the summary holds records within records, lists, optional fields,
    server addresses and times, so it tests the generated classes on nested data.
  - A, recommended: both in this pull request.
    Users get the indicator updated as subscriptions change, and the summary refreshed by the core while it is open.
  - B: the indicator only.
    Users get the indicator updated as subscriptions change; the summary keeps its requests every second.
  - The indicator is built first either way.
