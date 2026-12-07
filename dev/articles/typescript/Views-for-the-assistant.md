# Views for the assistant

The module that blockr.assistant loads to describe the dock’s views to
its model.

## assistant

The module `assistant` of blockr.dock, which tells blockr.assistant’s
model what the dock’s state holds now. The package lists it in R, in the
`modules` of its `._BLOCKR_MODULES_`, so that its id is `assistant`
within blockr.dock, as `core.id("blockr.dock", "assistant")` names it.
Each time the assistant calls its model, it loads the module and calls
describe() of its default export for each plugin of blockr.dock that the
app runs. The guide to the client of blockr.dock shows the lines that
describe() returns
(<https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/client.html#the-module-assistant>).

### default

> **default**: `object`

Defined in:
[srcts/modules/assistant/index.ts:79](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/assistant/index.ts#L79)

What the module gives blockr.assistant, its describe().

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
|  `describe()` | (`plugin`, `state`) =\> `string`\[\] | Returns the lines that tell the model what the dock’s state holds now: the active view, and each view with the panels that its grid places. It returns none for another plugin class, or if the board holds no state for the dock. It throws if the state does not have the shape of the dock’s state. | [srcts/modules/assistant/index.ts:87](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/assistant/index.ts#L87) |
