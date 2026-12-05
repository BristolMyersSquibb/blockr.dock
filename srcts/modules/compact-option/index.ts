/**
 * The module of the dock's board option compact, whether each block card
 * shows a compact header.
 * In R, blockr.dock lists the module with the board option's id.
 * Its default export is the board option without its id.
 * The guide to the client of blockr.dock follows the dock's board options from
 * their definitions to the page
 * (https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/client.html#board-options).
 * @module
 */

// The module ../../options defines the board option.

import { compact } from "../../options/index.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

/** The board option without its id, as `Option` has it. */
export default compact;
