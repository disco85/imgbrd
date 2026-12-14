import { preview } from "linkpeek";

export const previewImpl = url => options => () => preview(url, options);
