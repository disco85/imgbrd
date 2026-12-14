module LinkPreview where

import Prelude ((<<<), (=<<), pure)
-- import Data.Number
import Effect (Effect)
import Effect.Aff (Aff)
import Control.Promise (Promise, toAffE)
import Data.Either (Either)
import Data.Maybe (Maybe, fromMaybe)
-- import Effect
import Foreign (Foreign, MultipleErrors)
import Simple.JSON as JSON


-- | Options for `preview()` and `parseHTML()`.
type PreviewOptions =
  {
    {- |Timeout in milliseconds for the whole `preview()` call, from 0 to
        2_147_483_647, covering redirects, the body read and any meta-refresh hop
        (default: 8000) -}
    timeout :: Number
    -- |Maximum decoded response-body bytes to retain (default: 30_000)
  , maxBytes :: Number
    -- |User-Agent header (default: "Twitterbot/1.0")
  , userAgent :: String
    -- |Follow HTTP redirects (default: true)
  , followRedirects :: Boolean
    {- |Maximum redirects per call, HTTP and meta refresh combined; must be a
    non-negative integer (default: 10) -}
  , maxRedirects :: Number
    {- |Follow <head> <meta http-equiv="refresh"> redirects with a delay of 10 seconds
       or less (longer delays are page reloads, not redirects). Disabling this
       skips the extra HTTP round-trip at the cost of missing
       Cloudflare-challenged or JS-redirect pages. (default: false) -}
  , followMetaRefresh :: Boolean
    {- |Continue parsing <body> for JSON-LD scripts and image fallbacks after </head>.
       Disabling this stops strictly at </head>, allowing much lower maxBytes (e.g. 30_000)
       for maximum speed. (default: false) -}
  , includeBodyContent :: Boolean
}


defaultPreviewOptions :: PreviewOptions
defaultPreviewOptions =
  { timeout: 8_000.0
  , maxBytes: 30_000.0
  , userAgent: "Twitterbot/1.0"
  , followRedirects: true
  , maxRedirects: 10.0
  , followMetaRefresh: false
  , includeBodyContent: false
  }


-- | Metadata extracted from a fetched URL or parsed HTML document.
type PreviewResult =
  {
    -- | Final fetched URL after redirects. `parseHTML()` returns the canonical URL.
    url :: String
    -- | HTTP status code of the final response. `parseHTML()` returns 0.
  , statusCode :: Number
    -- | og:title → twitter:title → Dublin Core → <title> → JSON-LD headline/name of the page's main entity
  , title :: Maybe String
    -- | og:description → twitter:description → meta description → JSON-LD → Dublin Core
  , description :: Maybe String
    -- | Preview image URL, resolved and filtered to http(s)
  , image :: Maybe String
    -- | og:image:alt or twitter:image:alt
  , imageAlt :: Maybe String
    -- | og:image:width, or the body <img> width attribute when that image is used; numeric only
  , imageWidth :: Maybe Number
    -- | og:image:height, or the body <img> height attribute when that image is used; numeric only
  , imageHeight :: Maybe Number
    -- | og:site_name → JSON-LD publisher → JSON-LD WebSite name → hostname
  , siteName :: String
    -- | Declared favicon, or the origin's /favicon.ico as a fallback guess
  , favicon :: Maybe String
    -- | og:type, defaults to "website"
  , mediaType :: String
    -- | rel=canonical → og:url → fetched URL
  , canonicalUrl :: String
    -- | JSON-LD author/creator → author meta tags → Dublin Core creator
  , author :: Maybe String
    -- | og:locale
  , locale :: Maybe String
    -- | <html lang> → content-language meta → og:locale language prefix
  , lang :: Maybe String
    -- | article:published_time → JSON-LD datePublished → Dublin Core date
  , publishedDate :: Maybe String
    -- | meta keywords, split on commas
  , keywords :: Maybe (Array String)
    -- | og:video URL, filtered to http(s)
  , video :: Maybe String
    -- | og:video:type MIME type (e.g. "video/mp4"); null when there is no video
  , videoType :: Maybe String
    -- | og:audio URL, filtered to http(s)
  , audio :: Maybe String
    -- | twitter:card type
  , twitterCard :: Maybe String
    -- | twitter:site handle
  , twitterSite :: Maybe String
    -- | twitter:creator handle
  , twitterCreator :: Maybe String
    -- | twitter:player embed URL (an iframe page), filtered to http(s)
  , twitterPlayer :: Maybe String
    -- | twitter:player:stream raw media URL, filtered to http(s)
  , twitterPlayerStream :: Maybe String
    -- | theme-color meta value
  , themeColor :: Maybe String
    -- | Discovered oEmbed endpoint URL. Not fetched.
  , oEmbedUrl :: Maybe String
    {- | Discovered Markdown alternate URL from `<link rel="alternate" type="text/markdown">`
     or an HTTP `Link` response header. Filtered to http(s) and not fetched.
    -}
  , markdownUrl :: Maybe String
    {- | True when `maxBytes` cut the response before linkpeek saw everything it
     reads (the end of `<head>`, or the whole document with
     `includeBodyContent`), so later metadata may be missing. Raise `maxBytes`
     to recover it. `parseHTML()` returns false.
    -}
  , truncated :: Boolean
}

foreign import previewImpl :: String -> PreviewOptions -> Effect (Promise Foreign)


-- |Fetches metadata without decoding
previewRaw :: String -> Maybe PreviewOptions -> Aff Foreign
previewRaw url = toAffE <<< previewImpl url <<< fromMaybe defaultPreviewOptions


-- | Fetches and decode metadata.
preview :: String -> Maybe PreviewOptions -> Aff (Either MultipleErrors PreviewResult)
preview url opts = pure <<< JSON.read =<< previewRaw url opts
