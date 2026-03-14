{-
  Knowledge Center: SOP documents (images and PDFs).
  - Images/PDF: direct upload (base64) -> S3 put -> store s3Path and fileType in knowledge_center.
  - SOP types and document name/id mapping are stored in transporter config (per merchantOpCity).
-}

module SharedLogic.KnowledgeCenter
  ( knowledgeCenterSopList,
    knowledgeCenterGetDocument,
    knowledgeCenterUploadImage,
    knowledgeCenterRenameSopType,
    knowledgeCenterDeleteDocument,
    knowledgeCenterDeleteBySopType,
  )
where

import AWS.S3 as S3
import qualified Data.ByteString as BS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified Domain.Types.Extra.TransporterConfig as Extra
import qualified Domain.Types.KnowledgeCenter as DKC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.TransporterConfig (TransporterConfigD (..))
import EulerHS.Types (base64Decode)
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.Cac.TransporterConfig as CCT
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.KnowledgeCenter as QKC
import Tools.Error

-- | List SOP types and their documents (id, documentName) from transporter config.
-- When mbSopType is provided, only that sopType is returned (filter to avoid huge responses).
knowledgeCenterSopList ::
  (CacheFlow m r, MonadFlow m, EsqDBFlow m r) =>
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  m [(Text, [(Text, Text)])]
knowledgeCenterSopList merchantShortId opCity mbMerchantOperatingCityId mbSopType = do
  (_merchant, mocId) <- resolveMerchantAndCity merchantShortId opCity mbMerchantOperatingCityId
  transporterConfig <- CCT.findByMerchantOpCityId mocId Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  let configMap = Extra.unKnowledgeCenterSopDocumentsConfig transporterConfig.knowledgeCenterSopDocuments
  let filtered =
        case mbSopType of
          Nothing -> Map.toList configMap
          Just st -> maybe [] (\docs -> [(st, docs)]) $ Map.lookup st configMap
  let asPairs = map (\(sopType, entries) -> (sopType, map (\e -> (e.knowledgeCenterId, e.documentName)) entries)) filtered
  pure $ sortOn fst asPairs

-- | Get document for viewing: image or PDF as base64 (video not supported).
-- Returns (fileType, imageBase64, viewLink, documentName).
-- Scoped to caller's MOC: rejects if the document belongs to another tenant.
knowledgeCenterGetDocument ::
  (CacheFlow m r, MonadFlow m, EsqDBFlow m r, HasField "s3Env" r (S3.S3Env m)) =>
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  m (S3.FileType, Maybe Text, Maybe Text, Text)
knowledgeCenterGetDocument merchantShortId opCity knowledgeCenterId = do
  (_merchant, mocId) <- resolveMerchantAndCity merchantShortId opCity Nothing
  kc <- QKC.findById (Id knowledgeCenterId) >>= fromMaybeM (InvalidRequest "KnowledgeCenter document not found")
  unless (kc.merchantOperatingCityId == mocId) $
    throwError $ InvalidRequest "KnowledgeCenter document not found"
  case kc.fileType of
    S3.Image -> do
      content <- S3.get (T.unpack kc.s3Path)
      pure (S3.Image, Just content, Nothing, fromMaybe "" kc.documentName)
    S3.PDF -> do
      content <- S3.get (T.unpack kc.s3Path)
      pure (S3.PDF, Just content, Nothing, fromMaybe "" kc.documentName)
    S3.Video ->
      throwError $ InvalidRequest "Video viewing is not supported in this flow"
    _ ->
      throwError $ InvalidRequest "Unsupported file type for viewing (only Image and PDF are supported)"

-- | Resolve merchant and optional operating city (from path city or request).
resolveMerchantAndCity ::
  (CacheFlow m r, MonadFlow m, EsqDBFlow m r) =>
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  m (DM.Merchant, Id DMOC.MerchantOperatingCity)
resolveMerchantAndCity merchantShortId opCity mbMocIdText = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    case mbMocIdText of
      Just mocIdT
        | not (T.null mocIdT) ->
          CQMOC.findById (Id mocIdT) >>= fromMaybeM (InvalidRequest "Invalid merchantOperatingCityId")
      _ -> CQMOC.getMerchantOpCity merchant (Just opCity)
  pure (merchant, merchantOpCity.id)

-- | Create S3 path for knowledge center media.
createKnowledgeCenterPath ::
  (MonadTime m, MonadReader r m, HasField "s3Env" r (S3.S3Env m)) =>
  Id DMOC.MerchantOperatingCity ->
  Text ->
  S3.FileType ->
  Text ->
  m Text
createKnowledgeCenterPath merchantOpCityId sopType fileType extension = do
  pathPrefix <- asks (.s3Env.pathPrefix)
  now <- getCurrentTime
  let fileName = T.replace (T.singleton ':') (T.singleton '-') (T.pack $ iso8601Show now)
      ext = if T.null extension then ("png" :: Text) else T.toLower (T.strip extension)
  pure
    ( pathPrefix <> "/knowledge-center/mocId-"
        <> merchantOpCityId.getId
        <> "/"
        <> T.take 200 sopType
        <> "/"
        <> show fileType
        <> "/"
        <> fileName
        <> "."
        <> ext
    )

allowedDocumentExtensions :: [Text]
allowedDocumentExtensions = ["jpg", "jpeg", "png", "pdf"]

extensionToFileType :: Text -> S3.FileType
extensionToFileType ext
  | ext == "pdf" = S3.PDF
  | otherwise = S3.Image

knowledgeCenterUploadImage ::
  (CacheFlow m r, MonadFlow m, EsqDBFlow m r, HasField "s3Env" r (S3.S3Env m)) =>
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  m (Maybe (Id DKC.KnowledgeCenter))
knowledgeCenterUploadImage merchantShortId opCity sopType mbImageBase64 mbDocumentName mbFileExtension mbMocId = do
  (merchant, merchantOpCityId) <- resolveMerchantAndCity merchantShortId opCity mbMocId
  transporterConfig <- CCT.findByMerchantOpCityId merchantOpCityId Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let currentMap = Extra.unKnowledgeCenterSopDocumentsConfig transporterConfig.knowledgeCenterSopDocuments

  case mbImageBase64 of
    Nothing -> do
      -- Only sopType: add to transporter config with empty list if not present.
      let updatedMap = if Map.member sopType currentMap then currentMap else Map.insert sopType [] currentMap
      CCT.update transporterConfig {knowledgeCenterSopDocuments = Extra.KnowledgeCenterSopDocumentsConfig updatedMap}
      CCT.clearCache merchantOpCityId
      pure Nothing
    Just imageBase64
      | T.null (T.strip imageBase64) -> do
        -- Empty imageBase64: same as only sopType.
        let updatedMap = if Map.member sopType currentMap then currentMap else Map.insert sopType [] currentMap
        CCT.update transporterConfig {knowledgeCenterSopDocuments = Extra.KnowledgeCenterSopDocumentsConfig updatedMap}
        CCT.clearCache merchantOpCityId
        pure Nothing
    Just imageBase64 -> do
      -- Full upload: add to DB and to config under sopType.
      let documentName = fromMaybe "" mbDocumentName
      imageBytes <- fromMaybeM (InvalidRequest "Failed to decode base64 image") $ base64Decode imageBase64
      let maxSizeInMB = fromMaybe 100 transporterConfig.maxAllowedDocSizeInMB
          maxSizeInBytes = toInteger maxSizeInMB * 1024 * 1024
      when (toInteger (BS.length imageBytes) > maxSizeInBytes) $
        throwError $
          InvalidRequest $
            "Image size " <> show (BS.length imageBytes) <> " bytes exceeds maximum limit of "
              <> show maxSizeInBytes
              <> " bytes ("
              <> show maxSizeInMB
              <> "MB)"

      let sanitizedExt =
            case mbFileExtension of
              Nothing -> "png"
              Just ext ->
                let t = T.strip $ T.dropWhile (== '.') ext
                 in if T.null t then "png" else T.toLower t
      unless (sanitizedExt `elem` allowedDocumentExtensions) $
        throwError $
          InvalidRequest "Only .jpg, .jpeg, .png and .pdf files are allowed for document upload"

      let fileType = extensionToFileType sanitizedExt
      s3Path <- createKnowledgeCenterPath merchantOpCityId sopType fileType sanitizedExt
      S3.put (T.unpack s3Path) imageBase64
      kcId <- generateGUID
      now <- getCurrentTime
      let kc =
            DKC.KnowledgeCenter
              { id = Id kcId,
                fileType,
                sopType,
                documentName = Just documentName,
                merchantOperatingCityId = merchantOpCityId,
                s3Path,
                createdAt = now,
                updatedAt = now,
                merchantId = Just merchant.id
              }
      QKC.create kc
      let entry = Extra.KnowledgeCenterSopDocumentEntry {documentName = documentName, knowledgeCenterId = kcId}
      let newList = entry : fromMaybe [] (Map.lookup sopType currentMap)
      let updatedMap = Map.insert sopType newList currentMap
      CCT.update transporterConfig {knowledgeCenterSopDocuments = Extra.KnowledgeCenterSopDocumentsConfig updatedMap}
      CCT.clearCache merchantOpCityId
      pure (Just (Id kcId))

-- Rename sopType only for the MOC the user called from (path/token).
-- Uses MOC-scoped query so we only load and update current tenant's rows.
knowledgeCenterRenameSopType ::
  (CacheFlow m r, MonadFlow m, EsqDBFlow m r) =>
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Text ->
  m APISuccess
knowledgeCenterRenameSopType merchantShortId opCity newSopType oldSopType = do
  (_merchant, mocId) <- resolveMerchantAndCity merchantShortId opCity Nothing
  transporterConfig <- CCT.findByMerchantOpCityId mocId Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  let currentMap = Extra.unKnowledgeCenterSopDocumentsConfig transporterConfig.knowledgeCenterSopDocuments
  when (newSopType /= oldSopType && Map.member newSopType currentMap) $
    throwError $ InvalidRequest "SOP type already exists; choose a different name or merge documents first"
  rows <- QKC.findAllBySopTypeAndMerchantOperatingCityId (Just 10000) (Just 0) oldSopType mocId
  now <- getCurrentTime
  forM_ rows $ \r ->
    QKC.updateByPrimaryKey r {DKC.sopType = newSopType, DKC.updatedAt = now}
  case Map.lookup oldSopType currentMap of
    Nothing -> pure ()
    Just docs -> do
      let m = Map.delete oldSopType currentMap
      let m' = Map.insert newSopType docs m
      CCT.update transporterConfig {knowledgeCenterSopDocuments = Extra.KnowledgeCenterSopDocumentsConfig m'}
      CCT.clearCache mocId
  pure Success

-- | Delete one document by id; remove from S3, transporter config and knowledge_center (avoids orphan S3 files).
-- Scoped to caller's MOC: rejects if the document belongs to another tenant.
knowledgeCenterDeleteDocument ::
  (CacheFlow m r, MonadFlow m, EsqDBFlow m r, HasField "s3Env" r (S3.S3Env m)) =>
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  m APISuccess
knowledgeCenterDeleteDocument merchantShortId opCity knowledgeCenterId = do
  (_merchant, mocId) <- resolveMerchantAndCity merchantShortId opCity Nothing
  kc <- QKC.findById (Id knowledgeCenterId) >>= fromMaybeM (InvalidRequest "KnowledgeCenter document not found")
  unless (kc.merchantOperatingCityId == mocId) $
    throwError $ InvalidRequest "KnowledgeCenter document not found"
  transporterConfig <- CCT.findByMerchantOpCityId kc.merchantOperatingCityId Nothing >>= fromMaybeM (TransporterConfigNotFound kc.merchantOperatingCityId.getId)
  let currentMap = Extra.unKnowledgeCenterSopDocumentsConfig transporterConfig.knowledgeCenterSopDocuments
  let removeDoc entries =
        let newList = filter (\e -> e.knowledgeCenterId /= knowledgeCenterId) entries
         in if null newList then Nothing else Just newList
  let updatedMap = Map.update removeDoc kc.sopType currentMap
  CCT.update transporterConfig {knowledgeCenterSopDocuments = Extra.KnowledgeCenterSopDocumentsConfig updatedMap}
  CCT.clearCache kc.merchantOperatingCityId
  catch (S3.delete (T.unpack kc.s3Path)) $ \(err :: SomeException) ->
    logWarning $ "KnowledgeCenter: S3 delete failed for " <> kc.s3Path <> ": " <> show err
  QKC.deleteById (Id knowledgeCenterId)
  pure Success

-- | Delete all documents for a sopType in the current MOC only; remove each file from S3, then transporter config and knowledge_center.
-- Uses MOC-scoped query so we only touch the current tenant's data.
knowledgeCenterDeleteBySopType ::
  (CacheFlow m r, MonadFlow m, EsqDBFlow m r, HasField "s3Env" r (S3.S3Env m)) =>
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  m APISuccess
knowledgeCenterDeleteBySopType merchantShortId opCity sopType = do
  (_merchant, mocId) <- resolveMerchantAndCity merchantShortId opCity Nothing
  rows <- QKC.findAllBySopTypeAndMerchantOperatingCityId (Just 10000) (Just 0) sopType mocId
  forM_ rows $ \r ->
    catch (S3.delete (T.unpack r.s3Path)) $ \(err :: SomeException) ->
      logWarning $ "KnowledgeCenter: S3 delete failed for " <> r.s3Path <> ": " <> show err
  transporterConfig <- CCT.findByMerchantOpCityId mocId Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  let currentMap = Extra.unKnowledgeCenterSopDocumentsConfig transporterConfig.knowledgeCenterSopDocuments
  let updatedMap = Map.delete sopType currentMap
  CCT.update transporterConfig {knowledgeCenterSopDocuments = Extra.KnowledgeCenterSopDocumentsConfig updatedMap}
  CCT.clearCache mocId
  QKC.deleteBySopTypeAndMerchantOperatingCityId sopType mocId
  pure Success
