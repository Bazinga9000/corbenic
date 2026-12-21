module Frontend.TypeChecker.Expand where

import Syntax.Surface
import Syntax.Identifier
import Syntax.Location
import Frontend.TypeChecker.Error
import Control.Monad.Except
import Frontend.TypeChecker.Tc
import Data.Map qualified as M
import Data.Set qualified as S
import Data.List.NonEmpty qualified as NE

-- replaces a user type variable in a surface type with a target type
-- respecting quantifiers (does not go into quantifiers who match the source)
-- does not recurse into the target type
-- does not touch quantifier binders
substIdentifier :: Identifier -> SurfaceType Span -> SurfaceType Span -> SurfaceType Span
substIdentifier source target ty =
    let c = substIdentifier source target
     in case ty of
            STName t@(Annotated _ ident) -> if ident /= source then STName t else target
            STApp sp a b -> STApp sp (c a) (c b)
            STFun sp a b -> STFun sp (c a) (c b)
            STList sp a -> STList sp (c a)
            STTuple sp as -> STTuple sp $ fmap c as
            STConstraint sp ctx -> STConstraint sp $ substIdentifierContext source target ctx
            STConstrained sp ctx t -> STConstrained sp (substIdentifierContext source target ctx) (c t)
            t@(STForall sp idents body) -> if source `elem` fmap annVal idents then t else STForall sp idents $ c body
            t@(STExists sp idents body) -> if source `elem` fmap annVal idents then t else STExists sp idents $ c body

substIdentifierContext :: Identifier -> SurfaceType Span -> SurfaceClassContext Span -> SurfaceClassContext Span
substIdentifierContext source target (SurfaceClassContext sp apps) = SurfaceClassContext sp $ fmap (substIdentifierClassApp source target) apps

substIdentifierClassApp :: Identifier -> SurfaceType Span -> SurfaceClassApp Span -> SurfaceClassApp Span
substIdentifierClassApp source target (SurfaceClassApp ann name args) = SurfaceClassApp ann name $ fmap (substIdentifier source target) args


-- helper for renameQuantifierBinders that doesn't care what quantifier it is
rename' :: NonEmpty (Annotated Span Identifier) -> SurfaceType Span -> Tc (SurfaceType Span, NonEmpty (Annotated Span Identifier))
rename' ids body = do
    freshIdents <- mapM (const freshIdentifier) ids
    let mkSubst (Annotated sp ident) ident' = substIdentifier ident (STName (Annotated sp ident'))
    let substAll = foldr (.) id $ NE.zipWith mkSubst ids freshIdents
    let swapName (Annotated sp _) = Annotated sp
    body' <- renameQuantifierBinders $ substAll body
    return (body', NE.zipWith swapName ids freshIdents)

-- renames quantifier binders to freshly generated names
renameQuantifierBinders :: SurfaceType Span -> Tc (SurfaceType Span)
renameQuantifierBinders t@(STName _) = return t
renameQuantifierBinders (STApp sp a b) = STApp sp <$> renameQuantifierBinders a <*> renameQuantifierBinders b
renameQuantifierBinders (STFun sp a b) = STFun sp <$> renameQuantifierBinders a <*> renameQuantifierBinders b
renameQuantifierBinders (STList sp t) = STList sp <$> renameQuantifierBinders t
renameQuantifierBinders (STTuple sp ts) = STTuple sp <$> mapM renameQuantifierBinders ts
renameQuantifierBinders (STConstraint sp ctx) = STConstraint sp <$> rqbContext ctx
renameQuantifierBinders (STConstrained sp ctx t) = STConstrained sp <$> rqbContext ctx <*> renameQuantifierBinders t
renameQuantifierBinders (STForall sp ids body) = do
    (body', ids') <- rename' ids body
    return $ STForall sp ids' body'
renameQuantifierBinders (STExists sp ids body) = do
    (body', ids') <- rename' ids body
    return $ STExists sp ids' body'

rqbContext :: SurfaceClassContext Span -> Tc (SurfaceClassContext Span)
rqbContext (SurfaceClassContext ann apps) = SurfaceClassContext ann <$> mapM rqbApp apps

rqbApp :: SurfaceClassApp Span -> Tc (SurfaceClassApp Span)
rqbApp (SurfaceClassApp ann name args) = SurfaceClassApp ann name <$> mapM renameQuantifierBinders args

unapply :: SurfaceType Span -> (SurfaceType Span, [SurfaceType Span])
unapply (STApp _ f x) = let (h, args) = unapply f in (h, args <> [x])
unapply t = (t, [])

lookupWithShadowing :: Ord k => S.Set k -> M.Map k v -> k -> Maybe v
lookupWithShadowing shadowed candidates k = if k `S.member` shadowed then Nothing else M.lookup k candidates

expandAliases :: Map Identifier ([Located Identifier], SurfaceType Span) -> SurfaceType Span -> Tc (SurfaceType Span)
expandAliases aliases ty = do
    bound <- M.keysSet <$> askFor tcTypeVars -- already bound names are shadowed by default
    go S.empty bound ty
  where
    go :: Set Identifier -> Set Identifier -> SurfaceType Span -> Tc (SurfaceType Span)
    go seen shadowed t = case t of
        STName (Annotated sp n)
          | Just (params, body) <- lookupWithShadowing shadowed aliases n -> -- nullary alias
            if null params then enter seen sp n body
            else throwError $ TypeCheckerError sp $ TCAliasArity n (l params) 0
          | otherwise -> return t
        STApp {} -> case unapply t of
            (STName (Annotated sp n), args)
                | Just (params, body) <- lookupWithShadowing shadowed aliases n -> do
                  if l args < l params then -- alias is too short
                    throwError $ TypeCheckerError sp $ TCAliasArity n (l params) (l args)
                  else do
                    -- full alias, apply (or overapply) and recurse in
                    let (used, rest) = splitAt (length params) args
                    used' <- mapM (go seen shadowed) used
                    rest' <- mapM (go seen shadowed) rest
                    let appliers = zipWith substIdentifier (map annVal params) used'
                    let applyAll = foldr (.) id appliers
                    expanded <- enter seen sp n $ applyAll body
                    pure $ foldl' (STApp sp) expanded rest'
            _ -> do
                let (h, args) = unapply t
                h'    <- go seen shadowed h
                args' <- mapM (go seen shadowed) args
                pure (foldl' (STApp (spanOf t)) h' args')
        STFun sp a b   -> STFun sp <$> go seen shadowed a <*> go seen shadowed b
        STList sp a    -> STList sp <$> go seen shadowed a
        STTuple sp ts  -> STTuple sp <$> mapM (go seen shadowed) ts
        STConstrained sp ctx b -> STConstrained sp <$> goCtx seen shadowed ctx <*> go seen shadowed b
        STConstraint sp ctx    -> STConstraint sp <$> goCtx seen shadowed ctx
        STForall sp qs b -> let shadowed' = foldr (S.insert . annVal) shadowed qs in STForall sp qs <$> go seen shadowed' b
        STExists sp qs b -> let shadowed' = foldr (S.insert . annVal) shadowed qs in STExists sp qs <$> go seen shadowed' b

    goCtx seen shadowed (SurfaceClassContext sp apps) = SurfaceClassContext sp <$> mapM (goApp seen shadowed) apps
    goApp seen shadowed (SurfaceClassApp sp cls args) = SurfaceClassApp sp cls <$> mapM (go seen shadowed) args

    l = genericLength
    enter seen sp n body
        | n `S.member` seen = throwError $ TypeCheckerError sp (TCInfiniteAlias n)
        | otherwise         = go (S.insert n seen) S.empty body -- aliases don't maintain shadows, their bodies are already freshened
