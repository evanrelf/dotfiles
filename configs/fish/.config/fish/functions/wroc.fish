function wroc --wraps 'roc check'
    watchexec \
        --quiet \
        --clear \
        --exts roc \
        --restart \
        -- roc check $argv
end
