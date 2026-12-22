function rge --wraps rg
    for match in (rg --vimgrep $argv | cut -d ':' -f 1-3 | sort -u -t ':' -k 1,1)
        set --local file (echo $match | cut -d ':' -f 1)
        set --local line (echo $match | cut -d ':' -f 2)
        set --local column (echo $match | cut -d ':' -f 3)
        # Assumes `EDITOR=kak`
        $EDITOR $file +$line:$column || break
    end
end
