program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	sysutils, strutils;
var
	n, m, i, j, w, c: int32;
	found: boolean;
	s, t, line: string;
	sa: TStringArray;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(line);
	sa := SplitString(line, ' '); 
	s := sa[0];
	t := sa[1];
	n := length(s);
	m := length(t);

	w := n;
	found := false;
	while not found and (w > 1) do begin
		dec(w);
		c := 0;
		while not found and (c < w) do begin
			inc(c);
			i := c;
			j := 1;
			found := true;

			while found and (i <= n) and (j <= m) do
				if s[i] = t[j] then begin
					inc(i, w);
					inc(j);
				end else
					found := false;

			if found then found := (i > n) and (j > m);
		end;
	end;

	if found then
		writeln('Yes')
	else
		writeln('No');
end.
