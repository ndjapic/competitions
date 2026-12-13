program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, i, ans: int32;
	s: string;
	red: boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		readln(s);
		ans := 0;
		red := true;

		for i := 1 to n do begin
			case s[i] of

				'R': if not red then begin
					inc(ans);
					red := not red;
				end;

				'B': if red then begin
					inc(ans);
					red := not red;
				end;

			end;
			red := not red;
		end;

		writeln(ans);

	end;
end.
