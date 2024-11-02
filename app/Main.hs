{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Graphics.UI.GLFW as GLFW
import qualified Graphics.Rendering.OpenGL as GL
import Control.Monad (unless, when)
import Data.IORef (newIORef, readIORef, writeIORef)

-- Define vertices for a dodecahedron
vertices :: [(GL.GLfloat, GL.GLfloat, GL.GLfloat)]
vertices = [ (x, y, z) | (x, y, z) <- dodecahedronVertices ]

-- Define the faces of the dodecahedron using vertex indices
faces :: [[Int]]
faces = [ [0, 8, 4, 9, 5], [0, 5, 1, 6, 8], [0, 4, 10, 2, 5], 
          [1, 5, 9, 3, 6], [2, 10, 3, 9, 4], [3, 7, 11, 1, 6],
          [2, 3, 10], [4, 8], [5], [1], [7], [11] ]

-- Function to create the dodecahedron vertices
dodecahedronVertices :: [(GL.GLfloat, GL.GLfloat, GL.GLfloat)]
dodecahedronVertices = [(x / r, y / r, z / r) | (x,y,z) <- [
    (1.0 ,1.0 ,1.0), (-1.0 ,1.0 ,1.0), (-1.0 ,-1.0 ,1.0), (1.0 ,-1.0 ,1.0),
    (0.0 ,1.61803398875 ,0.0), (0.0 ,-1.61803398875 ,0.0), 
    (1.61803398875 ,0.0 ,0.0), (-1.61803398875 ,0.0 ,0.0),
    (0.0 ,0.0 ,1.61803398875), (0.0 ,0.0 ,-1.61803398875)]
    ]
    where r = sqrt(3)

-- Function to draw the dodecahedron
drawDodecahedron :: IO ()
drawDodecahedron = do
    GL.preservingMatrix $ do
        GL.rotate   angle $ GL.Vector3 (1 :: GL.GLfloat) (1 :: GL.GLfloat) (1 :: GL.GLfloat)
        GL.renderPrimitive GL.Polygon $ mapM_ drawFace faces

-- Function to draw each face of the dodecahedron
drawFace :: [Int] -> IO ()
drawFace faceIndices = do
    let faceVertices = map (\i -> vertices !! i) faceIndices
    mapM_ (\(x,y,z) -> GL.vertex $ GL.Vertex3 x y z) faceVertices

main :: IO ()
main = do
    -- Initialize GLFW
    GLFW.init >>= flip unless (putStrLn "Failed to initialize GLFW" >> return ())
    
    -- Create a windowed mode window and its OpenGL context
    Just window <- GLFW.createWindow 800 600 "Rotating Dodecahedron" Nothing Nothing
    
    -- Make the window's context current
    GLFW.makeContextCurrent (Just window)

    -- Set up OpenGL settings
    GL.clearColor $= GL.Color4 0.2 0.2 0.2 1
    GL.shadeModel $= GL.Smooth

    -- Set up rotation angle state
    angleRef <- newIORef (0 :: GLfloat)

    -- Main loop
    let loop = do
            angle <- readIORef angleRef
            writeIORef angleRef (angle + 1)
            GL.clear [GL.ColorBuffer]
            drawDodecahedron
            GLFW.swapBuffers window
            
            -- Poll for and process events
            GLFW.pollEvents
            
            -- Check if the window should close
            shouldClose <- GLFW.windowShouldClose window
            unless shouldClose loop

    loop
    
    -- Cleanup and exit
    GLFW.destroyWindow window
    GLFW.terminate
